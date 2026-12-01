//! Name resolution and bidirectional type checking.
//!
//! `check_expr` pushes an expected type into an expression and `infer_expr`
//! works one out. Integer literals take their type from the expected one, and
//! are `i64` when there is none.
//!
//! Error codes: E02xx for names and types, E0301 for features that parse but
//! cannot be compiled yet.

use crate::ast;
use crate::ast::{BindingKind, DeclKind, ExprKind, ParamMode, StmtKind, TypeKind};
use crate::diagnostics::{Diagnostic, Span};
use crate::typed;
use crate::typed::{BinaryOp, FnId, LocalId, PrintPart, Type};
use std::collections::{HashMap, HashSet};

/// Check a whole program, reporting every error found rather than just the first.
pub fn type_check(root: &ast::Program) -> Result<typed::Program, Vec<Diagnostic>> {
    let mut env = TcEnv::default();
    let declared = env.declare(root);

    let functions = declared
        .iter()
        .map(|f| check_fn(&mut env, f))
        .collect::<Vec<_>>();

    let main = check_main(&mut env);
    match main {
        Some(main) if env.errors.is_empty() => Ok(typed::Program { functions, main }),
        _ => Err(env.errors),
    }
}

/// A function declaration that M1 can compile.
struct FnDecl<'a> {
    name: &'a ast::Ident,
    params: &'a [ast::Param],
    ret: Option<&'a ast::TypeExpr>,
    body: &'a ast::Block,
    sig: Signature,
}

#[derive(Clone)]
struct Signature {
    name: ast::Ident,
    params: Vec<Type>,
    ret: Type,
    ret_span: Option<Span>,
}

#[derive(Default)]
struct TcEnv {
    /// `None` marks a function that exists but could not be declared.
    functions: HashMap<String, Option<FnId>>,
    signatures: Vec<Signature>,
    /// Names of user types, none of which are supported yet.
    user_types: HashSet<String>,
    scopes: Vec<HashMap<String, (LocalId, Type)>>,
    next_local: usize,
    errors: Vec<Diagnostic>,
}

impl TcEnv {
    fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    fn drop_scope(&mut self) {
        self.scopes.pop();
    }

    /// Add a local to the innermost scope. A repeated name shadows the old one.
    fn push_name(&mut self, name: &str, ty: Type) -> LocalId {
        let id = LocalId(self.next_local);
        self.next_local += 1;
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name.to_string(), (id, ty));
        }
        id
    }

    fn lookup(&self, name: &str) -> Option<(LocalId, Type)> {
        self.scopes.iter().rev().find_map(|s| s.get(name).copied())
    }

    fn error(&mut self, diagnostic: Diagnostic) {
        self.errors.push(diagnostic);
    }

    /// `what` is a plural noun: "closures".
    fn unsupported(&mut self, what: &str, span: Span) {
        self.error(
            Diagnostic::error("E0301", format!("{} are not supported yet", what))
                .primary(span, "cannot be compiled yet"),
        );
    }

    /// Record every top-level name, so that functions can call ones declared
    /// after them. Returns the functions whose bodies should be checked.
    fn declare<'a>(&mut self, root: &'a ast::Program) -> Vec<FnDecl<'a>> {
        for decl in &root.decls {
            self.declare_type(decl);
        }

        let mut declared = Vec::new();
        let mut seen: HashMap<String, Span> = HashMap::new();
        for decl in &root.decls {
            let (name, generics, groups, ret, body, is_async) = match &decl.kind {
                DeclKind::Function(n, g, p, r, b) => (n, g, p, r, b, false),
                DeclKind::AsyncFunction(n, g, p, r, b) => (n, g, p, r, b, true),
                other => {
                    let what = unsupported_decl(other);
                    self.unsupported(what, decl.span.clone());
                    continue;
                }
            };

            if let Some(first) = seen.get(&name.kind) {
                self.error(
                    Diagnostic::error("E0202", format!("`{}` is defined twice", name.kind))
                        .primary(name.span.clone(), "defined again here")
                        .secondary(first.clone(), "first defined here"),
                );
                continue;
            }
            seen.insert(name.kind.clone(), name.span.clone());
            self.functions.insert(name.kind.clone(), None);

            if is_async {
                self.unsupported("async functions", name.span.clone());
                continue;
            }
            if let Some(g) = generics.first() {
                self.unsupported("generic functions", g.span.clone());
                continue;
            }
            let [params] = groups.as_slice() else {
                self.unsupported("curried functions", name.span.clone());
                continue;
            };

            let sig = Signature {
                name: name.clone(),
                params: params.iter().map(|p| self.param_type(p)).collect(),
                ret: ret.as_ref().map_or(Type::Unit, |t| self.resolve_type(t)),
                ret_span: ret.as_ref().map(|t| t.span.clone()),
            };
            let id = FnId(self.signatures.len());
            self.functions.insert(name.kind.clone(), Some(id));
            self.signatures.push(sig.clone());
            declared.push(FnDecl {
                name,
                params,
                ret: ret.as_ref(),
                body,
                sig,
            });
        }
        declared
    }

    fn declare_type(&mut self, decl: &ast::Decl) {
        match &decl.kind {
            DeclKind::Struct(name, ..) | DeclKind::Enum(name, _) | DeclKind::Trait(name, _) => {
                self.user_types.insert(name.kind.clone());
            }
            DeclKind::DerivedStruct(_, inner) => self.declare_type(inner),
            _ => {}
        }
    }

    fn param_type(&mut self, param: &ast::Param) -> Type {
        if param.mode != ParamMode::Value {
            self.unsupported("reference parameters", param.name.span.clone());
            return Type::Error;
        }
        match &param.ty {
            Some(ty) => match self.resolve_type(ty) {
                Type::Unit => {
                    self.unsupported("unit parameters", ty.span.clone());
                    Type::Error
                }
                ty => ty,
            },
            None => {
                self.error(
                    Diagnostic::error(
                        "E0204",
                        format!("parameter `{}` has no type", param.name.kind),
                    )
                    .primary(param.name.span.clone(), "needs a type")
                    .help(format!("write `{}: int`, for example", param.name.kind)),
                );
                Type::Error
            }
        }
    }

    fn resolve_type(&mut self, ty: &ast::TypeExpr) -> Type {
        let what = match &ty.kind {
            TypeKind::Int32 => return Type::Int32,
            TypeKind::Int64 => return Type::Int64,
            TypeKind::Tuple(items) if items.is_empty() => return Type::Unit,
            // The declaration itself has already been reported.
            TypeKind::Custom(name) if self.user_types.contains(name) => return Type::Error,
            TypeKind::Custom(name) => {
                let mut error = Diagnostic::error("E0203", format!("unknown type `{}`", name))
                    .primary(ty.span.clone(), "not found");
                if name == "string" {
                    error = error.help("use `BStr` for borrowed text or `String` for owned text");
                }
                self.error(error);
                return Type::Error;
            }
            TypeKind::Float32 | TypeKind::Float64 => "floats",
            TypeKind::Bool => "booleans",
            TypeKind::String | TypeKind::BStr => "string values",
            TypeKind::Generic(..) => "generic types",
            TypeKind::Reference(_) | TypeKind::MutableReference(_) => "references",
            TypeKind::Tuple(_) => "tuples",
            TypeKind::Function(..) => "function types",
        };
        self.unsupported(what, ty.span.clone());
        Type::Error
    }
}

fn check_main(env: &mut TcEnv) -> Option<FnId> {
    let Some(&main) = env.functions.get("main") else {
        env.error(
            Diagnostic::error("E0207", "no `main` function")
                .help("add `fn main() { }`, where the program starts"),
        );
        return None;
    };
    let main = main?;
    let sig = env.signatures[main.0].clone();
    if !sig.params.is_empty() {
        env.error(
            Diagnostic::error("E0208", "`main` cannot take parameters")
                .primary(sig.name.span, "must be `main()`"),
        );
    }
    if sig.ret.is_int() {
        env.error(
            Diagnostic::error("E0208", "`main` cannot return a value")
                .primary(sig.ret_span.unwrap_or_default(), "remove this"),
        );
    }
    Some(main)
}

fn check_fn(env: &mut TcEnv, decl: &FnDecl) -> typed::Function {
    env.next_local = 0;
    env.push_scope();

    let mut seen: HashMap<&str, Span> = HashMap::new();
    let mut params = Vec::new();
    for (param, &ty) in decl.params.iter().zip(&decl.sig.params) {
        let name = &param.name;
        if let Some(first) = seen.insert(&name.kind, name.span.clone()) {
            env.error(
                Diagnostic::error("E0202", format!("`{}` is defined twice", name.kind))
                    .primary(name.span.clone(), "used again here")
                    .secondary(first, "first used here"),
            );
        }
        params.push((env.push_name(&name.kind, ty), ty));
    }

    let body = check_body(env, decl);
    env.drop_scope();
    typed::Function {
        name: decl.name.kind.clone(),
        params,
        ret: decl.sig.ret,
        body,
    }
}

fn check_body(env: &mut TcEnv, decl: &FnDecl) -> typed::Block {
    let ret = decl.sig.ret;
    let mut stmts = Vec::new();
    for stmt in &decl.body.statements {
        stmts.extend(check_stmt(env, stmt, ret));
    }

    let value = decl
        .body
        .implicit_return
        .as_ref()
        .map(|e| check_expr(env, e, ret));

    let returns = value.is_some()
        || matches!(
            decl.body.statements.last().map(|s| &s.kind),
            Some(StmtKind::Return(_))
        );
    if !returns && ret.is_int() {
        let mut error = Diagnostic::error(
            "E0211",
            format!("`{}` does not return a value", decl.name.kind),
        )
        .primary(decl.name.span.clone(), "the body ends without a value");
        if let Some(ty) = decl.ret {
            error = error.secondary(ty.span.clone(), format!("expected `{}`", ret));
        }
        // The usual cause: `x + y;` where `x + y` was meant.
        if let Some(StmtKind::ExprStmt(_)) = decl.body.statements.last().map(|s| &s.kind) {
            error = error.help("remove the last `;` to return that expression");
        }
        env.error(error);
    }
    typed::Block { stmts, value }
}

fn check_stmt(env: &mut TcEnv, stmt: &ast::Stmt, ret: Type) -> Option<typed::Stmt> {
    let what = match &stmt.kind {
        StmtKind::LetDecl(decl) => return check_let(env, decl),
        StmtKind::ExprStmt(e) => return Some(typed::Stmt::Expr(infer_expr(env, e))),
        StmtKind::Return(Some(e)) => {
            return Some(typed::Stmt::Return(Some(check_expr(env, e, ret))))
        }
        StmtKind::Return(None) => {
            if ret.is_int() {
                env.error(mismatch(ret, Type::Unit, stmt.span.clone()));
            }
            return Some(typed::Stmt::Return(None));
        }
        StmtKind::Assign { .. } => "assignments",
        StmtKind::If(_) => "`if` statements",
        StmtKind::While(..) | StmtKind::Loop(_) | StmtKind::For(..) => "loops",
        StmtKind::Break | StmtKind::Continue => "loops",
        StmtKind::Match(_) => "`match` statements",
    };
    env.unsupported(what, stmt.span.clone());
    None
}

fn check_let(env: &mut TcEnv, decl: &ast::Decl) -> Option<typed::Stmt> {
    let (binding, ty, value) = match &decl.kind {
        DeclKind::Let(b, ty, e) => (b, ty, e),
        DeclKind::LetMut(b, ty, e) => {
            // Still declare the name below, so its uses are not errors as well.
            env.unsupported("mutable variables", decl.span.clone());
            (b, ty, e)
        }
        _ => return None,
    };

    // The value is checked first, so `let x = x + 1` uses the previous `x`.
    let (value, ty) = match ty {
        Some(ty) => {
            // The variable has this type even if its value is wrong.
            let expected = env.resolve_type(ty);
            (check_expr(env, value, expected), expected)
        }
        None => {
            let value = infer_expr(env, value);
            let ty = value.ty;
            (value, ty)
        }
    };

    match &binding.kind {
        BindingKind::Name(name) => {
            let id = env.push_name(name, ty);
            Some(typed::Stmt::Let(id, value))
        }
        BindingKind::Wildcard => Some(typed::Stmt::Expr(value)),
        BindingKind::Tuple(_) => {
            env.unsupported("tuples", binding.span.clone());
            push_unknown(env, binding);
            None
        }
    }
}

/// Declare the names in an unsupported binding, so their uses are not errors.
fn push_unknown(env: &mut TcEnv, binding: &ast::Binding) {
    match &binding.kind {
        BindingKind::Name(name) => {
            env.push_name(name, Type::Error);
        }
        BindingKind::Wildcard => {}
        BindingKind::Tuple(items) => items.iter().for_each(|b| push_unknown(env, b)),
    }
}

/// Γ ⊢ expr ⇐ expected
fn check_expr(env: &mut TcEnv, expr: &ast::Expr, expected: Type) -> typed::Expr {
    if expected.is_int() {
        if let Some(value) = literal(expr) {
            return check_literal(env, value, expected, expr.span.clone());
        }
        if let ExprKind::Neg(inner) = &expr.kind {
            let inner = check_expr(env, inner, expected);
            return neg(inner, expr.span.clone());
        }
        if let Some((op, l, r)) = arithmetic(expr) {
            let l = check_expr(env, l, expected);
            let r = check_expr(env, r, expected);
            return binary(op, l, r, expected, expr.span.clone());
        }
    }

    let found = infer_expr(env, expr);
    if found.ty != expected && found.ty != Type::Error && expected != Type::Error {
        let mut error = mismatch(expected, found.ty, expr.span.clone());
        if found.ty.is_int() && expected.is_int() {
            error = error.help(format!("convert it with `as {}`", expected));
        } else if expected == Type::Unit {
            error = error.help("add `;` to discard the value");
        }
        env.error(error);
        return error_expr(expr.span.clone());
    }
    found
}

/// Γ ⊢ expr ⇒ type
fn infer_expr(env: &mut TcEnv, expr: &ast::Expr) -> typed::Expr {
    let span = expr.span.clone();
    if let Some(value) = literal(expr) {
        return check_literal(env, value, Type::Int64, span);
    }
    if let Some((op, l, r)) = arithmetic(expr) {
        return infer_arithmetic(env, op, l, r, span);
    }

    let what = match &expr.kind {
        ExprKind::Identifier(name) => return infer_name(env, name, span),
        ExprKind::Neg(inner) => {
            let inner = infer_operand(env, inner, "-");
            return neg(inner, span);
        }
        ExprKind::Cast(inner, ty) => {
            let inner = infer_expr(env, inner);
            let target = env.resolve_type(ty);
            if inner.ty == Type::Unit {
                env.error(
                    Diagnostic::error("E0212", format!("cannot convert `()` to `{}`", target))
                        .primary(inner.span.clone(), "has no value"),
                );
            }
            if !inner.ty.is_int() || !target.is_int() {
                return error_expr(span);
            }
            return typed::Expr {
                kind: typed::ExprKind::Cast(Box::new(inner)),
                ty: target,
                span,
            };
        }
        ExprKind::Call(callee, args) => return infer_call(env, callee, args, span),
        ExprKind::Tuple(items) if items.is_empty() => "unit values",
        ExprKind::Number(_) => "floats",
        ExprKind::Bool(_) | ExprKind::Not(_) => "booleans",
        ExprKind::String(_) => "string values",
        ExprKind::Deref(_) | ExprKind::Reference(_) | ExprKind::MutReference(_) => "references",
        ExprKind::Await(_) => "async functions",
        ExprKind::Try(_) | ExprKind::Variant(..) => "`Option` and `Result`",
        ExprKind::Match { .. } => "`match` expressions",
        ExprKind::If(_) => "`if` expressions",
        ExprKind::Tuple(_) | ExprKind::TupleIndex(..) => "tuples",
        ExprKind::Array(_) | ExprKind::Index(..) => "arrays",
        ExprKind::Range(..) | ExprKind::RangeInclusive(..) => "ranges",
        ExprKind::StructLit(..) | ExprKind::DotAccess(..) => "structs",
        ExprKind::FieldAccess(..) | ExprKind::AssocCall(..) => "`::` paths",
        ExprKind::MethodCall(..) => "methods",
        ExprKind::Closure(..) => "closures",
        ExprKind::Pipe(..) => "pipes",
        ExprKind::Concat(..) => "string values",
        ExprKind::LogicalOr(..) | ExprKind::LogicalAnd(..) => "booleans",
        ExprKind::Equal(..)
        | ExprKind::NotEqual(..)
        | ExprKind::Less(..)
        | ExprKind::LessEq(..)
        | ExprKind::Greater(..)
        | ExprKind::GreaterEq(..) => "comparisons",
        _ => "bitwise operators",
    };
    env.unsupported(what, span.clone());
    error_expr(span)
}

fn infer_name(env: &mut TcEnv, name: &str, span: Span) -> typed::Expr {
    if let Some((id, ty)) = env.lookup(name) {
        return typed::Expr {
            kind: typed::ExprKind::Local(id),
            ty,
            span,
        };
    }
    if env.functions.contains_key(name) || name == "print" {
        env.unsupported("functions as values", span.clone());
    } else {
        env.error(
            Diagnostic::error("E0201", format!("cannot find `{}`", name))
                .primary(span.clone(), "not defined here"),
        );
    }
    error_expr(span)
}

fn infer_arithmetic(
    env: &mut TcEnv,
    op: BinaryOp,
    l: &ast::Expr,
    r: &ast::Expr,
    span: Span,
) -> typed::Expr {
    let symbol = op.to_string();
    // A side made only of literals takes the other side's type.
    let (l, r) = if only_literals(l) && !only_literals(r) {
        let r = infer_operand(env, r, &symbol);
        (check_expr(env, l, r.ty), r)
    } else {
        let l = infer_operand(env, l, &symbol);
        let r = check_operand(env, r, l.ty, &symbol);
        (l, r)
    };
    let ty = if l.ty == r.ty { l.ty } else { Type::Error };
    binary(op, l, r, ty, span)
}

fn infer_operand(env: &mut TcEnv, expr: &ast::Expr, op: &str) -> typed::Expr {
    let found = infer_expr(env, expr);
    require_int(env, found, op)
}

/// Check an operand against the other one's type, when that is known.
fn check_operand(env: &mut TcEnv, expr: &ast::Expr, other: Type, op: &str) -> typed::Expr {
    if other.is_int() {
        check_expr(env, expr, other)
    } else {
        infer_operand(env, expr, op)
    }
}

fn require_int(env: &mut TcEnv, found: typed::Expr, op: &str) -> typed::Expr {
    if found.ty == Type::Unit {
        env.error(
            Diagnostic::error("E0212", format!("cannot use `{}` on `()`", op))
                .primary(found.span.clone(), "has no value"),
        );
        return error_expr(found.span);
    }
    found
}

fn infer_call(
    env: &mut TcEnv,
    callee: &ast::Expr,
    args: &[ast::Expr],
    span: Span,
) -> typed::Expr {
    let ExprKind::Identifier(name) = &callee.kind else {
        let what = match &callee.kind {
            ExprKind::DotAccess(..) => "methods",
            ExprKind::FieldAccess(..) => "`::` paths",
            _ => "calls to anything but a named function",
        };
        env.unsupported(what, callee.span.clone());
        return error_expr(span);
    };

    if let Some((_, ty)) = env.lookup(name) {
        if ty != Type::Error {
            env.error(
                Diagnostic::error("E0205", format!("`{}` is not a function", name))
                    .primary(callee.span.clone(), format!("this is `{}`", ty)),
            );
        }
        return error_expr(span);
    }

    let id = match env.functions.get(name).copied() {
        Some(Some(id)) => id,
        // Already reported, but its arguments can still be checked.
        Some(None) => {
            args.iter().for_each(|a| {
                infer_expr(env, a);
            });
            return error_expr(span);
        }
        // A user's own `print` is found above and takes priority.
        None if name == "print" => return infer_print(env, args, span),
        None => {
            env.error(
                Diagnostic::error("E0201", format!("cannot find function `{}`", name))
                    .primary(callee.span.clone(), "not defined"),
            );
            args.iter().for_each(|a| {
                infer_expr(env, a);
            });
            return error_expr(span);
        }
    };

    let sig = env.signatures[id.0].clone();
    if args.len() != sig.params.len() {
        env.error(
            Diagnostic::error(
                "E0206",
                format!(
                    "`{}` takes {}, but {} given",
                    name,
                    count(sig.params.len(), "argument"),
                    match args.len() {
                        1 => "1 was".to_string(),
                        n => format!("{} were", n),
                    }
                ),
            )
            .primary(span.clone(), "in this call")
            .secondary(sig.name.span, "defined here"),
        );
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    }

    let args = args
        .iter()
        .zip(&sig.params)
        .map(|(a, &ty)| check_expr(env, a, ty))
        .collect();
    typed::Expr {
        kind: typed::ExprKind::Call(id, args),
        ty: sig.ret,
        span,
    }
}

fn infer_print(env: &mut TcEnv, args: &[ast::Expr], span: Span) -> typed::Expr {
    let Some((format, values)) = args.split_first() else {
        env.error(
            Diagnostic::error("E0209", "`print` needs a format string")
                .primary(span.clone(), "no arguments")
                .help("write `print(\"{}\", x)`, for example"),
        );
        return error_expr(span);
    };

    // Check the values even if the format is wrong, to report their errors too.
    let values: Vec<typed::Expr> = values
        .iter()
        .map(|v| {
            let value = infer_expr(env, v);
            if value.ty == Type::Unit {
                env.error(
                    Diagnostic::error("E0212", "cannot print `()`")
                        .primary(value.span.clone(), "has no value"),
                );
            }
            value
        })
        .collect();

    let ExprKind::String(text) = &format.kind else {
        env.error(
            Diagnostic::error("E0209", "the first argument of `print` must be a string literal")
                .primary(format.span.clone(), "not a string literal")
                .help("write `print(\"{}\", x)`, for example"),
        );
        return error_expr(span);
    };
    let pieces = match split_format(text) {
        Ok(pieces) => pieces,
        Err(message) => {
            env.error(
                Diagnostic::error("E0209", message)
                    .primary(format.span.clone(), "in this format string")
                    .help("use `{}` for a value, and `{{` or `}}` for a brace"),
            );
            return error_expr(span);
        }
    };

    // There is one more piece of text than there are placeholders.
    let placeholders = pieces.len() - 1;
    if placeholders != values.len() {
        env.error(
            Diagnostic::error(
                "E0210",
                format!(
                    "the format string has {}, but {} given",
                    count(placeholders, "placeholder"),
                    match values.len() {
                        1 => "1 value was".to_string(),
                        n => format!("{} values were", n),
                    }
                ),
            )
            .primary(format.span.clone(), "in this format string"),
        );
        return error_expr(span);
    }

    let mut parts = Vec::new();
    let mut values = values.into_iter();
    for piece in pieces {
        if !piece.is_empty() {
            parts.push(PrintPart::Text(piece));
        }
        parts.extend(values.next().map(PrintPart::Value));
    }
    typed::Expr {
        kind: typed::ExprKind::Print(parts),
        ty: Type::Unit,
        span,
    }
}

/// Split a format string into the text around each `{}`.
fn split_format(text: &str) -> Result<Vec<String>, &'static str> {
    let mut pieces = vec![];
    let mut piece = String::new();
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        match (c, chars.peek()) {
            ('{', Some('{')) | ('}', Some('}')) => {
                chars.next();
                piece.push(c);
            }
            ('{', Some('}')) => {
                chars.next();
                pieces.push(std::mem::take(&mut piece));
            }
            ('{', _) => return Err("only `{}` placeholders are supported"),
            ('}', _) => return Err("unmatched `}` in a format string"),
            _ => piece.push(c),
        }
    }
    pieces.push(piece);
    Ok(pieces)
}

/// The value of an integer literal, which may have a minus sign.
fn literal(expr: &ast::Expr) -> Option<i64> {
    match &expr.kind {
        ExprKind::Number(ast::Number::Int32(n)) => Some(i64::from(*n)),
        ExprKind::Number(ast::Number::Int64(n)) => Some(*n),
        // Literals are never negative themselves, so only one sign is folded.
        ExprKind::Neg(inner) => match &inner.kind {
            ExprKind::Number(_) => literal(inner).map(|n| -n),
            _ => None,
        },
        _ => None,
    }
}

fn check_literal(env: &mut TcEnv, value: i64, ty: Type, span: Span) -> typed::Expr {
    if ty == Type::Int32 && i32::try_from(value).is_err() {
        env.error(
            Diagnostic::error("E0213", format!("`{}` does not fit in `i32`", value))
                .primary(span.clone(), "out of range")
                .note(format!("`i32` holds {} to {}", i32::MIN, i32::MAX)),
        );
        return error_expr(span);
    }
    typed::Expr {
        kind: typed::ExprKind::Int(value),
        ty,
        span,
    }
}

fn arithmetic(expr: &ast::Expr) -> Option<(BinaryOp, &ast::Expr, &ast::Expr)> {
    match &expr.kind {
        ExprKind::Add(l, r) => Some((BinaryOp::Add, l, r)),
        ExprKind::Sub(l, r) => Some((BinaryOp::Sub, l, r)),
        ExprKind::Mul(l, r) => Some((BinaryOp::Mul, l, r)),
        ExprKind::Div(l, r) => Some((BinaryOp::Div, l, r)),
        ExprKind::Mod(l, r) => Some((BinaryOp::Mod, l, r)),
        _ => None,
    }
}

/// Whether nothing in an expression fixes its integer type.
fn only_literals(expr: &ast::Expr) -> bool {
    if let Some((_, l, r)) = arithmetic(expr) {
        return only_literals(l) && only_literals(r);
    }
    match &expr.kind {
        ExprKind::Neg(inner) => only_literals(inner),
        _ => literal(expr).is_some(),
    }
}

fn neg(inner: typed::Expr, span: Span) -> typed::Expr {
    typed::Expr {
        ty: inner.ty,
        kind: typed::ExprKind::Neg(Box::new(inner)),
        span,
    }
}

fn binary(op: BinaryOp, l: typed::Expr, r: typed::Expr, ty: Type, span: Span) -> typed::Expr {
    typed::Expr {
        kind: typed::ExprKind::Binary(op, Box::new(l), Box::new(r)),
        ty,
        span,
    }
}

fn error_expr(span: Span) -> typed::Expr {
    typed::Expr {
        kind: typed::ExprKind::Error,
        ty: Type::Error,
        span,
    }
}

fn mismatch(expected: Type, found: Type, span: Span) -> Diagnostic {
    Diagnostic::error(
        "E0214",
        format!("expected `{}`, found `{}`", expected, found),
    )
    .primary(span, format!("this is `{}`", found))
}

fn count(n: usize, noun: &str) -> String {
    format!("{} {}{}", n, noun, if n == 1 { "" } else { "s" })
}

fn unsupported_decl(decl: &DeclKind) -> &'static str {
    match decl {
        DeclKind::Struct(..) | DeclKind::DerivedStruct(..) => "structs",
        DeclKind::Enum(..) => "enums",
        DeclKind::Trait(..) => "traits",
        DeclKind::Impl(..) | DeclKind::ImplTrait(..) => "`impl` blocks",
        DeclKind::Let(..) | DeclKind::LetMut(..) => "global variables",
        DeclKind::Import(_) => "imports",
        DeclKind::Function(..) | DeclKind::AsyncFunction(..) => "functions",
    }
}
