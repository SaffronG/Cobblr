//! Name resolution and bidirectional type checking.
//!
//! `check_expr` pushes an expected type into an expression and `infer_expr`
//! works one out. Integer literals take their type from the expected one, and
//! are `i64` when there is none.
//!
//! Error codes: E02xx for names and types, E0301 for features that parse but
//! cannot be compiled yet.

use crate::ast;
use crate::ast::{AssignOp, BindingKind, DeclKind, ExprKind, ParamMode, StmtKind, TypeKind};
use crate::diagnostics::{Diagnostic, Span};
use crate::typed;
use crate::typed::{BinaryOp, CompareOp, FnId, LocalId, PrintPart, Type};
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

/// A function declaration that can be compiled.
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

#[derive(Clone)]
struct Local {
    id: LocalId,
    ty: Type,
    mutable: bool,
    /// Declared by `let`, rather than as a parameter or loop variable.
    is_let: bool,
    span: Span,
}

#[derive(Default)]
struct TcEnv {
    /// `None` marks a function that exists but could not be declared.
    functions: HashMap<String, Option<FnId>>,
    signatures: Vec<Signature>,
    /// Names of user types, none of which are supported yet.
    user_types: HashSet<String>,
    scopes: Vec<HashMap<String, Local>>,
    next_local: usize,
    /// The return type of the function being checked.
    ret: Option<Type>,
    /// The loops being checked, and whether each has a `break`.
    loops: Vec<bool>,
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
    fn push_name(&mut self, name: &str, ty: Type, mutable: bool, span: Span) -> LocalId {
        let id = LocalId(self.next_local);
        self.next_local += 1;
        if let Some(scope) = self.scopes.last_mut() {
            let local = Local {
                id,
                ty,
                mutable,
                is_let: false,
                span,
            };
            scope.insert(name.to_string(), local);
        }
        id
    }

    fn lookup(&self, name: &str) -> Option<Local> {
        self.scopes.iter().rev().find_map(|s| s.get(name).cloned())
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
            TypeKind::Float64 => return Type::Float64,
            TypeKind::Bool => return Type::Bool,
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
            TypeKind::Float32 => "32-bit floats",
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
    if sig.ret.is_value() {
        env.error(
            Diagnostic::error("E0208", "`main` cannot return a value")
                .primary(sig.ret_span.unwrap_or_default(), "remove this"),
        );
    }
    Some(main)
}

fn check_fn(env: &mut TcEnv, decl: &FnDecl) -> typed::Function {
    env.next_local = 0;
    env.ret = Some(decl.sig.ret);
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
        let id = env.push_name(&name.kind, ty, false, name.span.clone());
        params.push((id, ty));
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
    let body = check_block(env, decl.body, Some(ret));
    if body.value.is_none() && body.ty == Type::Unit && ret.is_value() {
        let mut error = Diagnostic::error(
            "E0211",
            format!("`{}` does not return a value", decl.name.kind),
        )
        .primary(decl.name.span.clone(), "the body ends without a value");
        if let Some(ty) = decl.ret {
            error = error.secondary(ty.span.clone(), format!("expected `{}`", ret));
        }
        error = match decl.body.kind.statements.last().map(|s| &s.kind) {
            // The usual cause: `x + y;` where `x + y` was meant.
            Some(StmtKind::ExprStmt(_)) => {
                error.help("remove the last `;` to return that expression")
            }
            Some(StmtKind::If(_)) => error.help("add an `else`, or a value after the `if`"),
            _ => error,
        };
        env.error(error);
    }
    body
}

/// Check a block in its own scope. Its value is checked against `expected`, but
/// when there is no value it is up to the caller whether one was needed.
fn check_block(env: &mut TcEnv, block: &ast::Block, expected: Option<Type>) -> typed::Block {
    env.push_scope();
    let mut stmts = Vec::new();
    let mut diverges = false;
    for stmt in &block.kind.statements {
        let (stmt, stmt_diverges) = check_stmt(env, stmt);
        stmts.extend(stmt);
        diverges |= stmt_diverges;
    }
    let value = block.kind.implicit_return.as_ref().map(|e| match expected {
        Some(expected) => check_expr(env, e, expected),
        None => infer_expr(env, e),
    });
    env.drop_scope();

    let ty = match &value {
        _ if diverges => Type::Never,
        Some(value) => value.ty,
        None => Type::Unit,
    };
    typed::Block { stmts, value, ty }
}

/// Check a block that must have a value of type `expected`.
fn check_branch(env: &mut TcEnv, block: &ast::Block, expected: Type) -> typed::Block {
    let checked = check_block(env, block, Some(expected));
    if checked.value.is_none() && checked.ty == Type::Unit && expected.is_value() {
        env.error(
            mismatch(expected, Type::Unit, block.span.clone())
                .help(format!("end the block with a value of type `{}`", expected)),
        );
    }
    checked
}

/// Returns the statement, unless it had an error, and whether it diverges:
/// whether the statement after it can never be reached.
fn check_stmt(env: &mut TcEnv, stmt: &ast::Stmt) -> (Option<typed::Stmt>, bool) {
    let span = stmt.span.clone();
    match &stmt.kind {
        StmtKind::LetDecl(decl) => check_let(env, decl),
        StmtKind::ExprStmt(e) => {
            let e = infer_expr(env, e);
            let diverges = e.ty == Type::Never;
            (Some(typed::Stmt::Expr(e)), diverges)
        }
        // An `if` used as a statement, so its branches have no value.
        StmtKind::If(s) => {
            let e = check_if(env, s, Some(Type::Unit), span);
            let diverges = e.ty == Type::Never;
            (Some(typed::Stmt::Expr(e)), diverges)
        }
        StmtKind::Assign { target, op, value } => (check_assign(env, target, *op, value, span), false),
        StmtKind::Return(value) => {
            let ret = env.ret.unwrap_or(Type::Error);
            let value = value.as_ref().map(|e| check_expr(env, e, ret));
            if value.is_none() && ret.is_value() {
                env.error(mismatch(ret, Type::Unit, span));
            }
            (Some(typed::Stmt::Return(value)), true)
        }
        StmtKind::While(cond, body) => {
            let cond = check_expr(env, cond, Type::Bool);
            let (body, _) = check_loop(env, body);
            (Some(typed::Stmt::While(cond, body)), false)
        }
        StmtKind::Loop(body) => {
            let (body, has_break) = check_loop(env, body);
            (Some(typed::Stmt::Loop(body)), !has_break)
        }
        StmtKind::For(binding, iter, body) => (check_for(env, binding, iter, body), false),
        StmtKind::Break => {
            match env.loops.last_mut() {
                Some(has_break) => *has_break = true,
                None => outside_loop(env, "break", span),
            }
            (Some(typed::Stmt::Break), true)
        }
        StmtKind::Continue => {
            if env.loops.is_empty() {
                outside_loop(env, "continue", span);
            }
            (Some(typed::Stmt::Continue), true)
        }
        StmtKind::Match(_) => {
            env.unsupported("`match` statements", span);
            (None, false)
        }
    }
}

fn outside_loop(env: &mut TcEnv, keyword: &str, span: Span) {
    env.error(
        Diagnostic::error("E0215", format!("`{}` outside of a loop", keyword))
            .primary(span, "not in a loop"),
    );
}

/// Check a loop's body. Also returns whether it has a `break`.
fn check_loop(env: &mut TcEnv, body: &ast::Block) -> (typed::Block, bool) {
    env.loops.push(false);
    let body = check_block(env, body, Some(Type::Unit));
    let has_break = env.loops.pop().unwrap_or(false);
    (body, has_break)
}

fn check_for(
    env: &mut TcEnv,
    binding: &ast::Binding,
    iter: &ast::Expr,
    body: &ast::Block,
) -> Option<typed::Stmt> {
    let range = match &iter.kind {
        ExprKind::Range(start, end) => Some((start, end, false)),
        ExprKind::RangeInclusive(start, end) => Some((start, end, true)),
        _ => None,
    };
    let Some((start, end, inclusive)) = range else {
        env.unsupported("loops over anything but a range", iter.span.clone());
        env.push_scope();
        push_unknown(env, binding);
        check_loop(env, body);
        env.drop_scope();
        return None;
    };

    let symbol = if inclusive { "..=" } else { ".." };
    // A range counts, so it needs integers.
    let (start, end) = infer_operands(env, start, end, |env, e| {
        let found = infer_operand(env, e, symbol);
        if found.ty == Type::Float64 {
            return reject_operand(env, found, symbol);
        }
        found
    });
    let ty = join(start.ty, end.ty);

    env.push_scope();
    let name = match &binding.kind {
        BindingKind::Name(name) => name.as_str(),
        BindingKind::Wildcard => "_",
        BindingKind::Tuple(_) => {
            env.unsupported("tuples", binding.span.clone());
            push_unknown(env, binding);
            "_"
        }
    };
    let local = env.push_name(name, ty, false, binding.span.clone());
    let (body, _) = check_loop(env, body);
    env.drop_scope();

    Some(typed::Stmt::For(Box::new(typed::For {
        local,
        ty,
        start,
        end,
        inclusive,
        body,
    })))
}

fn check_assign(
    env: &mut TcEnv,
    target: &ast::Expr,
    op: AssignOp,
    value: &ast::Expr,
    span: Span,
) -> Option<typed::Stmt> {
    let ExprKind::Identifier(name) = &target.kind else {
        let what = match &target.kind {
            ExprKind::Index(..) => "arrays",
            ExprKind::TupleIndex(..) => "tuples",
            ExprKind::Deref(_) => "references",
            _ => "structs",
        };
        env.unsupported(what, target.span.clone());
        infer_expr(env, value);
        return None;
    };
    let Some(local) = env.lookup(name) else {
        // Reports the name as undefined, or as a function.
        infer_name(env, name, target.span.clone());
        infer_expr(env, value);
        return None;
    };

    if !local.mutable && local.ty != Type::Error {
        env.error(
            Diagnostic::error("E0216", format!("cannot assign to `{}`", name))
                .primary(target.span.clone(), "is not mutable")
                .secondary(local.span.clone(), "defined here")
                .help(if local.is_let {
                    format!("declare it with `let mut {}`", name)
                } else {
                    format!("make a mutable copy with `let mut {0} = {0};`", name)
                }),
        );
    }

    let op = match op {
        AssignOp::Assign => {
            let value = check_expr(env, value, local.ty);
            return Some(typed::Stmt::Assign(local.id, value));
        }
        AssignOp::Add => BinaryOp::Add,
        AssignOp::Sub => BinaryOp::Sub,
        AssignOp::Mul => BinaryOp::Mul,
        AssignOp::Div => BinaryOp::Div,
        AssignOp::Mod => BinaryOp::Mod,
    };
    // `x += e` is `x = x + e`.
    let current = infer_operand(env, target, &format!("{}=", op));
    let value = check_operand(env, value, current.ty, &format!("{}=", op));
    let ty = join(current.ty, value.ty);
    Some(typed::Stmt::Assign(
        local.id,
        binary(op, current, value, ty, span),
    ))
}

fn check_let(env: &mut TcEnv, decl: &ast::Decl) -> (Option<typed::Stmt>, bool) {
    let (binding, ty, value, mutable) = match &decl.kind {
        DeclKind::Let(b, ty, e) => (b, ty, e, false),
        DeclKind::LetMut(b, ty, e) => (b, ty, e, true),
        _ => return (None, false),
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
    let diverges = value.ty == Type::Never;

    let stmt = match &binding.kind {
        BindingKind::Name(name) => {
            let local = env.push_name(name, ty, mutable, binding.span.clone());
            if let Some(local) = env.scopes.last_mut().and_then(|s| s.get_mut(name)) {
                local.is_let = true;
            }
            Some(typed::Stmt::Let {
                local,
                ty,
                mutable,
                value,
            })
        }
        BindingKind::Wildcard => Some(typed::Stmt::Expr(value)),
        BindingKind::Tuple(_) => {
            env.unsupported("tuples", binding.span.clone());
            push_unknown(env, binding);
            None
        }
    };
    (stmt, diverges)
}

/// Declare the names in an unsupported binding, so their uses are not errors.
fn push_unknown(env: &mut TcEnv, binding: &ast::Binding) {
    match &binding.kind {
        BindingKind::Name(name) => {
            env.push_name(name, Type::Error, true, binding.span.clone());
        }
        BindingKind::Wildcard => {}
        BindingKind::Tuple(items) => items.iter().for_each(|b| push_unknown(env, b)),
    }
}

/// Γ ⊢ expr ⇐ expected
fn check_expr(env: &mut TcEnv, expr: &ast::Expr, expected: Type) -> typed::Expr {
    if let ExprKind::If(s) = &expr.kind {
        return check_if(env, s, Some(expected), expr.span.clone());
    }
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
    if !compatible(found.ty, expected) {
        let mut error = mismatch(expected, found.ty, expr.span.clone());
        if let Some(n) = literal(expr).filter(|_| expected == Type::Float64) {
            error = error.help(format!("write `{}.0` for a float", n));
        } else if found.ty.is_number() && expected.is_number() {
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
        let symbol = op.to_string();
        let (l, r) = infer_operands(env, l, r, |env, e| infer_operand(env, e, &symbol));
        let ty = join(l.ty, r.ty);
        return binary(op, l, r, ty, span);
    }
    if let Some((op, l, r)) = comparison(expr) {
        return infer_comparison(env, op, l, r, span);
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
            if !inner.ty.is_number() || !target.is_number() {
                if !matches!(inner.ty, Type::Error | Type::Never) && target != Type::Error {
                    env.error(
                        Diagnostic::error(
                            "E0212",
                            format!("cannot convert `{}` to `{}`", inner.ty, target),
                        )
                        .primary(span.clone(), "only numbers can be converted"),
                    );
                }
                if inner.ty == Type::Never {
                    return inner;
                }
                return error_expr(span);
            }
            return typed::Expr {
                kind: typed::ExprKind::Cast(Box::new(inner)),
                ty: target,
                span,
            };
        }
        ExprKind::Call(callee, args) => return infer_call(env, callee, args, span),
        ExprKind::If(s) => return check_if(env, s, None, span),
        ExprKind::Bool(b) => {
            return typed::Expr {
                kind: typed::ExprKind::Bool(*b),
                ty: Type::Bool,
                span,
            }
        }
        ExprKind::Not(inner) => {
            let inner = Box::new(check_expr(env, inner, Type::Bool));
            return typed::Expr {
                kind: typed::ExprKind::Not(inner),
                ty: Type::Bool,
                span,
            };
        }
        ExprKind::LogicalAnd(l, r) | ExprKind::LogicalOr(l, r) => {
            let l = Box::new(check_expr(env, l, Type::Bool));
            let r = Box::new(check_expr(env, r, Type::Bool));
            let kind = match &expr.kind {
                ExprKind::LogicalAnd(..) => typed::ExprKind::And(l, r),
                _ => typed::ExprKind::Or(l, r),
            };
            return typed::Expr {
                kind,
                ty: Type::Bool,
                span,
            };
        }
        // Integer literals were handled above.
        ExprKind::Number(ast::Number::Float64(f)) => {
            return typed::Expr {
                kind: typed::ExprKind::Float(*f),
                ty: Type::Float64,
                span,
            }
        }
        ExprKind::Tuple(items) if items.is_empty() => "unit values",
        ExprKind::String(_) => "string values",
        ExprKind::Deref(_) | ExprKind::Reference(_) | ExprKind::MutReference(_) => "references",
        ExprKind::Await(_) => "async functions",
        ExprKind::Try(_) | ExprKind::Variant(..) => "`Option` and `Result`",
        ExprKind::Match { .. } => "`match` expressions",
        ExprKind::Tuple(_) | ExprKind::TupleIndex(..) => "tuples",
        ExprKind::Array(_) | ExprKind::Index(..) => "arrays",
        ExprKind::Range(..) | ExprKind::RangeInclusive(..) => "ranges",
        ExprKind::StructLit(..) | ExprKind::DotAccess(..) => "structs",
        ExprKind::FieldAccess(..) | ExprKind::AssocCall(..) => "`::` paths",
        ExprKind::MethodCall(..) => "methods",
        ExprKind::Closure(..) => "closures",
        ExprKind::Pipe(..) => "pipes",
        ExprKind::Concat(..) => "string values",
        _ => "bitwise operators",
    };
    env.unsupported(what, span.clone());
    error_expr(span)
}

fn infer_name(env: &mut TcEnv, name: &str, span: Span) -> typed::Expr {
    if let Some(local) = env.lookup(name) {
        return typed::Expr {
            kind: typed::ExprKind::Local(local.id),
            ty: local.ty,
            span,
        };
    }
    if env.functions.contains_key(name) || is_print(name) {
        env.unsupported("functions as values", span.clone());
    } else {
        env.error(
            Diagnostic::error("E0201", format!("cannot find `{}`", name))
                .primary(span.clone(), "not defined here"),
        );
    }
    error_expr(span)
}

/// Check an `if`, with each branch against `expected` if there is one.
fn check_if(
    env: &mut TcEnv,
    s: &ast::IfStmt,
    expected: Option<Type>,
    span: Span,
) -> typed::Expr {
    let cond = check_expr(env, &s.cond, Type::Bool);

    let (then_block, else_block) = match (&s.else_branch, expected) {
        (None, _) => {
            if let Some(expected) = expected.filter(|e| e.is_value()) {
                env.error(
                    mismatch(expected, Type::Unit, span.clone())
                        .help("add an `else`, so that there is always a value"),
                );
            }
            (check_if_only(env, &s.then_branch, expected), None)
        }
        (Some(other), Some(expected)) => {
            let then_block = check_branch(env, &s.then_branch, expected);
            (then_block, Some(check_branch(env, other, expected)))
        }
        // The first branch decides the type, unless it is only literals.
        (Some(other), None) if literal_block(&s.then_branch) && !literal_block(other) => {
            let other = check_block(env, other, None);
            let then_block = check_other_branch(env, &s.then_branch, other.ty);
            (then_block, Some(other))
        }
        (Some(other), None) => {
            let then_block = check_block(env, &s.then_branch, None);
            let other = check_other_branch(env, other, then_block.ty);
            (then_block, Some(other))
        }
    };

    let ty = match &else_block {
        // Even if the branch diverges, the condition may be false.
        None => Type::Unit,
        Some(other) => join(then_block.ty, other.ty),
    };
    typed::Expr {
        kind: typed::ExprKind::If(Box::new(typed::If {
            cond,
            then_block,
            else_block,
        })),
        ty,
        span,
    }
}

/// Check the block of an `if` without an `else`.
fn check_if_only(env: &mut TcEnv, block: &ast::Block, expected: Option<Type>) -> typed::Block {
    // If a value is expected, the missing `else` has already been reported.
    if let Some(expected) = expected.filter(|e| e.is_value()) {
        return check_block(env, block, Some(expected));
    }
    let checked = check_block(env, block, None);
    if let Some(value) = checked.value.as_ref().filter(|_| checked.ty.is_value()) {
        env.error(
            Diagnostic::error("E0214", "an `if` without an `else` cannot have a value")
                .primary(value.span.clone(), format!("this is `{}`", value.ty))
                .help("add an `else`, or `;` to discard the value"),
        );
    }
    checked
}

/// Check the second branch of an `if`, given the type of the first.
fn check_other_branch(env: &mut TcEnv, block: &ast::Block, first: Type) -> typed::Block {
    match first {
        Type::Never | Type::Error => check_block(env, block, None),
        first => check_branch(env, block, first),
    }
}

fn infer_comparison(
    env: &mut TcEnv,
    op: CompareOp,
    l: &ast::Expr,
    r: &ast::Expr,
    span: Span,
) -> typed::Expr {
    if !op.is_equality() && comparison(l).is_some() {
        infer_expr(env, l);
        infer_expr(env, r);
        env.error(
            Diagnostic::error("E0212", format!("cannot use `{}` on `bool`", op))
                .primary(l.span.clone(), "this is `bool`")
                .help("comparisons do not chain: write `a < b && b < c`"),
        );
        return error_expr(span);
    }
    let (l, r) = infer_operands(env, l, r, |env, e| {
        let found = infer_expr(env, e);
        let rejected = match found.ty {
            Type::Unit => true,
            Type::Bool => !op.is_equality(),
            _ => false,
        };
        if rejected {
            return reject_operand(env, found, &op.to_string());
        }
        found
    });
    typed::Expr {
        kind: typed::ExprKind::Compare(op, Box::new(l), Box::new(r)),
        ty: Type::Bool,
        span,
    }
}

/// Infer two operands that must have the same type. One made only of literals
/// takes the other's type.
fn infer_operands(
    env: &mut TcEnv,
    l: &ast::Expr,
    r: &ast::Expr,
    infer: impl Fn(&mut TcEnv, &ast::Expr) -> typed::Expr,
) -> (typed::Expr, typed::Expr) {
    let check = |env: &mut TcEnv, e: &ast::Expr, other: Type| {
        if other.is_value() {
            check_expr(env, e, other)
        } else {
            infer(env, e)
        }
    };
    if only_literals(l) && !only_literals(r) {
        let r = infer(env, r);
        (check(env, l, r.ty), r)
    } else {
        let l = infer(env, l);
        let r = check(env, r, l.ty);
        (l, r)
    }
}

/// The type of something that is one of two types, which should be the same.
fn join(a: Type, b: Type) -> Type {
    match (a, b) {
        (Type::Never, other) | (other, Type::Never) => other,
        (a, b) if a == b => a,
        _ => Type::Error,
    }
}

fn compatible(found: Type, expected: Type) -> bool {
    found == expected
        || matches!(found, Type::Error | Type::Never)
        || matches!(expected, Type::Error | Type::Never)
}

fn infer_operand(env: &mut TcEnv, expr: &ast::Expr, op: &str) -> typed::Expr {
    let found = infer_expr(env, expr);
    require_number(env, found, op)
}

/// Check an operand against the other one's type, when that is known.
fn check_operand(env: &mut TcEnv, expr: &ast::Expr, other: Type, op: &str) -> typed::Expr {
    if other.is_number() {
        check_expr(env, expr, other)
    } else {
        infer_operand(env, expr, op)
    }
}

fn require_number(env: &mut TcEnv, found: typed::Expr, op: &str) -> typed::Expr {
    if matches!(found.ty, Type::Unit | Type::Bool) {
        return reject_operand(env, found, op);
    }
    found
}

fn reject_operand(env: &mut TcEnv, found: typed::Expr, op: &str) -> typed::Expr {
    env.error(
        Diagnostic::error("E0212", format!("cannot use `{}` on `{}`", op, found.ty))
            .primary(found.span.clone(), format!("this is `{}`", found.ty)),
    );
    error_expr(found.span)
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

    if let Some(local) = env.lookup(name) {
        if local.ty != Type::Error {
            env.error(
                Diagnostic::error("E0205", format!("`{}` is not a function", name))
                    .primary(callee.span.clone(), format!("this is `{}`", local.ty)),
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
        None if is_print(name) => return infer_print(env, name, args, span),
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

fn is_print(name: &str) -> bool {
    name == "print" || name == "println"
}

fn infer_print(env: &mut TcEnv, name: &str, args: &[ast::Expr], span: Span) -> typed::Expr {
    let newline = name == "println";
    let Some((format, values)) = args.split_first() else {
        if newline {
            return print_expr(vec![PrintPart::Text("\n".to_string())], span);
        }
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
            Diagnostic::error(
                "E0209",
                format!("the first argument of `{}` must be a string literal", name),
            )
            .primary(format.span.clone(), "not a string literal")
            .help(format!("write `{}(\"{{}}\", x)`, for example", name)),
        );
        return error_expr(span);
    };
    let mut pieces = match split_format(text) {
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

    if let Some(last) = pieces.last_mut().filter(|_| newline) {
        last.push('\n');
    }

    let mut parts = Vec::new();
    let mut values = values.into_iter();
    for piece in pieces {
        if !piece.is_empty() {
            parts.push(PrintPart::Text(piece));
        }
        parts.extend(values.next().map(PrintPart::Value));
    }
    print_expr(parts, span)
}

fn print_expr(parts: Vec<PrintPart>, span: Span) -> typed::Expr {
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

fn comparison(expr: &ast::Expr) -> Option<(CompareOp, &ast::Expr, &ast::Expr)> {
    match &expr.kind {
        ExprKind::Equal(l, r) => Some((CompareOp::Equal, l, r)),
        ExprKind::NotEqual(l, r) => Some((CompareOp::NotEqual, l, r)),
        ExprKind::Less(l, r) => Some((CompareOp::Less, l, r)),
        ExprKind::LessEq(l, r) => Some((CompareOp::LessEq, l, r)),
        ExprKind::Greater(l, r) => Some((CompareOp::Greater, l, r)),
        ExprKind::GreaterEq(l, r) => Some((CompareOp::GreaterEq, l, r)),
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
        ExprKind::If(s) => {
            literal_block(&s.then_branch) && s.else_branch.as_ref().is_some_and(literal_block)
        }
        _ => literal(expr).is_some(),
    }
}

fn literal_block(block: &ast::Block) -> bool {
    block.kind.implicit_return.as_ref().is_some_and(only_literals)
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
