//! Name resolution and bidirectional type checking.
//!
//! `check_expr` pushes an expected type into an expression and `infer_expr`
//! works one out. Integer literals take their type from the expected one, and
//! are `i64` when there is none.
//!
//! Error codes: E02xx for names and types, E0301 for features that parse but
//! cannot be compiled yet.

use crate::analysis::typed;
use crate::analysis::typed::{BinaryOp, CompareOp, FnId, LocalId, PrintPart, Type};
use crate::analysis::{borrows, mono, moves};
use crate::ast;
use crate::ast::{AssignOp, BindingKind, DeclKind, ExprKind, ParamMode, StmtKind, TypeKind};
use crate::diagnostics::{Diagnostic, Span};
use std::collections::{HashMap, HashSet};

/// The prelude's functions are named this, then the method they provide.
/// The driver adds the prelude, src/std/prelude.cblr, to every program.
const PRELUDE_VEC: &str = "cobblr_vec_";

/// The prelude's methods of text are named this, then the method.
const PRELUDE_TEXT: &str = "cobblr_str_";

/// Check a whole program, reporting every error found rather than just the first.
///
/// With syntax errors, the AST has `Error` in place of what was missing, and
/// `syntax_errors` are where type errors may only follow from them, which are
/// not reported. Nor are moves and borrows checked, which needs a program
/// without errors. `syntax_errors` is empty only if there were none.
pub fn type_check(
    root: &ast::Program,
    syntax_errors: &[Span],
) -> Result<typed::Program, Vec<Diagnostic>> {
    let mut env = TcEnv {
        syntax_errors: syntax_errors.to_vec(),
        ..TcEnv::default()
    };
    let declared = env.declare(root);
    // Messages name the prelude's functions as the methods they provide.
    for (name, id) in &env.functions {
        let shown = match (
            name.strip_prefix(PRELUDE_VEC),
            name.strip_prefix(PRELUDE_TEXT),
        ) {
            (Some(method), _) => format!("Vec::{}", method),
            (_, Some(method)) => format!("String::{}", method),
            _ => continue,
        };
        if let Some(id) = id {
            let sig = &mut env.signatures[id.0];
            sig.full_name = shown;
            sig.prelude = true;
        }
    }

    let functions = declared
        .iter()
        .map(|f| check_fn(&mut env, f))
        .collect::<Vec<_>>();

    let main = check_main(&mut env);
    match main {
        Some(main) if env.errors.is_empty() && syntax_errors.is_empty() => {
            let globals = std::mem::take(&mut env.globals);
            let program = typed::Program {
                functions,
                main,
                types: env.types,
                // Each has a value once there are no errors.
                globals: globals.into_iter().flatten().collect(),
            };
            // Moves are checked on the typed program, so only once it has one.
            let mut errors = moves::check(&program);
            if errors.is_empty() {
                errors = borrows::check(&program);
            }
            if !errors.is_empty() {
                return Err(errors);
            }
            // A copy of each generic function for each set of type arguments.
            mono::instantiate(program)
        }
        _ => Err(env.errors),
    }
}

struct FnDecl<'a> {
    name: &'a ast::Ident,
    params: &'a [ast::Param],
    ret: Option<&'a ast::TypeExpr>,
    body: &'a ast::Block,
    sig: Signature,
    /// The type parameters in scope in its body.
    type_params: Vec<TypeParam>,
    /// For a method, the type of its `impl`, which `Self` names.
    self_type: Option<Type>,
    /// A curried function's second group of parameters: it returns a
    /// closure taking them, whose body is the function's.
    curried: Option<&'a [ast::Param]>,
    /// The module it is declared in, whose names its body sees.
    module: String,
    /// Whether it is an `extern fn` of the C runtime, with no body.
    external: bool,
    is_async: bool,
}

#[derive(Clone)]
struct Signature {
    name: ast::Ident,
    /// What it is called in messages and in the IR: `area`, or for a method
    /// `Rect::area`.
    full_name: String,
    params: Vec<Type>,
    ret: Type,
    ret_span: Option<Span>,
    /// The names of its type parameters: a generic `impl`'s, then its own.
    generics: Vec<String>,
    /// The bounds of each of those.
    bounds: Vec<typed::Bounds>,
    /// How a method takes `self`, if it does: `self`, `&self` or `&mut self`.
    receiver: Option<ParamMode>,
    curried: bool,
    /// Whether it is the prelude's, whose spans are not in the user's file.
    prelude: bool,
    /// Whether it is an `async fn`, whose `ret` is then a `Future`.
    is_async: bool,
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
    /// The structs and enums declared so far, and `Option` and `Result`.
    types: typed::Types,
    /// The struct and enum types by name, and where they are declared.
    type_names: HashMap<String, Type>,
    type_spans: HashMap<String, Span>,
    /// Each struct's fields' default values, checked where they are used, as
    /// each function has its own locals.
    defaults: Vec<Vec<Option<ast::Expr>>>,
    /// Each type's methods and associated functions, by the type's name;
    /// `None` for one that could not be declared.
    methods: HashMap<String, HashMap<String, Option<FnId>>>,
    method_spans: HashMap<String, HashMap<String, Span>>,
    /// Traits declared in the program, by name: indexes in `types.traits`.
    trait_names: HashMap<String, usize>,
    /// The type parameters in scope, by name: of the generic function, struct,
    /// enum or `impl` being declared or checked.
    type_params: Vec<TypeParam>,
    /// The type of the `impl` being declared or checked, which `Self` names.
    self_type: Option<Type>,
    scopes: Vec<HashMap<String, Local>>,
    next_local: usize,
    names: HashMap<LocalId, String>,
    /// The return type of the function being checked, and where it is written.
    ret: Option<Type>,
    ret_span: Option<Span>,
    /// The loops being checked, and whether each has a `break`.
    loops: Vec<bool>,
    /// In a closure whose result type is not known, the types its
    /// `return`s give, and where.
    closure_returns: Option<Vec<(Type, Span)>>,
    /// Whether the function being checked is an `async fn`, where `await`
    /// may be used.
    in_async: bool,
    errors: Vec<Diagnostic>,
    /// Where type errors may only follow from syntax errors.
    syntax_errors: Vec<Span>,
    /// Global variables by name, as indexes in `global_decls`, which are
    /// their indexes in the typed program too.
    global_names: HashMap<String, usize>,
    global_decls: Vec<GlobalDecl>,
    /// Each global's value, once checked; `None` after an error.
    globals: Vec<Option<typed::Global>>,
    /// The module being declared or checked: its path, as `shapes::circle`,
    /// or empty for the program's own top level. Items are known by their
    /// path within all the modules, as `shapes::circle::area`.
    module: String,
    /// Each module, by path, and the module it is in.
    modules: HashMap<String, String>,
    /// What each module's `use` declarations bring in: names, and the paths
    /// they stand for, as written there.
    imports: HashMap<String, HashMap<String, String>>,
    /// For each item by path, the module it is declared in and whether it is
    /// `pub`. A method is `Type::method`.
    visibility: HashMap<String, (String, bool)>,
    /// Which fields of each struct, by index, are `pub`.
    public_fields: HashMap<usize, Vec<bool>>,
}

/// A declaration and the module it is in, once the modules are flattened.
struct Item<'a> {
    module: String,
    public: bool,
    decl: &'a ast::Decl,
}

fn in_module(module: &str, name: &str) -> String {
    if module.is_empty() {
        name.to_string()
    } else {
        format!("{}::{}", module, name)
    }
}

fn within(inner: &str, outer: &str) -> bool {
    outer.is_empty() || inner == outer || inner.starts_with(&format!("{}::", outer))
}

fn path_text(path: &ast::Path) -> String {
    match path {
        ast::Path::Single(id) => id.kind.clone(),
        ast::Path::Nested(base, id) => format!("{}::{}", path_text(base), id.kind),
    }
}

/// `let NAME: T = value;` at the top level. Globals may use each other in
/// any order, so each is checked when first needed.
struct GlobalDecl {
    name: ast::Ident,
    ty: Option<ast::TypeExpr>,
    value: ast::Expr,
    state: GlobalState,
    /// The module it is declared in, whose names its value sees.
    module: String,
}

#[derive(Clone)]
enum GlobalState {
    Unchecked,
    /// Being checked: meeting it again means its value uses itself.
    Checking,
    /// Its type, which an error may leave as `Error`.
    Done(Type),
}

impl TcEnv {
    /// `name` declared in the module being declared.
    fn qualify(&self, name: &str) -> String {
        in_module(&self.module, name)
    }

    /// The paths a name may stand for in the module being checked, most
    /// likely first: in that module, brought in by its `use`, or at the top
    /// level, which every module sees. A path may start with `crate`,
    /// `self` or `super`, or with a module any of those ways.
    fn candidates(&self, name: &str) -> Vec<String> {
        self.candidates_from(&self.module, name, 0)
    }

    fn candidates_from(&self, module: &str, name: &str, depth: usize) -> Vec<String> {
        let (first, rest) = match name.split_once("::") {
            Some((first, rest)) => (first, Some(rest)),
            None => (name, None),
        };
        let join = |base: &str| match rest {
            Some(rest) => in_module(base, rest),
            None => base.to_string(),
        };
        match first {
            "crate" => return rest.map(str::to_string).into_iter().collect(),
            "self" => return vec![join(module)],
            "super" => {
                let parent = self.modules.get(module).cloned().unwrap_or_default();
                return match rest {
                    Some(rest) => self.candidates_from(&parent, &format!("self::{}", rest), depth),
                    None => vec![parent],
                };
            }
            _ => {}
        }
        let mut found = vec![join(&in_module(module, first))];
        if depth < 8 {
            if let Some(path) = self.imports.get(module).and_then(|i| i.get(first)) {
                for base in self.candidates_from(module, path, depth + 1) {
                    found.push(join(&base));
                }
            }
        }
        found.push(name.to_string());
        found
    }

    /// Whether the item `path`, declared as `visibility` records, can be
    /// used from the module being checked: it is `pub`, or that module is
    /// inside the one declaring it. So are the modules on the way.
    fn can_see(&self, path: &str) -> bool {
        let mut prefix = String::new();
        for part in path.split("::") {
            prefix = in_module(&prefix, part);
            if let Some((owner, public)) = self.visibility.get(&prefix) {
                if !public && !within(&self.module, owner) {
                    return false;
                }
            }
        }
        true
    }

    /// Report the use of an item that is not `pub` outside its module.
    /// True if it was reported.
    fn report_private(&mut self, path: &str, span: &Span) -> bool {
        if self.can_see(path) {
            return false;
        }
        let mut prefix = String::new();
        let mut hidden = path.to_string();
        for part in path.split("::") {
            prefix = in_module(&prefix, part);
            if matches!(self.visibility.get(&prefix), Some((owner, false)) if !within(&self.module, owner))
            {
                hidden = prefix.clone();
                break;
            }
        }
        let owner = self
            .visibility
            .get(&hidden)
            .map(|(o, _)| o.clone())
            .unwrap_or_default();
        let place = if owner.is_empty() {
            "the top level".to_string()
        } else {
            format!("module `{}`", owner)
        };
        self.error(
            Diagnostic::error("E0252", format!("`{}` is private", hidden))
                .primary(span.clone(), "used outside its module")
                .note(format!("it is declared in {} without `pub`", place))
                .help("add `pub` before its declaration"),
        );
        true
    }

    /// The function a name or path stands for: `Some(None)` if it exists but
    /// could not be declared.
    fn function_named(&self, name: &str) -> Option<Option<FnId>> {
        self.candidates(name)
            .iter()
            .find_map(|path| self.functions.get(path).copied())
    }

    fn global_named(&self, name: &str) -> Option<usize> {
        self.candidates(name)
            .iter()
            .find_map(|path| self.global_names.get(path).copied())
    }

    fn trait_named(&self, name: &str) -> Option<usize> {
        self.candidates(name)
            .iter()
            .find_map(|path| self.trait_names.get(path).copied())
    }

    /// Record the modules and `use` declarations in `decls`, in the module
    /// `module`, and list the other declarations with the module they are in.
    fn flatten<'a>(&mut self, decls: &'a [ast::Decl], module: &str, items: &mut Vec<Item<'a>>) {
        for decl in decls {
            let (decl, public) = match &decl.kind {
                DeclKind::Pub(inner) => (&**inner, true),
                _ => (decl, false),
            };
            match &decl.kind {
                DeclKind::Module(name, body) => {
                    let path = in_module(module, &name.kind);
                    self.modules.insert(path.clone(), module.to_string());
                    self.visibility
                        .insert(path.clone(), (module.to_string(), public));
                    self.flatten(body.as_deref().unwrap_or(&[]), &path, items);
                }
                DeclKind::Import(path, names) => {
                    let path = path_text(path);
                    let imports = self.imports.entry(module.to_string()).or_default();
                    match names {
                        None => {
                            let name = path.rsplit("::").next().unwrap_or(&path).to_string();
                            imports.insert(name, path);
                        }
                        Some(names) => {
                            for name in names {
                                imports
                                    .insert(name.kind.clone(), format!("{}::{}", path, name.kind));
                            }
                        }
                    }
                }
                _ => items.push(Item {
                    module: module.to_string(),
                    public,
                    decl,
                }),
            }
        }
    }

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
        self.names.insert(id, name.to_string());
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

    /// A local with no name, for values the compiler itself introduces.
    fn fresh_local(&mut self) -> LocalId {
        let id = LocalId(self.next_local);
        self.next_local += 1;
        id
    }

    fn lookup(&self, name: &str) -> Option<Local> {
        self.scopes.iter().rev().find_map(|s| s.get(name).cloned())
    }

    /// Report an error, unless it is at a syntax error: the `Error` that took
    /// the place of what was missing may well be its cause.
    fn error(&mut self, diagnostic: Diagnostic) {
        if !diagnostic
            .primary_span()
            .is_some_and(|at| self.at_syntax_error(&at))
        {
            self.errors.push(diagnostic);
        }
    }

    /// Whether `span` overlaps text where errors may only follow from syntax
    /// errors. An empty syntax error, such as a missing `,`, counts as the
    /// character after it, so it is not part of what comes before.
    fn at_syntax_error(&self, span: &Span) -> bool {
        self.syntax_errors
            .iter()
            .any(|e| e.start < span.end && span.start < e.end.max(e.start + 1))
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
        let mut items = Vec::new();
        self.flatten(&root.decls, "", &mut items);
        self.declare_types(&items);

        let mut declared = Vec::new();
        let mut seen: HashMap<String, Span> = HashMap::new();
        for item in &items {
            self.module = item.module.clone();
            let decl = item.decl;
            match &decl.kind {
                DeclKind::Function(..) | DeclKind::AsyncFunction(..) => {
                    let Some(name) = self.declare_name(decl, &mut seen) else {
                        continue;
                    };
                    let path = self.qualify(&name);
                    self.functions.insert(path.clone(), None);
                    self.visibility.insert(path.clone(), (item.module.clone(), item.public));
                    if let Some(f) = self.declare_fn(decl, None) {
                        self.functions.insert(path, Some(FnId(self.signatures.len() - 1)));
                        declared.push(f);
                    }
                }
                DeclKind::Extern(name, params, ret) => {
                    if let Some(f) = self.declare_extern(name, params, ret, item.public, &mut seen) {
                        declared.push(f);
                    }
                }
                DeclKind::Impl(generics, target, body) => {
                    self.declare_impl(generics, target, body, &mut declared)
                }
                DeclKind::ImplTrait(generics, trait_ty, target, body) => {
                    self.declare_trait_impl(generics, trait_ty, target, body, &mut declared)
                }
                DeclKind::Let(binding, ty, value) => {
                    self.declare_global(binding, ty.as_ref(), value, &mut seen);
                    if let BindingKind::Name(name) = &binding.kind {
                        self.visibility.insert(self.qualify(name), (item.module.clone(), item.public));
                    }
                }
                DeclKind::LetMut(binding, ..) => self.error(
                    Diagnostic::error("E0244", "a global variable cannot be `mut`")
                        .primary(binding.span.clone(), "globals cannot change")
                        .help("make it a local variable in the function that changes it, or pass it as `&mut`"),
                ),
                DeclKind::Trait(..) => {}
                DeclKind::Struct(..) | DeclKind::Enum(..) | DeclKind::Derived(..) => {}
                other => {
                    let what = unsupported_decl(other);
                    self.unsupported(what, decl.span.clone());
                }
            }
        }
        self.module.clear();
        // Globals are checked once every name is known, before the
        // functions that use them.
        for id in 0..self.global_decls.len() {
            check_global(self, id);
        }
        declared
    }

    /// The name of a function, unless it is taken; reports it if it is.
    fn declare_name(
        &mut self,
        decl: &ast::Decl,
        seen: &mut HashMap<String, Span>,
    ) -> Option<String> {
        let (DeclKind::Function(name, ..) | DeclKind::AsyncFunction(name, ..)) = &decl.kind else {
            return None;
        };
        let key = self.qualify(&name.kind);
        if let Some(first) = seen.get(&key) {
            self.error(
                Diagnostic::error("E0202", format!("`{}` is defined twice", name.kind))
                    .primary(name.span.clone(), "defined again here")
                    .secondary(first.clone(), "first defined here"),
            );
            return None;
        }
        seen.insert(key, name.span.clone());
        Some(name.kind.clone())
    }

    /// Record a global, to be checked once every name is known.
    fn declare_global(
        &mut self,
        binding: &ast::Binding,
        ty: Option<&ast::TypeExpr>,
        value: &ast::Expr,
        seen: &mut HashMap<String, Span>,
    ) {
        let BindingKind::Name(name) = &binding.kind else {
            self.unsupported("tuple patterns in global variables", binding.span.clone());
            return;
        };
        let path = self.qualify(name);
        if let Some(first) = seen.get(&path) {
            self.error(
                Diagnostic::error("E0202", format!("`{}` is defined twice", name))
                    .primary(binding.span.clone(), "defined again here")
                    .secondary(first.clone(), "first defined here"),
            );
            return;
        }
        seen.insert(path.clone(), binding.span.clone());
        self.global_names.insert(path, self.global_decls.len());
        self.global_decls.push(GlobalDecl {
            name: ast::Ident::new(name.clone(), binding.span.clone()),
            ty: ty.cloned(),
            value: value.clone(),
            state: GlobalState::Unchecked,
            module: self.module.clone(),
        });
        self.globals.push(None);
    }

    /// Declare a function, or a method of `self_type`, adding its signature.
    /// `None` if it cannot be compiled, which has been reported.
    fn declare_fn<'a>(
        &mut self,
        decl: &'a ast::Decl,
        self_type: Option<&Type>,
    ) -> Option<FnDecl<'a>> {
        let (name, generics, groups, ret, body, is_async) = match &decl.kind {
            DeclKind::Function(n, g, p, r, b) => (n, g, p, r, b, false),
            DeclKind::AsyncFunction(n, g, p, r, b) => (n, g, p, r, b, true),
            _ => return None,
        };
        // `fn add(a: int)(b: int) -> int` takes `a`, and gives a function
        // taking `b`.
        let (params, curried) = match groups.as_slice() {
            [params] => (params, None),
            [params, second] => (params, Some(second.as_slice())),
            _ => {
                self.unsupported("more than two groups of parameters", name.span.clone());
                return None;
            }
        };
        // A method's own type parameters come after its `impl`'s.
        let outer = self.enter_generics(generics);
        let mut decl = self.declare_fn_in_scope(name, params, ret, body, self_type, curried);
        self.type_params = outer;
        // Calling an `async fn` gives a future of its result.
        if is_async {
            if curried.is_some() {
                self.unsupported("curried `async` functions", name.span.clone());
                return None;
            }
            decl.is_async = true;
            decl.sig.is_async = true;
            decl.sig.ret = Type::Future(Box::new(decl.sig.ret.clone()));
            if let Some(sig) = self.signatures.last_mut() {
                *sig = decl.sig.clone();
            }
        }
        Some(decl)
    }

    fn declare_fn_in_scope<'a>(
        &mut self,
        name: &'a ast::Ident,
        params: &'a [ast::Param],
        ret: &'a Option<ast::TypeExpr>,
        body: &'a ast::Block,
        self_type: Option<&Type>,
        curried: Option<&'a [ast::Param]>,
    ) -> FnDecl<'a> {
        let mut receiver = None;
        let mut param_types = Vec::new();
        for (i, param) in params.iter().enumerate() {
            if param.name.kind != "self" {
                param_types.push(self.param_type(param));
                continue;
            }
            match self_type {
                Some(ty) if i == 0 && param.ty.is_none() => {
                    receiver = Some(param.mode);
                    param_types.push(match param.mode {
                        ParamMode::Value => ty.clone(),
                        ParamMode::Ref => Type::Ref(Box::new(ty.clone()), false),
                        ParamMode::MutRef => Type::Ref(Box::new(ty.clone()), true),
                    });
                }
                Some(_) if i == 0 => {
                    self.error(
                        Diagnostic::error("E0204", "`self` has the type of the `impl`")
                            .primary(param.name.span.clone(), "remove the type")
                            .help("write `self`, `&self` or `&mut self`"),
                    );
                    param_types.push(Type::Error);
                }
                _ => {
                    self.error(
                        Diagnostic::error(
                            "E0204",
                            "`self` can only be the first parameter of a method",
                        )
                        .primary(param.name.span.clone(), "not allowed here"),
                    );
                    param_types.push(Type::Error);
                }
            }
        }

        let full_name = match self_type {
            Some(ty) => format!("{}::{}", ty, name.kind),
            None => self.qualify(&name.kind),
        };
        let mut ret_ty = ret.as_ref().map_or(Type::Unit, |t| self.resolve_type(t));
        if let Some(second) = curried {
            let second: Vec<Type> = second.iter().map(|p| self.param_type(p)).collect();
            ret_ty = Type::Fn(second, Box::new(ret_ty));
        }
        let sig = Signature {
            name: name.clone(),
            full_name,
            params: param_types,
            ret: ret_ty,
            curried: curried.is_some(),
            prelude: false,
            is_async: false,
            ret_span: ret.as_ref().map(|t| t.span.clone()),
            generics: self.type_params.iter().map(|(n, ..)| n.clone()).collect(),
            bounds: self.bounds(),
            receiver,
        };
        self.signatures.push(sig.clone());
        FnDecl {
            name,
            params,
            ret: ret.as_ref(),
            body,
            sig,
            type_params: self.type_params.clone(),
            self_type: self_type.cloned(),
            curried,
            module: self.module.clone(),
            external: false,
            is_async: false,
        }
    }

    /// `extern fn name(params) -> ret;` in the standard library: a function
    /// of the C runtime. What crosses to C must be a number or a reference,
    /// which every platform passes the same way.
    fn declare_extern<'a>(
        &mut self,
        name: &'a ast::Ident,
        params: &'a [ast::Param],
        ret: &'a Option<ast::TypeExpr>,
        public: bool,
        seen: &mut HashMap<String, Span>,
    ) -> Option<FnDecl<'a>> {
        if self.module != "std" && !self.module.starts_with("std::") {
            self.error(
                Diagnostic::error(
                    "E0254",
                    "only the standard library can declare `extern` functions",
                )
                .primary(name.span.clone(), "not in `std`"),
            );
            return None;
        }
        let path = self.qualify(&name.kind);
        if let Some(first) = seen.insert(path.clone(), name.span.clone()) {
            self.error(
                Diagnostic::error("E0202", format!("`{}` is defined twice", name.kind))
                    .primary(name.span.clone(), "defined again here")
                    .secondary(first, "first defined here"),
            );
            return None;
        }
        // Nothing reads it: an external function's body is not checked.
        let body: &'a ast::Block = Box::leak(Box::new(ast::Block::new(
            ast::BlockKind::new(Vec::new(), None),
            name.span.clone(),
        )));
        let mut decl = self.declare_fn_in_scope(name, params, ret, body, None, None);
        decl.external = true;
        let crosses = |ty: &Type| {
            matches!(
                ty,
                Type::Int32
                    | Type::Int64
                    | Type::Float32
                    | Type::Float64
                    | Type::Char
                    | Type::Ref(..)
            )
        };
        let sig = decl.sig.clone();
        if let Some(bad) = sig
            .params
            .iter()
            .chain([&sig.ret])
            .find(|t| !crosses(t) && **t != Type::Unit)
        {
            self.error(
                Diagnostic::error("E0254", format!("`{}` cannot be passed to or from C", bad))
                    .primary(name.span.clone(), "in this `extern` function")
                    .note("only numbers and references can"),
            );
        }
        self.visibility
            .insert(path.clone(), (self.module.clone(), public));
        self.functions
            .insert(path, Some(FnId(self.signatures.len() - 1)));
        Some(decl)
    }

    /// `impl Type { ... }`: methods and associated functions of a struct or enum.
    fn declare_impl<'a>(
        &mut self,
        generics: &[ast::GenericParam],
        target: &ast::TypeExpr,
        body: &'a [ast::Decl],
        declared: &mut Vec<FnDecl<'a>>,
    ) {
        let outer = self.enter_generics(generics);
        let ty = self.resolve_type(target);
        let own = match &ty {
            Type::Struct(..) => true,
            Type::Enum(named, _) => named.id != typed::OPTION && named.id != typed::RESULT,
            _ => false,
        };
        if !own {
            if ty != Type::Error {
                self.error(
                    Diagnostic::error("E0233", format!("cannot add methods to `{}`", ty))
                        .primary(target.span.clone(), "not declared in this program")
                        .note("methods can only be added to your own structs and enums"),
                );
            }
            self.type_params = outer;
            return;
        }
        // Methods are found by the type's name, whatever its type arguments.
        let Some(key) = method_key(&ty) else {
            self.type_params = outer;
            return;
        };
        self.self_type = Some(ty.clone());
        for decl in body {
            let (decl, public) = match &decl.kind {
                DeclKind::Pub(inner) => (&**inner, true),
                _ => (decl, false),
            };
            let mut seen = self.method_spans.remove(&key).unwrap_or_default();
            let name = self.declare_name(decl, &mut seen);
            self.method_spans.insert(key.clone(), seen);
            let Some(name) = name else {
                continue;
            };
            self.visibility
                .insert(format!("{}::{}", ty, name), (self.module.clone(), public));
            let methods = self.methods.entry(key.clone()).or_default();
            methods.insert(name.clone(), None);
            if let Some(f) = self.declare_fn(decl, Some(&ty)) {
                let id = FnId(self.signatures.len() - 1);
                self.methods
                    .entry(key.clone())
                    .or_default()
                    .insert(name, Some(id));
                declared.push(f);
            }
        }
        self.self_type = None;
        self.type_params = outer;
    }

    /// A method or associated function of a type, if it has one by that name.
    /// `Some(None)` if it exists but could not be declared.
    fn method(&self, ty: &Type, name: &str) -> Option<Option<FnId>> {
        self.methods.get(&method_key(ty)?)?.get(name).copied()
    }

    fn type_path(&self, name: &str) -> Option<String> {
        self.candidates(name)
            .into_iter()
            .find(|path| self.type_names.contains_key(path))
    }

    /// The struct or enum a name refers to, including `Self` in an `impl`.
    fn type_by_name(&self, name: &str) -> Option<Type> {
        match name {
            "Self" => self.self_type.clone(),
            _ => self
                .candidates(name)
                .iter()
                .find_map(|path| self.type_names.get(path).cloned()),
        }
    }

    /// Declare the structs and enums: first every name, so that a type can
    /// refer to one declared after it, then their fields.
    fn declare_types(&mut self, items: &[Item]) {
        let mut found = Vec::new();
        for item in items {
            self.module = item.module.clone();
            let decl = item.decl;
            let (inner, derives) = match &decl.kind {
                DeclKind::Derived(derives, inner) => (&**inner, derives.as_slice()),
                _ => (decl, &[][..]),
            };
            match &inner.kind {
                DeclKind::Struct(name, generics, _) | DeclKind::Enum(name, generics, _) => {
                    if !self.define_type_name(name) {
                        continue;
                    }
                    let derives = self.derives(derives);
                    // A generic type is recorded with its parameters as its
                    // arguments: `Pair<T>`.
                    let params = type_params(generics);
                    // Bounds belong where values are used: functions and impls.
                    if let Some(bounded) = generics.iter().find(|g| !g.bounds.is_empty()) {
                        self.error(
                            Diagnostic::error(
                                "E0236",
                                "a struct or enum cannot bound its type parameters",
                            )
                            .primary(bounded.bounds[0].span.clone(), "remove this")
                            .help("put the bound on the functions and `impl` blocks that need it"),
                        );
                    }
                    // Known, and shown, by its path within all the modules.
                    let path = self.qualify(&name.kind);
                    self.visibility
                        .insert(path.clone(), (item.module.clone(), item.public));
                    let ty = match &inner.kind {
                        DeclKind::Struct(..) => {
                            let named = named(self.types.structs.len(), &path);
                            self.types.structs.push(typed::StructDef {
                                name: path.clone(),
                                fields: Vec::new(),
                                derives,
                                params: generics.len(),
                            });
                            self.defaults.push(Vec::new());
                            Type::Struct(named, params)
                        }
                        _ => {
                            let named = named(self.types.enums.len(), &path);
                            self.types.enums.push(typed::EnumDef {
                                name: path.clone(),
                                params: generics.len(),
                                variants: Vec::new(),
                                derives,
                            });
                            Type::Enum(named, params)
                        }
                    };
                    self.type_names.insert(path, ty.clone());
                    found.push((inner, ty, item.module.clone()));
                }
                DeclKind::Trait(name, _) => {
                    if self.define_type_name(name) {
                        let path = self.qualify(&name.kind);
                        self.visibility
                            .insert(path.clone(), (item.module.clone(), item.public));
                        self.trait_names
                            .insert(path.clone(), self.types.traits.len());
                        self.types.traits.push(typed::TraitDef {
                            name: path,
                            methods: Vec::new(),
                        });
                    }
                }
                _ => {}
            }
        }

        for (decl, ty, module) in &found {
            self.module = module.clone();
            let generics = match &decl.kind {
                DeclKind::Struct(_, generics, _) | DeclKind::Enum(_, generics, _) => generics,
                _ => continue,
            };
            let outer = self.enter_generics(generics);
            match (&decl.kind, ty) {
                (DeclKind::Struct(_, _, members), Type::Struct(named, _)) => {
                    self.declare_fields(named.id, members)
                }
                (DeclKind::Enum(_, _, variants), Type::Enum(named, _)) => {
                    self.declare_variants(named.id, variants)
                }
                _ => {}
            }
            self.type_params = outer;
        }
        // Traits, once every type they may mention is known.
        for item in items {
            self.module = item.module.clone();
            if let DeclKind::Trait(name, methods) = &item.decl.kind {
                if let Some(&id) = self.trait_names.get(&self.qualify(&name.kind)) {
                    self.declare_trait_methods(id, methods);
                }
            }
        }
        for (decl, ty, module) in &found {
            self.module = module.clone();
            let name = match &decl.kind {
                DeclKind::Struct(name, ..) | DeclKind::Enum(name, ..) => name,
                _ => continue,
            };
            self.check_derives(ty, name);
            self.check_not_recursive(ty, name);
        }
    }

    /// Bring type parameters into scope, checking their names. Returns the
    /// ones in scope before, to restore.
    fn enter_generics(&mut self, generics: &[ast::GenericParam]) -> Vec<TypeParam> {
        let outer = self.type_params.clone();
        let mut seen: HashMap<&str, Span> = HashMap::new();
        let offset = self.type_params.len();
        for (i, param) in generics.iter().enumerate() {
            let name = &param.name;
            let ty = Type::param(offset + i, &name.kind);
            if let Some(first) = seen.insert(&name.kind, name.span.clone()) {
                self.error(
                    Diagnostic::error(
                        "E0202",
                        format!("type parameter `{}` is defined twice", name.kind),
                    )
                    .primary(name.span.clone(), "defined again here")
                    .secondary(first, "first defined here"),
                );
            }
            let bounds = self.resolve_bounds(&param.bounds);
            self.type_params.push((name.kind.clone(), ty, bounds));
        }
        outer
    }

    /// `Copy`, `PartialEq` and the traits declared in the program.
    fn resolve_bounds(&mut self, names: &[ast::Ident]) -> typed::Bounds {
        let mut bounds = typed::Bounds::default();
        for name in names {
            match name.kind.as_str() {
                "Copy" => bounds.copy = true,
                "PartialEq" => bounds.eq = true,
                "Clone" => bounds.clone = true,
                // Every type can be printed already.
                "Debug" => {}
                other => match self.trait_named(other) {
                    Some(id) => bounds.traits.push(id),
                    None => self.error(
                        Diagnostic::error("E0236", format!("unknown trait `{}`", other))
                            .primary(name.span.clone(), "not found"),
                    ),
                },
            }
        }
        bounds
    }

    /// The bounds of the type parameters in scope, by their numbers.
    fn bounds(&self) -> Vec<typed::Bounds> {
        self.type_params.iter().map(|(_, _, b)| b.clone()).collect()
    }

    fn is_copy(&self, ty: &Type) -> bool {
        self.types.is_copy_where(ty, &self.bounds())
    }

    fn is_clone(&self, ty: &Type) -> bool {
        ty.has_error() || self.types.is_clone_where(ty, &self.bounds())
    }

    fn is_eq(&self, ty: &Type) -> bool {
        self.types.is_eq_where(ty, &self.bounds())
    }

    /// A trait's method signatures. `Self` in them is type parameter 0, for
    /// the type the trait will be implemented for.
    fn declare_trait_methods(&mut self, id: usize, methods: &[ast::TraitMethod]) {
        let this = Type::param(0, "Self");
        self.self_type = Some(this.clone());
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for method in methods {
            if let Some(first) = seen.insert(&method.name.kind, method.name.span.clone()) {
                self.error(
                    Diagnostic::error("E0202", format!("`{}` is declared twice", method.name.kind))
                        .primary(method.name.span.clone(), "declared again here")
                        .secondary(first, "first declared here"),
                );
                continue;
            }
            let mut has_self = false;
            let mut params = Vec::new();
            for (i, param) in method.params.iter().enumerate() {
                if param.name.kind != "self" {
                    params.push(self.param_type(param));
                } else if i == 0 && param.ty.is_none() {
                    has_self = true;
                    params.push(match param.mode {
                        ParamMode::Value => this.clone(),
                        ParamMode::Ref => Type::Ref(Box::new(this.clone()), false),
                        ParamMode::MutRef => Type::Ref(Box::new(this.clone()), true),
                    });
                } else {
                    self.error(
                        Diagnostic::error(
                            "E0204",
                            "`self` can only be the first parameter, without a type",
                        )
                        .primary(param.name.span.clone(), "not allowed here"),
                    );
                    params.push(Type::Error);
                }
            }
            let ret = method
                .ret
                .as_ref()
                .map_or(Type::Unit, |t| self.resolve_type(t));
            self.types.traits[id].methods.push(typed::TraitMethodDef {
                name: method.name.kind.clone(),
                params,
                ret,
                has_self,
            });
        }
        self.self_type = None;
    }

    /// `impl<T: Bound> Trait for Target { ... }`: the trait's methods for a
    /// type, which may be any type. Each must match the trait's signature,
    /// with `Self` as the target.
    fn declare_trait_impl<'a>(
        &mut self,
        generics: &[ast::GenericParam],
        trait_ty: &ast::TypeExpr,
        target: &ast::TypeExpr,
        body: &'a [ast::Decl],
        declared: &mut Vec<FnDecl<'a>>,
    ) {
        let outer = self.enter_generics(generics);
        let trait_id = match &trait_ty.kind {
            TypeKind::Custom(name) => match self.trait_named(name) {
                Some(id) => Some(id),
                None if name == "Copy" || name == "PartialEq" => {
                    self.error(
                        Diagnostic::error(
                            "E0236",
                            format!("`{}` is derived, not implemented", name),
                        )
                        .primary(trait_ty.span.clone(), "not a trait to implement")
                        .help(format!(
                            "write `#derive({})` before the type's declaration",
                            name
                        )),
                    );
                    None
                }
                None => {
                    self.error(
                        Diagnostic::error("E0236", format!("unknown trait `{}`", name))
                            .primary(trait_ty.span.clone(), "not found"),
                    );
                    None
                }
            },
            _ => {
                self.error(
                    Diagnostic::error("E0236", "expected the name of a trait")
                        .primary(trait_ty.span.clone(), "not a trait"),
                );
                None
            }
        };
        let target_ty = self.resolve_type(target);
        let (Some(trait_id), false) = (trait_id, target_ty.has_error()) else {
            self.type_params = outer;
            return;
        };
        let def = self.types.traits[trait_id].clone();
        if self
            .types
            .impls
            .iter()
            .any(|i| i.trait_id == trait_id && could_overlap(&i.target, &target_ty))
        {
            self.error(
                Diagnostic::error(
                    "E0238",
                    format!("`{}` is implemented twice for `{}`", def.name, target_ty),
                )
                .primary(target.span.clone(), "already implemented for this type")
                .note("an earlier impl covers it, perhaps through a type parameter"),
            );
            self.type_params = outer;
            return;
        }

        self.self_type = Some(target_ty.clone());
        let this = [target_ty.clone()];
        let mut methods: Vec<Option<FnId>> = vec![None; def.methods.len()];
        let mut seen = HashMap::new();
        let mut ok = true;
        for decl in body {
            // A trait's methods are as visible as the trait: `pub` adds nothing.
            let decl = match &decl.kind {
                DeclKind::Pub(inner) => &**inner,
                _ => decl,
            };
            let Some(name) = self.declare_name(decl, &mut seen) else {
                ok = false;
                continue;
            };
            let name_span = match &decl.kind {
                DeclKind::Function(n, ..) | DeclKind::AsyncFunction(n, ..) => n.span.clone(),
                _ => decl.span.clone(),
            };
            let Some(index) = def.methods.iter().position(|m| m.name == name) else {
                let names: Vec<String> = def
                    .methods
                    .iter()
                    .map(|m| format!("`{}`", m.name))
                    .collect();
                self.error(
                    Diagnostic::error(
                        "E0237",
                        format!("`{}` is not a method of `{}`", name, def.name),
                    )
                    .primary(name_span, "not in the trait")
                    .note(format!("its methods are {}", names.join(", "))),
                );
                ok = false;
                continue;
            };
            let Some(f) = self.declare_fn(decl, Some(&target_ty)) else {
                ok = false;
                continue;
            };
            let id = FnId(self.signatures.len() - 1);
            let wanted = &def.methods[index];
            let params: Vec<Type> = wanted.params.iter().map(|t| t.substitute(&this)).collect();
            let ret = wanted.ret.substitute(&this);
            let sig = &self.signatures[id.0];
            if sig.params != params
                || sig.ret != ret
                || sig.generics.len() != self.type_params.len()
            {
                let shown: Vec<String> = wanted.params.iter().map(|t| t.to_string()).collect();
                self.error(
                    Diagnostic::error(
                        "E0237",
                        format!(
                            "`{}` does not match its declaration in `{}`",
                            name, def.name
                        ),
                    )
                    .primary(name_span, "different parameters or return type")
                    .note(format!(
                        "expected `fn({}) -> {}`, with `Self` as `{}`",
                        shown.join(", "),
                        wanted.ret,
                        target_ty
                    )),
                );
                ok = false;
            }
            methods[index] = Some(id);
            declared.push(f);
        }
        let missing: Vec<String> = def
            .methods
            .iter()
            .zip(&methods)
            .filter(|(_, m)| m.is_none())
            .map(|(m, _)| format!("`{}`", m.name))
            .collect();
        if ok && !missing.is_empty() {
            self.error(
                Diagnostic::error(
                    "E0237",
                    format!(
                        "`impl {} for {}` is missing {}",
                        def.name,
                        target_ty,
                        missing.join(", ")
                    ),
                )
                .primary(target.span.clone(), "not every method is here")
                .help("add the missing methods, with the signatures the trait declares"),
            );
        }
        if ok && missing.is_empty() {
            self.types.impls.push(typed::ImplDef {
                trait_id,
                generics: self.bounds(),
                target: target_ty,
                methods: methods.into_iter().flatten().collect(),
            });
        }
        self.self_type = None;
        self.type_params = outer;
    }

    /// Whether a type implements a trait: a type parameter by its bounds,
    /// anything else by an impl, whose own bounds must hold too.
    fn implements(&self, ty: &Type, trait_id: usize) -> bool {
        if ty.is_unknown() || ty.has_error() {
            return true;
        }
        if let Type::Param(param) = ty {
            return self
                .type_params
                .get(param.id)
                .is_some_and(|(_, _, b)| b.traits.contains(&trait_id));
        }
        self.find_impl(trait_id, ty).is_some()
    }

    /// The impl of a trait for a type, and the impl's type arguments.
    fn find_impl(&self, trait_id: usize, ty: &Type) -> Option<(usize, Vec<Type>)> {
        self.types.impls.iter().enumerate().find_map(|(i, imp)| {
            if imp.trait_id != trait_id {
                return None;
            }
            let mut solved = vec![None; imp.generics.len()];
            if !imp.target.matches(ty, &mut solved) {
                return None;
            }
            let args: Vec<Type> = solved
                .into_iter()
                .map(|t| t.unwrap_or(Type::Error))
                .collect();
            let holds = imp
                .generics
                .iter()
                .zip(&args)
                .all(|(bounds, arg)| self.missing_bound(arg, bounds).is_none());
            holds.then_some((i, args))
        })
    }

    /// The first bound a type does not meet, if any, as it is written.
    fn missing_bound(&self, ty: &Type, bounds: &typed::Bounds) -> Option<String> {
        if bounds.copy && !self.is_copy(ty) {
            return Some("Copy".to_string());
        }
        if bounds.eq && !self.is_eq(ty) {
            return Some("PartialEq".to_string());
        }
        if bounds.clone && !self.is_clone(ty) {
            return Some("Clone".to_string());
        }
        bounds
            .traits
            .iter()
            .find(|&&t| !self.implements(ty, t))
            .map(|&t| self.types.traits[t].name.clone())
    }

    /// Whether the name is free; reports it if not.
    fn define_type_name(&mut self, name: &ast::Ident) -> bool {
        let builtin = ["Option", "Result", "String", "BStr"];
        let mut error =
            Diagnostic::error("E0202", format!("type `{}` is defined twice", name.kind))
                .primary(name.span.clone(), "defined again here");
        let path = self.qualify(&name.kind);
        if builtin.contains(&name.kind.as_str()) {
            error = error.note("it is a built-in type");
        } else if let Some(first) = self.type_spans.get(&path) {
            error = error.secondary(first.clone(), "first defined here");
        } else {
            self.type_spans.insert(path, name.span.clone());
            return true;
        }
        self.error(error);
        false
    }

    fn declare_fields(&mut self, id: usize, members: &[ast::StructMember]) {
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for member in members {
            if let Some(first) = seen.insert(&member.name.kind, member.name.span.clone()) {
                self.error(
                    Diagnostic::error(
                        "E0202",
                        format!("field `{}` is defined twice", member.name.kind),
                    )
                    .primary(member.name.span.clone(), "defined again here")
                    .secondary(first, "first defined here"),
                );
                continue;
            }
            let ty = self.resolve_type(&member.ty);
            self.types.structs[id].fields.push(typed::FieldDef {
                name: member.name.kind.clone(),
                ty,
            });
            self.defaults[id].push(member.init.clone());
            self.public_fields
                .entry(id)
                .or_default()
                .push(member.public);
        }
    }

    fn declare_variants(
        &mut self,
        id: usize,
        variants: &[(ast::Ident, Option<Vec<ast::TypeExpr>>)],
    ) {
        let mut seen: HashMap<&str, Span> = HashMap::new();
        for (name, fields) in variants {
            if let Some(first) = seen.insert(&name.kind, name.span.clone()) {
                self.error(
                    Diagnostic::error("E0202", format!("variant `{}` is defined twice", name.kind))
                        .primary(name.span.clone(), "defined again here")
                        .secondary(first, "first defined here"),
                );
                continue;
            }
            let fields = fields
                .iter()
                .flatten()
                .map(|t| self.resolve_type(t))
                .collect();
            self.types.enums[id].variants.push(typed::VariantDef {
                name: name.kind.clone(),
                fields,
            });
        }
    }

    fn derives(&mut self, names: &[ast::Ident]) -> typed::Derives {
        let mut derives = typed::Derives::default();
        for name in names {
            match name.kind.as_str() {
                "Copy" => derives.copy = true,
                "PartialEq" => derives.eq = true,
                "Clone" => derives.clone = true,
                // Every type can be printed already.
                "Debug" => {}
                other => self.error(
                    Diagnostic::error("E0225", format!("cannot derive `{}`", other))
                        .primary(name.span.clone(), "unknown")
                        .note("`Copy`, `PartialEq`, `Clone` and `Debug` can be derived"),
                ),
            }
        }
        derives
    }

    /// A type can only be `Copy` or `PartialEq` if all its fields are.
    fn check_derives(&mut self, ty: &Type, name: &ast::Ident) {
        let (derives, fields) = match ty {
            Type::Struct(named, _) => {
                let def = &self.types.structs[named.id];
                (
                    def.derives,
                    def.fields
                        .iter()
                        .map(|f| (f.name.clone(), f.ty.clone()))
                        .collect::<Vec<_>>(),
                )
            }
            Type::Enum(named, _) => {
                let def = &self.types.enums[named.id];
                let fields = def
                    .variants
                    .iter()
                    .flat_map(|v| v.fields.iter().map(|t| (v.name.clone(), t.clone())))
                    .collect();
                (def.derives, fields)
            }
            _ => return,
        };
        let checks = [
            (
                derives.copy,
                "Copy",
                typed::Types::is_copy_where as fn(&typed::Types, &Type, &[typed::Bounds]) -> bool,
            ),
            (derives.eq, "PartialEq", typed::Types::is_eq_where),
            (derives.clone, "Clone", typed::Types::is_clone_where),
        ];
        for (derived, trait_name, has) in checks {
            if !derived {
                continue;
            }
            // A generic type's derive holds when its type arguments meet it too,
            // so its parameters count as meeting it here.
            let all = typed::Bounds {
                copy: true,
                eq: true,
                clone: true,
                traits: Vec::new(),
            };
            let params = match ty {
                Type::Struct(_, args) | Type::Enum(_, args) => args.len(),
                _ => 0,
            };
            let assume = vec![all; params];
            if let Some((field, field_ty)) =
                fields.iter().find(|(_, t)| !has(&self.types, t, &assume))
            {
                self.error(
                    Diagnostic::error(
                        "E0225",
                        format!("`{}` cannot derive `{}`", name.kind, trait_name),
                    )
                    .primary(
                        name.span.clone(),
                        format!("`{}` holds a `{}`", field, field_ty),
                    )
                    .note(format!("every field must be `{}` too", trait_name)),
                );
            }
        }
    }

    /// A struct or enum that holds itself would have infinite size.
    fn check_not_recursive(&mut self, ty: &Type, name: &ast::Ident) {
        let mut stack: Vec<Type> = self.parts(ty);
        let mut seen: Vec<Type> = Vec::new();
        while let Some(part) = stack.pop() {
            if part == *ty {
                self.error(
                    Diagnostic::error("E0221", format!("`{}` contains itself", name.kind))
                        .primary(name.span.clone(), "would have infinite size")
                        .note("a type can only hold itself through a reference, which Cobblr does not have yet"),
                );
                return;
            }
            if !seen.contains(&part) {
                stack.extend(self.parts(&part));
                seen.push(part);
            }
        }
    }

    /// The types a value of this type holds directly.
    fn parts(&self, ty: &Type) -> Vec<Type> {
        match ty {
            Type::Tuple(_) | Type::Struct(..) => self.types.fields(ty),
            Type::Enum(named, args) => (0..self.types.enums[named.id].variants.len())
                .flat_map(|v| self.types.variant_fields(named, args, v))
                .collect(),
            _ => Vec::new(),
        }
    }

    /// A struct or enum with type arguments, which must be as many as it has
    /// parameters. `generic` is its recorded form, with parameters as arguments.
    fn instantiate_type(&mut self, generic: Type, args: Vec<Type>, name: &str, span: Span) -> Type {
        let params = match &generic {
            Type::Struct(_, params) | Type::Enum(_, params) => params.clone(),
            other => return other.clone(),
        };
        if args.len() != params.len() {
            let wanted = params
                .iter()
                .map(|p| p.to_string())
                .collect::<Vec<_>>()
                .join(", ");
            let error = match params.len() {
                0 => Diagnostic::error("E0203", format!("`{}` takes no type arguments", name))
                    .primary(span, "remove the `<...>`"),
                n => Diagnostic::error(
                    "E0203",
                    format!("`{}` takes {}", name, count(n, "type argument")),
                )
                .primary(span, format!("{} given", args.len()))
                .help(format!(
                    "write `{}<{}>`, with types for {}",
                    name, wanted, wanted
                )),
            };
            self.error(error);
            return Type::Error;
        }
        generic.substitute(&args)
    }

    fn param_type(&mut self, param: &ast::Param) -> Type {
        if param.mode != ParamMode::Value {
            let amp = if param.mode == ParamMode::MutRef {
                "&mut "
            } else {
                "&"
            };
            self.error(
                Diagnostic::error(
                    "E0204",
                    format!("`{}{}` is only for `self`", amp, param.name.kind),
                )
                .primary(param.name.span.clone(), "the reference goes in the type")
                .help(format!("write `{}: {}T`", param.name.kind, amp)),
            );
            return Type::Error;
        }
        match &param.ty {
            Some(ty) => self.resolve_type(ty),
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
        match &ty.kind {
            TypeKind::Error => Type::Error,
            TypeKind::Int32 => Type::Int32,
            TypeKind::Int64 => Type::Int64,
            TypeKind::Float32 => Type::Float32,
            TypeKind::Float64 => Type::Float64,
            TypeKind::Bool => Type::Bool,
            TypeKind::Tuple(items) if items.is_empty() => Type::Unit,
            TypeKind::Tuple(items) => {
                Type::Tuple(items.iter().map(|t| self.resolve_type(t)).collect())
            }
            TypeKind::Custom(name) if name == "Self" => match self.self_type.clone() {
                Some(ty) => ty,
                None => {
                    self.error(
                        Diagnostic::error("E0203", "`Self` is only meaningful in an `impl`")
                            .primary(ty.span.clone(), "not in an `impl`"),
                    );
                    Type::Error
                }
            },
            // A type parameter in scope hides a type of the same name.
            TypeKind::Custom(name) if self.type_params.iter().any(|(n, ..)| n == name) => {
                let (_, param, _) = self
                    .type_params
                    .iter()
                    .rev()
                    .find(|(n, ..)| n == name)
                    .expect("found above");
                param.clone()
            }
            TypeKind::Custom(name) if self.type_path(name).is_some() => {
                let path = self.type_path(name).expect("checked above");
                self.report_private(&path, &ty.span);
                let generic = self.type_names[&path].clone();
                self.instantiate_type(generic, Vec::new(), name, ty.span.clone())
            }
            TypeKind::Custom(name) if self.trait_named(name).is_some() => {
                self.error(
                    Diagnostic::error("E0203", format!("`{}` is a trait, not a type", name))
                        .primary(ty.span.clone(), "a trait")
                        .help(format!("use a type parameter: `fn f<T: {}>(x: T)`", name)),
                );
                Type::Error
            }
            TypeKind::Generic(name, args) if name.kind == "Option" || name.kind == "Result" => {
                let wanted = if name.kind == "Option" { 1 } else { 2 };
                let args: Vec<Type> = args.iter().map(|t| self.resolve_type(t)).collect();
                if args.len() != wanted {
                    self.error(
                        Diagnostic::error(
                            "E0203",
                            format!("`{}` takes {}", name.kind, count(wanted, "type argument")),
                        )
                        .primary(ty.span.clone(), format!("{} given", args.len()))
                        .help(if wanted == 1 {
                            "write `Option<int>`, for example"
                        } else {
                            "write `Result<int, bool>`, for example"
                        }),
                    );
                    return Type::Error;
                }
                let mut args = args.into_iter();
                let first = args.next().unwrap_or(Type::Error);
                match args.next() {
                    Some(second) => Type::result(first, second),
                    None => Type::option(first),
                }
            }
            TypeKind::Custom(name) if name == "Vec" => {
                self.error(
                    Diagnostic::error("E0203", "`Vec` needs a type argument")
                        .primary(ty.span.clone(), "missing `<...>`")
                        .help("write `Vec<int>`, for example"),
                );
                Type::Error
            }
            TypeKind::Custom(name) if name == "Option" || name == "Result" => {
                self.error(
                    Diagnostic::error("E0203", format!("`{}` needs type arguments", name))
                        .primary(ty.span.clone(), "missing `<...>`")
                        .help(if name == "Option" {
                            "write `Option<int>`, for example"
                        } else {
                            "write `Result<int, bool>`, for example"
                        }),
                );
                Type::Error
            }
            TypeKind::Custom(name) => {
                let mut error = Diagnostic::error("E0203", format!("unknown type `{}`", name))
                    .primary(ty.span.clone(), "not found");
                if name == "string" {
                    error = error.help("use `BStr` for borrowed text or `String` for owned text");
                }
                self.error(error);
                Type::Error
            }
            TypeKind::Char => Type::Char,
            TypeKind::String => Type::String,
            TypeKind::BStr => Type::BStr,
            TypeKind::Generic(name, args) if self.type_path(&name.kind).is_some() => {
                let path = self.type_path(&name.kind).expect("checked above");
                self.report_private(&path, &ty.span);
                let generic = self.type_names[&path].clone();
                let args: Vec<Type> = args.iter().map(|t| self.resolve_type(t)).collect();
                self.instantiate_type(generic, args, &name.kind, ty.span.clone())
            }
            TypeKind::Generic(name, args)
                if (name.kind == "Future" || name.kind == "JoinHandle") && args.len() == 1 =>
            {
                let inner = Box::new(self.resolve_type(&args[0]));
                if name.kind == "Future" {
                    Type::Future(inner)
                } else {
                    Type::Task(inner)
                }
            }
            TypeKind::Generic(name, args) if name.kind == "Vec" => {
                if args.len() != 1 {
                    self.error(
                        Diagnostic::error(
                            "E0203",
                            format!("`Vec` takes 1 type argument, but {} given", args.len()),
                        )
                        .primary(ty.span.clone(), "write `Vec<int>`, for example"),
                    );
                    return Type::Error;
                }
                let item = self.resolve_type(&args[0]);
                Type::Vec(Box::new(item))
            }
            TypeKind::Generic(name, _) => {
                let known = ["int", "i32", "i64", "f32", "f64", "bool", "char"]
                    .contains(&name.kind.as_str());
                let error = if known {
                    Diagnostic::error("E0203", format!("`{}` takes no type arguments", name.kind))
                        .primary(ty.span.clone(), "remove the `<...>`")
                } else {
                    Diagnostic::error("E0203", format!("unknown type `{}`", name.kind))
                        .primary(name.span.clone(), "not found")
                };
                self.error(error);
                Type::Error
            }
            TypeKind::Reference(inner) | TypeKind::MutableReference(inner) => {
                let mutable = matches!(ty.kind, TypeKind::MutableReference(_));
                if let TypeKind::Slice(item) = &inner.kind {
                    return Type::Slice(Box::new(self.resolve_type(item)), mutable);
                }
                let inner_ty = self.resolve_type(inner);
                Type::Ref(Box::new(inner_ty), mutable)
            }
            TypeKind::Slice(_) => {
                self.error(
                    Diagnostic::error("E0203", "a slice is always borrowed")
                        .primary(ty.span.clone(), "write `&[T]`"),
                );
                Type::Error
            }
            TypeKind::Function(params, ret) => {
                let params = params.iter().map(|t| self.resolve_type(t)).collect();
                let ret = ret.as_ref().map_or(Type::Unit, |t| self.resolve_type(t));
                Type::Fn(params, Box::new(ret))
            }
        }
    }
}

/// Check a global's value and work it out, the first time it is needed:
/// its type, or `Error` after an error.
fn check_global(env: &mut TcEnv, id: usize) -> Type {
    match env.global_decls[id].state.clone() {
        GlobalState::Done(ty) => return ty,
        GlobalState::Checking => {
            let name = env.global_decls[id].name.clone();
            env.error(
                Diagnostic::error("E0245", format!("the value of `{}` depends on itself", name.kind))
                    .primary(name.span, "defined here")
                    .note("a global's value is worked out while compiling, so it cannot go round in a circle"),
            );
            env.global_decls[id].state = GlobalState::Done(Type::Error);
            return Type::Error;
        }
        GlobalState::Unchecked => {}
    }
    env.global_decls[id].state = GlobalState::Checking;
    let ty_expr = env.global_decls[id].ty.clone();
    let value_expr = env.global_decls[id].value.clone();
    let name = env.global_decls[id].name.clone();

    // A global's value sees no variables, only other globals, from the
    // module it is declared in.
    let outer_module = std::mem::replace(&mut env.module, env.global_decls[id].module.clone());
    let scopes = std::mem::take(&mut env.scopes);
    env.push_scope();
    let errors = env.errors.len();
    let (value, ty) = match &ty_expr {
        Some(ty) => {
            let expected = env.resolve_type(ty);
            (check_expr(env, &value_expr, &expected), expected)
        }
        None => {
            let value = infer_expr(env, &value_expr);
            let ty = value.ty.clone();
            (value, ty)
        }
    };
    env.scopes = scopes;
    env.module = outer_module;

    let mut ty = ty;
    if env.errors.len() == errors {
        if !no_stored_refs(env, &ty, value.span.clone(), "a global") {
            ty = Type::Error;
        } else if let Some(folded) = fold_const(env, &value) {
            env.globals[id] = Some(typed::Global {
                name: name.kind.clone(),
                ty: ty.clone(),
                value: folded,
            });
        }
    }
    // A global that already failed should not report errors again where
    // it is used.
    if env.globals[id].is_none() {
        ty = Type::Error;
    }
    if let GlobalState::Done(found) = &env.global_decls[id].state {
        // It used itself, which was reported.
        ty = found.clone();
    }
    env.global_decls[id].state = GlobalState::Done(ty.clone());
    ty
}

/// Work out a global's value while compiling: literals, other globals,
/// arithmetic, comparisons, conversions, and tuples, structs and variants
/// of those. `None` after reporting what is not constant, or overflows.
fn fold_const(env: &mut TcEnv, e: &typed::Expr) -> Option<typed::Expr> {
    use typed::ExprKind as K;
    let with = |kind: K| {
        Some(typed::Expr {
            kind,
            ty: e.ty.clone(),
            span: e.span.clone(),
        })
    };
    match &e.kind {
        K::Int(_) | K::Float(_) | K::Bool(_) | K::Str(_) | K::Unit => Some(e.clone()),
        // Already reported.
        K::Error => None,
        K::Global(id) => {
            let value = env.globals[*id].as_ref()?.value.clone();
            Some(typed::Expr {
                span: e.span.clone(),
                ..value
            })
        }
        K::Tuple(items) | K::Struct(items) | K::Variant(_, items) => {
            let folded: Option<Vec<typed::Expr>> =
                items.iter().map(|i| fold_const(env, i)).collect();
            let folded = folded?;
            match &e.kind {
                K::Tuple(_) => with(K::Tuple(folded)),
                K::Struct(_) => with(K::Struct(folded)),
                K::Variant(v, _) => with(K::Variant(*v, folded)),
                _ => unreachable!(),
            }
        }
        K::Neg(inner) => match fold_const(env, inner)?.kind {
            K::Int(n) => fit_int(env, e, n.checked_neg()),
            K::Float(f) => with(K::Float(round_float(&e.ty, -f))),
            _ => not_constant(env, e),
        },
        K::Not(inner) => match fold_const(env, inner)?.kind {
            K::Bool(b) => with(K::Bool(!b)),
            K::Int(n) => with(K::Int(!n)),
            _ => not_constant(env, e),
        },
        K::And(l, r) | K::Or(l, r) => {
            let (K::Bool(a), K::Bool(b)) = (fold_const(env, l)?.kind, fold_const(env, r)?.kind)
            else {
                return not_constant(env, e);
            };
            with(K::Bool(if matches!(e.kind, K::And(..)) {
                a && b
            } else {
                a || b
            }))
        }
        K::Binary(op, l, r) => {
            let (a, b) = (fold_const(env, l)?.kind, fold_const(env, r)?.kind);
            match (a, b) {
                (K::Int(a), K::Int(b)) => fold_int_op(env, e, *op, a, b),
                (K::Float(a), K::Float(b)) => {
                    let value = match op {
                        BinaryOp::Add => a + b,
                        BinaryOp::Sub => a - b,
                        BinaryOp::Mul => a * b,
                        BinaryOp::Div => a / b,
                        BinaryOp::Mod => a % b,
                        _ => return not_constant(env, e),
                    };
                    with(K::Float(round_float(&e.ty, value)))
                }
                _ => not_constant(env, e),
            }
        }
        K::Compare(op, l, r) => {
            let (a, b) = (fold_const(env, l)?.kind, fold_const(env, r)?.kind);
            let order = match (&a, &b) {
                (K::Int(a), K::Int(b)) => a.partial_cmp(b),
                (K::Float(a), K::Float(b)) => a.partial_cmp(b),
                (K::Bool(a), K::Bool(b)) => a.partial_cmp(b),
                (K::Str(a), K::Str(b)) => a.as_bytes().partial_cmp(b.as_bytes()),
                _ => return not_constant(env, e),
            };
            // NaN compares unequal to everything, itself included.
            let result = match (op, order) {
                (CompareOp::NotEqual, None) => true,
                (_, None) => false,
                (CompareOp::Equal, Some(o)) => o.is_eq(),
                (CompareOp::NotEqual, Some(o)) => o.is_ne(),
                (CompareOp::Less, Some(o)) => o.is_lt(),
                (CompareOp::LessEq, Some(o)) => o.is_le(),
                (CompareOp::Greater, Some(o)) => o.is_gt(),
                (CompareOp::GreaterEq, Some(o)) => o.is_ge(),
            };
            with(K::Bool(result))
        }
        // As `as` does when the program runs.
        K::Cast(inner) => {
            let value = fold_const(env, inner)?;
            let kind = match (value.kind, &e.ty) {
                (K::Int(n), Type::Int32) => K::Int(i64::from(n as i32)),
                (K::Int(n), Type::Int64) => K::Int(n),
                (K::Int(n), ty) => K::Float(round_float(ty, n as f64)),
                (K::Float(f), Type::Int32) => K::Int(i64::from(f as i32)),
                (K::Float(f), Type::Int64) => K::Int(f as i64),
                (K::Float(f), ty) => K::Float(round_float(ty, f)),
                _ => return not_constant(env, e),
            };
            with(kind)
        }
        _ => not_constant(env, e),
    }
}

/// An `f32` holds its value rounded to `f32`.
fn round_float(ty: &Type, value: f64) -> f64 {
    if *ty == Type::Float32 {
        f64::from(value as f32)
    } else {
        value
    }
}

/// The result of integer arithmetic in a global, if it fits its type.
fn fit_int(env: &mut TcEnv, e: &typed::Expr, value: Option<i64>) -> Option<typed::Expr> {
    let fits = match (value, &e.ty) {
        (Some(n), Type::Int32) => i32::try_from(n).is_ok(),
        (Some(_), _) => true,
        (None, _) => false,
    };
    if !fits {
        env.error(
            Diagnostic::error("E0243", "integer overflow in a global's value")
                .primary(e.span.clone(), format!("does not fit in `{}`", e.ty)),
        );
        return None;
    }
    Some(typed::Expr {
        kind: typed::ExprKind::Int(value.unwrap_or(0)),
        ty: e.ty.clone(),
        span: e.span.clone(),
    })
}

fn fold_int_op(
    env: &mut TcEnv,
    e: &typed::Expr,
    op: BinaryOp,
    a: i64,
    b: i64,
) -> Option<typed::Expr> {
    let bits = if e.ty == Type::Int32 { 32 } else { 64 };
    let problem = match op {
        BinaryOp::Div | BinaryOp::Mod if b == 0 => Some("division by zero"),
        BinaryOp::Shl | BinaryOp::Shr if !(0..bits).contains(&b) => {
            Some("shift amount out of range")
        }
        _ => None,
    };
    if let Some(problem) = problem {
        env.error(
            Diagnostic::error("E0243", format!("{} in a global's value", problem))
                .primary(e.span.clone(), "the program would panic here"),
        );
        return None;
    }
    let value = match op {
        BinaryOp::Add => a.checked_add(b),
        BinaryOp::Sub => a.checked_sub(b),
        BinaryOp::Mul => a.checked_mul(b),
        BinaryOp::Div => a.checked_div(b),
        BinaryOp::Mod => a.checked_rem(b),
        BinaryOp::BitAnd => Some(a & b),
        BinaryOp::BitOr => Some(a | b),
        BinaryOp::BitXor => Some(a ^ b),
        // Within the type's own width, as when the program runs.
        BinaryOp::Shl if bits == 32 => Some(i64::from((a as i32).wrapping_shl(b as u32))),
        BinaryOp::Shl => Some(a.wrapping_shl(b as u32)),
        BinaryOp::Shr => Some(a >> b),
    };
    fit_int(env, e, value)
}

fn not_constant(env: &mut TcEnv, e: &typed::Expr) -> Option<typed::Expr> {
    env.error(
        Diagnostic::error("E0242", "a global's value must be a constant")
            .primary(e.span.clone(), "not worked out while compiling")
            .note("a global can be made of literals, other globals, arithmetic, and tuples, structs and enums of those")
            .help("compute it in a function instead, and pass it where it is needed"),
    );
    None
}

fn check_main(env: &mut TcEnv) -> Option<FnId> {
    let Some(&main) = env.functions.get("main") else {
        // It may be there, but with its name or more left out.
        if !env.syntax_errors.is_empty() {
            return None;
        }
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
    let gives = match &sig.ret {
        Type::Future(inner) if sig.is_async => (**inner).clone(),
        ret => ret.clone(),
    };
    if gives.is_value() {
        env.error(
            Diagnostic::error("E0208", "`main` cannot return a value")
                .primary(sig.ret_span.unwrap_or_default(), "remove this"),
        );
    }
    Some(main)
}

fn check_fn(env: &mut TcEnv, decl: &FnDecl) -> typed::Function {
    env.module = decl.module.clone();
    env.next_local = 0;
    env.names.clear();
    env.self_type = decl.self_type.clone();
    env.type_params = decl.type_params.clone();
    // An `async fn`'s body gives the `T` of its `Future<T>`, and may await.
    env.ret = Some(match (&decl.sig.ret, decl.is_async) {
        (Type::Future(inner), true) => (**inner).clone(),
        (ret, _) => ret.clone(),
    });
    env.in_async = decl.is_async;
    env.ret_span = decl.sig.ret_span.clone();
    env.push_scope();

    let mut seen: HashMap<&str, Span> = HashMap::new();
    let mut params = Vec::new();
    for (param, ty) in decl.params.iter().zip(&decl.sig.params) {
        let name = &param.name;
        // An empty name is one that a syntax error left out.
        let again = if name.kind.is_empty() {
            None
        } else {
            seen.insert(&name.kind, name.span.clone())
        };
        if let Some(first) = again {
            env.error(
                Diagnostic::error("E0202", format!("`{}` is defined twice", name.kind))
                    .primary(name.span.clone(), "used again here")
                    .secondary(first, "first used here"),
            );
        }
        let id = env.push_name(&name.kind, ty.clone(), false, name.span.clone());
        params.push((id, ty.clone()));
    }

    let body = match decl.curried {
        _ if decl.external => typed::Block {
            stmts: Vec::new(),
            value: None,
            ty: Type::Unit,
        },
        // The closure taking the second group, which owns the first.
        Some(second) => {
            let closure = check_closure(
                env,
                second,
                decl.body,
                true,
                Some(&decl.sig.ret),
                decl.body.span.clone(),
            );
            typed::Block {
                stmts: Vec::new(),
                ty: closure.ty.clone(),
                value: Some(closure),
            }
        }
        None => check_body(env, decl),
    };
    env.drop_scope();
    let self_by_ref = matches!(decl.sig.receiver, Some(ParamMode::Ref | ParamMode::MutRef));
    // A future keeps everything its `async fn` was given, `self` or not.
    let ret_borrows = if decl.is_async {
        (0..decl.sig.params.len())
            .filter(|&i| env.types.may_borrow(&decl.sig.params[i], true))
            .collect()
    } else {
        env.types
            .returned_borrows(&decl.sig.params, &decl.sig.ret, self_by_ref)
    };
    env.in_async = false;
    typed::Function {
        name: decl.sig.full_name.clone(),
        external: decl.external,
        is_async: decl.is_async,
        ret_borrows,
        params,
        ret: decl.sig.ret.clone(),
        names: std::mem::take(&mut env.names),
        bounds: decl.sig.bounds.clone(),
        body,
    }
}

fn check_body(env: &mut TcEnv, decl: &FnDecl) -> typed::Block {
    let ret = &env.ret.clone().unwrap_or(Type::Unit);
    let body = check_block(env, decl.body, Some(ret));
    // A syntax error may have left out the value, or a `return`.
    let incomplete = env.at_syntax_error(&decl.body.span);
    if body.value.is_none() && body.ty == Type::Unit && ret.is_value() && !incomplete {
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
fn check_block(env: &mut TcEnv, block: &ast::Block, expected: Option<&Type>) -> typed::Block {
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
        Some(value) => value.ty.clone(),
        None => Type::Unit,
    };
    typed::Block { stmts, value, ty }
}

fn check_branch(env: &mut TcEnv, block: &ast::Block, expected: &Type) -> typed::Block {
    let checked = check_block(env, block, Some(expected));
    if checked.value.is_none() && checked.ty == Type::Unit && expected.is_value() {
        env.error(
            mismatch(expected, &Type::Unit, block.span.clone())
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
            let e = check_if(env, s, Some(&Type::Unit), span);
            let diverges = e.ty == Type::Never;
            (Some(typed::Stmt::Expr(e)), diverges)
        }
        StmtKind::Assign { target, op, value } => {
            (check_assign(env, target, *op, value, span), false)
        }
        StmtKind::Return(value) if env.ret.is_none() && env.closure_returns.is_some() => {
            let value = value.as_ref().map(|e| infer_expr(env, e));
            let ty = value.as_ref().map_or(Type::Unit, |v| v.ty.clone());
            if let Some(returns) = &mut env.closure_returns {
                returns.push((ty, span));
            }
            (Some(typed::Stmt::Return(value)), true)
        }
        StmtKind::Return(value) => {
            let ret = env.ret.clone().unwrap_or(Type::Error);
            let value = value.as_ref().map(|e| check_expr(env, e, &ret));
            if value.is_none() && ret.is_value() {
                env.error(mismatch(&ret, &Type::Unit, span));
            }
            (Some(typed::Stmt::Return(value)), true)
        }
        StmtKind::Block(block) => {
            let block = check_block(env, block, None);
            let diverges = block.ty == Type::Never;
            let e = typed::Expr {
                ty: block.ty.clone(),
                kind: typed::ExprKind::Block(Box::new(block)),
                span,
            };
            (Some(typed::Stmt::Expr(e)), diverges)
        }
        StmtKind::While(cond, body) => {
            let cond = check_expr(env, cond, &Type::Bool);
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
        // A `match` used as a statement, so its arms have no value.
        StmtKind::Match(e) => {
            let e = match &e.kind {
                ExprKind::Match { value, arms } => {
                    check_match(env, value, arms, Some(&Type::Unit), span)
                }
                _ => infer_expr(env, e),
            };
            let diverges = e.ty == Type::Never;
            (Some(typed::Stmt::Expr(e)), diverges)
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
    let body = check_block(env, body, Some(&Type::Unit));
    let has_break = env.loops.pop().unwrap_or(false);
    (body, has_break)
}

fn check_for(
    env: &mut TcEnv,
    binding: &ast::Binding,
    iter: &ast::Expr,
    body: &ast::Block,
) -> Option<typed::Stmt> {
    let Some((source, ty)) = for_source(env, iter) else {
        env.push_scope();
        push_unknown(env, binding);
        check_loop(env, body);
        env.drop_scope();
        return None;
    };

    env.push_scope();
    let name = match &binding.kind {
        BindingKind::Name(name) | BindingKind::MutName(name) => name.as_str(),
        BindingKind::Wildcard => "_",
        BindingKind::Tuple(_) => {
            env.unsupported("tuples", binding.span.clone());
            push_unknown(env, binding);
            "_"
        }
    };
    let local = env.push_name(name, ty.clone(), false, binding.span.clone());
    let (body, _) = check_loop(env, body);
    env.drop_scope();

    Some(typed::Stmt::For(Box::new(typed::For {
        local,
        local_span: binding.span.clone(),
        ty,
        source,
        body,
    })))
}

/// What a `for` loop goes through, and the type of its variable. `None`
/// after an error, which has been reported.
fn for_source(env: &mut TcEnv, iter: &ast::Expr) -> Option<(typed::ForSource, Type)> {
    use typed::ForSource;
    if let ExprKind::Range(start, end) | ExprKind::RangeInclusive(start, end) = &iter.kind {
        let inclusive = matches!(iter.kind, ExprKind::RangeInclusive(..));
        let symbol = if inclusive { "..=" } else { ".." };
        // A range counts, so it needs integers.
        let (start, end) = infer_operands(env, start, end, |env, e| {
            let found = infer_operand(env, e, symbol);
            if found.ty.is_float() {
                return reject_operand(env, found, symbol);
            }
            found
        });
        let ty = join(&start.ty, &end.ty);
        return Some((
            ForSource::Range {
                start,
                end,
                inclusive,
            },
            ty,
        ));
    }
    // `s.chars()` and `s.bytes()` only look at the text.
    if let ExprKind::Call(callee, args) = &iter.kind {
        if let ExprKind::DotAccess(text, method) = &callee.kind {
            if args.is_empty() && (method.kind == "chars" || method.kind == "bytes") {
                let value = if is_place(text) {
                    check_place(env, text)?.expr
                } else {
                    infer_expr(env, text)
                };
                let value = deref_all(value);
                if value.ty.is_unknown() {
                    return None;
                }
                if !value.ty.is_text() {
                    env.error(
                        Diagnostic::error(
                            "E0222",
                            format!("`{}` has no method `{}`", value.ty, method.kind),
                        )
                        .primary(method.span.clone(), "only text has it"),
                    );
                    return None;
                }
                return Some(if method.kind == "chars" {
                    (ForSource::Chars(value), Type::Char)
                } else {
                    (ForSource::Bytes(value), Type::Int64)
                });
            }
        }
    }
    let value = infer_expr(env, iter);
    match value.ty.clone() {
        Type::Vec(item) => Some((ForSource::Items(value), *item)),
        // A `&mut` slice is lent to the loop, which may change its items.
        Type::Slice(item, mutable) => {
            let value = if mutable { reslice(value, true) } else { value };
            Some((ForSource::SliceItems(value), Type::Ref(item, mutable)))
        }
        Type::Ref(inner, mutable) => match *inner {
            Type::Vec(item) => Some((
                ForSource::ItemRefs(value, mutable),
                Type::Ref(item, mutable),
            )),
            ty => {
                cannot_loop(env, &ty, iter.span.clone());
                None
            }
        },
        ty if ty.is_unknown() => None,
        ty => {
            cannot_loop(env, &ty, iter.span.clone());
            None
        }
    }
}

fn cannot_loop(env: &mut TcEnv, ty: &Type, span: Span) {
    let mut error = Diagnostic::error("E0212", format!("cannot loop over `{}`", ty))
        .primary(span, format!("this is `{}`", ty))
        .note(
            "a `for` loop goes through a range, a `Vec`, a slice, or text's `chars()` or `bytes()`",
        );
    if ty.is_text() {
        error = error.help("write `for c in s.chars()`");
    }
    env.error(error);
}

fn check_assign(
    env: &mut TcEnv,
    target: &ast::Expr,
    op: AssignOp,
    value: &ast::Expr,
    span: Span,
) -> Option<typed::Stmt> {
    let Some(place) = check_place(env, target) else {
        infer_expr(env, value);
        return None;
    };
    if !place.ty.is_unknown() {
        require_writable(env, &place, target, "assign to");
    }
    let target_expr = place.expr;

    let op = match op {
        AssignOp::Assign => {
            let value = check_expr(env, value, &target_expr.ty);
            return Some(typed::Stmt::Assign(target_expr, value));
        }
        AssignOp::Add => BinaryOp::Add,
        AssignOp::Sub => BinaryOp::Sub,
        AssignOp::Mul => BinaryOp::Mul,
        AssignOp::Div => BinaryOp::Div,
        AssignOp::Mod => BinaryOp::Mod,
    };
    // `x += e` is `x = x + e`.
    let current = infer_operand(env, target, &format!("{}=", op));
    let value = check_operand(env, value, &current.ty, &format!("{}=", op));
    let ty = join(&current.ty, &value.ty);
    Some(typed::Stmt::Assign(
        target_expr,
        binary(op, current, value, ty, span),
    ))
}

/// A place that can be assigned to or borrowed: a variable, a field of one
/// however deep, or what a reference points to.
struct Place {
    expr: typed::Expr,
    ty: Type,
    /// The variable it starts at.
    root: Option<(String, Local)>,
    /// What decides whether it can be changed: the variable's `mut`, or the
    /// last reference on the way to it.
    through: Option<(bool, Span)>,
    /// The global variable it is, or is part of, which cannot change.
    global: Option<String>,
}

/// Whether an expression has the form of a place.
fn is_place(expr: &ast::Expr) -> bool {
    match &expr.kind {
        ExprKind::Identifier(_) | ExprKind::Deref(_) => true,
        ExprKind::DotAccess(base, _) | ExprKind::TupleIndex(base, _) => is_place(base),
        // A slice, `s[a..b]`, is a new `BStr` rather than a place.
        ExprKind::Index(base, index) => range_parts(index).is_none() && is_place(base),
        _ => false,
    }
}

/// Check a place. Fields follow references to what they point to, as
/// expressions do. `None` if it has an error, which has been reported.
fn check_place(env: &mut TcEnv, target: &ast::Expr) -> Option<Place> {
    let span = target.span.clone();
    match &target.kind {
        ExprKind::Identifier(name) => {
            let Some(local) = env.lookup(name) else {
                // A global, or a function, can be read and borrowed, but not
                // changed.
                let function = matches!(env.function_named(name), Some(Some(_)));
                if env.global_named(name).is_some() || function {
                    let expr = infer_name(env, name, span);
                    if expr.ty.is_unknown() {
                        return None;
                    }
                    return Some(Place {
                        ty: expr.ty.clone(),
                        expr,
                        root: None,
                        through: None,
                        global: Some(name.clone()),
                    });
                }
                // Reports the name as undefined, or as a function.
                infer_name(env, name, span);
                return None;
            };
            let expr = typed::Expr {
                kind: typed::ExprKind::Local(local.id),
                ty: local.ty.clone(),
                span,
            };
            Some(Place {
                ty: local.ty.clone(),
                expr,
                root: Some((name.clone(), local)),
                through: None,
                global: None,
            })
        }
        ExprKind::Deref(inner) => {
            let place = check_place(env, inner)?;
            match place.ty.clone() {
                Type::Ref(pointee, mutable) => Some(Place {
                    expr: deref(place.expr, (*pointee).clone()),
                    ty: *pointee,
                    root: place.root,
                    through: Some((mutable, inner.span.clone())),
                    global: place.global,
                }),
                ty if ty.is_unknown() => None,
                ty => {
                    env.error(
                        Diagnostic::error("E0212", format!("cannot dereference `{}`", ty))
                            .primary(inner.span.clone(), "not a reference"),
                    );
                    None
                }
            }
        }
        ExprKind::DotAccess(base, _) | ExprKind::TupleIndex(base, _) => {
            let mut place = check_place(env, base)?;
            // Follow references to the tuple or struct.
            while let Type::Ref(pointee, mutable) = place.ty.clone() {
                place.expr = deref(place.expr, (*pointee).clone());
                place.ty = *pointee;
                place.through = Some((mutable, base.span.clone()));
            }
            let field = match &target.kind {
                ExprKind::DotAccess(_, field) => field_of(env, place.expr, field, span),
                ExprKind::TupleIndex(_, index) => tuple_index_of(env, place.expr, *index, span),
                _ => unreachable!(),
            };
            if matches!(field.kind, typed::ExprKind::Error) {
                return None;
            }
            Some(Place {
                ty: field.ty.clone(),
                expr: field,
                root: place.root,
                through: place.through,
                global: place.global,
            })
        }
        ExprKind::Index(base, index) => check_index_place(env, base, index, span),
        _ => {
            env.unsupported(
                "assignments to anything but a variable, field, item or `*reference`",
                span,
            );
            None
        }
    }
}

/// `v[i]` where `v` is a place, following references to the `Vec`.
fn check_index_place(
    env: &mut TcEnv,
    base: &ast::Expr,
    index: &ast::Expr,
    span: Span,
) -> Option<Place> {
    let mut place = check_place(env, base)?;
    while let Type::Ref(pointee, mutable) = place.ty.clone() {
        place.expr = deref(place.expr, (*pointee).clone());
        place.ty = *pointee;
        place.through = Some((mutable, base.span.clone()));
    }
    let index = check_expr(env, index, &Type::Int64);
    let item = match place.ty.clone() {
        Type::Vec(item) => *item,
        // A slice lends its items: to change only if it is `&mut`.
        Type::Slice(item, mutable) => {
            place.through = Some((mutable, base.span.clone()));
            *item
        }
        ty if ty.is_unknown() => return None,
        ty => {
            index_error(env, &ty, base.span.clone());
            return None;
        }
    };
    let expr = typed::Expr {
        kind: typed::ExprKind::Index(Box::new(place.expr), Box::new(index)),
        ty: item.clone(),
        span,
    };
    Some(Place {
        expr,
        ty: item,
        root: place.root,
        through: place.through,
        global: place.global,
    })
}

/// Report a place that cannot be changed: a variable without `mut`, or one
/// reached through a `&` reference. `action` is "assign to" or "borrow".
fn require_writable(env: &mut TcEnv, place: &Place, target: &ast::Expr, action: &str) {
    if let Some(name) = place
        .global
        .as_ref()
        .filter(|n| env.global_named(n).is_none())
    {
        let what = if action == "borrow" {
            "borrow the function `{}` as mutable"
        } else {
            "assign to the function `{}`"
        };
        env.error(
            Diagnostic::error("E0216", format!("cannot {}", what.replace("{}", name)))
                .primary(target.span.clone(), "functions cannot change")
                .help(format!(
                    "store it in a variable that can, as in `let mut f = {};`",
                    name
                )),
        );
        return;
    }
    if let Some(name) = &place.global {
        let what = if action == "borrow" {
            "borrow the global `{}` as mutable"
        } else {
            "assign to the global `{}`"
        };
        env.error(
            Diagnostic::error("E0216", format!("cannot {}", what.replace("{}", name)))
                .primary(target.span.clone(), "globals cannot change")
                .help(format!(
                    "make a local copy with `let mut {} = {};`",
                    name.to_lowercase(),
                    name
                )),
        );
        return;
    }
    match (&place.through, &place.root) {
        (Some((true, _)), _) => {}
        (Some((false, reference)), _) => env.error(
            Diagnostic::error(
                "E0216",
                format!("cannot {} what a `&` reference points to", action),
            )
            .primary(target.span.clone(), "only readable")
            .secondary(reference.clone(), "this is a `&` reference")
            .help("make it a `&mut` reference"),
        ),
        (None, Some((name, local))) if !local.mutable && local.ty != Type::Error => {
            let what = if action == "borrow" {
                "borrow `{}` as mutable"
            } else {
                "assign to `{}`"
            };
            env.error(
                Diagnostic::error("E0216", format!("cannot {}", what.replace("{}", name)))
                    .primary(target.span.clone(), "is not mutable")
                    .secondary(local.span.clone(), "defined here")
                    .help(if local.is_let {
                        format!("declare it with `let mut {}`", name)
                    } else {
                        format!("make a mutable copy with `let mut {0} = {0};`", name)
                    }),
            );
        }
        _ => {}
    }
}

fn deref(reference: typed::Expr, ty: Type) -> typed::Expr {
    let span = reference.span.clone();
    typed::Expr {
        kind: typed::ExprKind::Deref(Box::new(reference)),
        ty,
        span,
    }
}

/// Follow references to what they point to, as `.` and `==` do.
fn deref_all(mut expr: typed::Expr) -> typed::Expr {
    while let Type::Ref(pointee, _) = expr.ty.clone() {
        expr = deref(expr, *pointee);
    }
    expr
}

/// `&e` or `&mut e`. A place is borrowed where it is; anything else is put
/// in a temporary first.
fn check_borrow(
    env: &mut TcEnv,
    inner: &ast::Expr,
    mutable: bool,
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    // `&v[a..b]` is the slice itself, as `v[a..b]` is; `&mut v[a..b]` lets
    // its items change.
    if let ExprKind::Index(base, index) = &inner.kind {
        if let Some((start, end, inclusive)) = range_parts(index) {
            return infer_slice(env, base, start, end, inclusive, mutable, span);
        }
    }
    let value = if is_place(inner) {
        let Some(place) = check_place(env, inner) else {
            return error_expr(span);
        };
        if mutable && !place.ty.is_unknown() {
            require_writable(env, &place, inner, "borrow");
        }
        place.expr
    } else {
        match expected {
            Some(ty) => check_expr(env, inner, ty),
            None => infer_expr(env, inner),
        }
    };
    if value.ty.is_unknown() {
        return base_or_error(value, span);
    }
    let ty = Type::Ref(Box::new(value.ty.clone()), mutable);
    typed::Expr {
        kind: typed::ExprKind::AddressOf(Box::new(value), mutable),
        ty,
        span,
    }
}

/// `*r`
fn infer_deref(env: &mut TcEnv, inner: &ast::Expr, span: Span) -> typed::Expr {
    let reference = infer_expr(env, inner);
    match reference.ty.clone() {
        Type::Ref(pointee, _) => typed::Expr {
            kind: typed::ExprKind::Deref(Box::new(reference)),
            ty: *pointee,
            span,
        },
        ty if ty.is_unknown() => base_or_error(reference, span),
        ty => {
            env.error(
                Diagnostic::error("E0212", format!("cannot dereference `{}`", ty))
                    .primary(inner.span.clone(), "not a reference"),
            );
            error_expr(span)
        }
    }
}

/// `&s` where a `BStr` is wanted: a view of a `String`, which borrows it, or
/// a `BStr` as it is. References are looked through.
fn check_view(env: &mut TcEnv, inner: &ast::Expr, span: Span) -> typed::Expr {
    let value = if is_place(inner) {
        let Some(place) = check_place(env, inner) else {
            return error_expr(span);
        };
        deref_all(place.expr)
    } else {
        deref_all(infer_expr(env, inner))
    };
    match value.ty {
        Type::String => typed::Expr {
            span,
            ..view(value)
        },
        Type::BStr => value,
        ref ty if ty.is_unknown() => base_or_error(value, span),
        ref ty => {
            env.error(
                Diagnostic::error("E0214", format!("expected `BStr`, found `&{}`", ty))
                    .primary(span, "only text can be viewed as a `BStr`"),
            );
            error_expr(value.span)
        }
    }
}

/// `&v` or `&mut v` (as `borrowed_mut` says) where a `&[item]` or, when
/// `wanted_mut`, a `&mut [item]` is wanted: a slice of all of a `Vec`, or a
/// slice as it is. References are looked through. A `&mut` slice may be
/// used where a `&` one is wanted, but not the other way round.
fn check_slice_view(
    env: &mut TcEnv,
    inner: &ast::Expr,
    item: &Type,
    borrowed_mut: bool,
    wanted_mut: bool,
    span: Span,
) -> typed::Expr {
    let wanted = Type::Slice(Box::new(item.clone()), wanted_mut);
    // `&v[a..b]` and `&mut v[a..b]` are slices already.
    if let ExprKind::Index(_, index) = &inner.kind {
        if range_parts(index).is_some() {
            let value = check_borrow(env, inner, borrowed_mut, None, span.clone());
            return match &value.ty {
                Type::Slice(found, mutable)
                    if compatible(found, item) && (*mutable || !wanted_mut) =>
                {
                    if *mutable == wanted_mut {
                        value
                    } else {
                        reslice(value, false)
                    }
                }
                ty if ty.is_unknown() => value,
                ty => {
                    env.error(mismatch(&wanted, ty, span.clone()));
                    error_expr(span)
                }
            };
        }
    }
    let value = if is_place(inner) {
        let Some(mut place) = check_place(env, inner) else {
            return error_expr(span);
        };
        while let Type::Ref(pointee, through) = place.ty.clone() {
            place.expr = deref(place.expr, (*pointee).clone());
            place.ty = *pointee;
            place.through = Some((through, inner.span.clone()));
        }
        if borrowed_mut && matches!(place.ty, Type::Vec(_)) {
            require_writable(env, &place, inner, "borrow");
        }
        place.expr
    } else {
        deref_all(infer_expr(env, inner))
    };
    let shown = |ty: &Type| Type::Ref(Box::new(ty.clone()), borrowed_mut);
    match &value.ty {
        _ if wanted_mut && !borrowed_mut => {
            env.error(mismatch(&wanted, &shown(&value.ty), span.clone()));
            error_expr(span)
        }
        Type::Vec(found) if compatible(found, item) => typed::Expr {
            span,
            ..slice_of(value, wanted_mut)
        },
        Type::Slice(found, mutable) if compatible(found, item) => {
            if wanted_mut && !mutable {
                env.error(mismatch(&wanted, &value.ty, span.clone()));
                return error_expr(span);
            }
            reslice(value, wanted_mut)
        }
        ty if ty.is_unknown() => base_or_error(value, span),
        ty => {
            env.error(mismatch(&wanted, &shown(ty), span.clone()));
            error_expr(span)
        }
    }
}

/// A slice of all of a `Vec`, which borrows it, `&mut` if `mutable`.
fn slice_of(vec: typed::Expr, mutable: bool) -> typed::Expr {
    let span = vec.span.clone();
    let ty = Type::Slice(Box::new(vec_item(&vec.ty)), mutable);
    typed::Expr {
        kind: typed::ExprKind::View(Box::new(vec)),
        ty,
        span,
    }
}

/// A slice lent on, as a `&mut` is: `&*s`, or `&mut *s` if `mutable`. A
/// `&` slice is copied, so it needs nothing.
fn reslice(slice: typed::Expr, mutable: bool) -> typed::Expr {
    if !matches!(slice.ty, Type::Slice(_, true)) {
        return slice;
    }
    let span = slice.span.clone();
    let ty = Type::Slice(Box::new(vec_item(&slice.ty)), mutable);
    typed::Expr {
        kind: typed::ExprKind::View(Box::new(slice)),
        ty,
        span,
    }
}

fn vec_item(ty: &Type) -> Type {
    match ty {
        Type::Vec(item) | Type::Slice(item, _) => (**item).clone(),
        _ => Type::Error,
    }
}

fn view(string: typed::Expr) -> typed::Expr {
    let span = string.span.clone();
    typed::Expr {
        kind: typed::ExprKind::View(Box::new(string)),
        ty: Type::BStr,
        span,
    }
}

/// `a ++ b ++ c`: one new `String` of all the parts, written as `print`
/// writes them. Each `++` needs text on at least one side; the other may be
/// any value that can be printed. The parts are only looked at, not moved.
fn infer_concat(env: &mut TcEnv, expr: &ast::Expr) -> typed::Expr {
    let mut parts = Vec::new();
    if concat_parts(env, expr, &mut parts).is_none() {
        return error_expr(expr.span.clone());
    }
    typed::Expr {
        kind: typed::ExprKind::Concat(parts),
        ty: Type::String,
        span: expr.span.clone(),
    }
}

/// `[a, b, c]`: a new `Vec`. Without an expected item type, the first item
/// that is not only literals tells it, so `[1, x]` with an `i32` x is all
/// `i32`. An empty one needs a type from around it, like `None`.
fn vec_literal(
    env: &mut TcEnv,
    items: &[ast::Expr],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let mut values: Vec<Option<typed::Expr>> = vec![None; items.len()];
    let item_ty = match expected {
        Some(ty) => ty.clone(),
        None if items.is_empty() => {
            env.error(
                Diagnostic::error("E0234", "cannot tell what the items of this `Vec` are")
                    .primary(span.clone(), "an empty `Vec`")
                    .help("give it a type, as in `let v: Vec<int> = [];`"),
            );
            return error_expr(span);
        }
        None => {
            let first = items.iter().position(|e| !only_literals(e)).unwrap_or(0);
            let value = infer_expr(env, &items[first]);
            let ty = value.ty.clone();
            values[first] = Some(value);
            ty
        }
    };
    for (value, item) in values.iter_mut().zip(items) {
        if value.is_none() {
            *value = Some(check_expr(env, item, &item_ty));
        }
    }
    let ty = Type::Vec(Box::new(item_ty));
    typed::Expr {
        kind: typed::ExprKind::VecLit(values.into_iter().flatten().collect()),
        ty,
        span,
    }
}

/// The parts of a range used to slice: `a..b`, `a..=b`, `a..`, `..b`,
/// `..=b` or `..`. The start and end, if written, and whether the end is
/// included.
fn range_parts(index: &ast::Expr) -> Option<(Option<&ast::Expr>, Option<&ast::Expr>, bool)> {
    match &index.kind {
        ExprKind::Range(start, end) => Some((Some(start), Some(end), false)),
        ExprKind::RangeInclusive(start, end) => Some((Some(start), Some(end), true)),
        ExprKind::OpenRange(start, end, inclusive) => {
            Some((start.as_deref(), end.as_deref(), *inclusive))
        }
        _ => None,
    }
}

/// `v[i]`, an item of a `Vec`, or `s[a..b]`, a slice of text.
fn infer_index(env: &mut TcEnv, base: &ast::Expr, index: &ast::Expr, span: Span) -> typed::Expr {
    if let Some((start, end, inclusive)) = range_parts(index) {
        return infer_slice(env, base, start, end, inclusive, false, span);
    }
    if is_place(base) {
        return match check_index_place(env, base, index, span.clone()) {
            Some(place) => place.expr,
            None => error_expr(span),
        };
    }
    let value = deref_all(infer_expr(env, base));
    let index = check_expr(env, index, &Type::Int64);
    match value.ty.clone() {
        Type::Vec(item) | Type::Slice(item, _) => typed::Expr {
            kind: typed::ExprKind::Index(Box::new(value), Box::new(index)),
            ty: *item,
            span,
        },
        ty if ty.is_unknown() => base_or_error(value, span),
        ty => {
            index_error(env, &ty, base.span.clone());
            error_expr(span)
        }
    }
}

fn index_error(env: &mut TcEnv, ty: &Type, span: Span) {
    let error = if ty.is_text() {
        Diagnostic::error("E0212", "text cannot be indexed by position")
            .primary(span, format!("this is `{}`", ty))
            .note("a character may take more than one byte")
            .help("use `s[a..b]` for part of it, or `for c in s.chars()`")
    } else {
        Diagnostic::error("E0212", format!("cannot index `{}`", ty))
            .primary(span, format!("this is `{}`", ty))
            .note("only a `Vec` or a slice can be indexed")
    };
    env.error(error);
}

/// `s[a..b]` or `s[a..=b]`: a `BStr` of the bytes from `a`, which views a
/// `String` as `&s` does, or a slice of the items of a `Vec` or slice.
/// `&mut v[a..b]` is a `&mut` slice, which `v` must allow.
fn infer_slice(
    env: &mut TcEnv,
    base: &ast::Expr,
    start: Option<&ast::Expr>,
    end: Option<&ast::Expr>,
    inclusive: bool,
    mutable: bool,
    span: Span,
) -> typed::Expr {
    let mut place = None;
    let text = if is_place(base) {
        match check_place(env, base) {
            Some(mut found) => {
                // Through references, the last one decides whether the
                // items can change.
                while let Type::Ref(pointee, through) = found.ty.clone() {
                    found.expr = deref(found.expr, (*pointee).clone());
                    found.ty = *pointee;
                    found.through = Some((through, base.span.clone()));
                }
                let expr = found.expr.clone();
                place = Some(found);
                expr
            }
            None => error_expr(base.span.clone()),
        }
    } else {
        deref_all(infer_expr(env, base))
    };
    // With no start, it starts at the first; with no end, it goes to the end.
    let start = match start {
        Some(start) => check_expr(env, start, &Type::Int64),
        None => typed::Expr {
            kind: typed::ExprKind::Int(0),
            ty: Type::Int64,
            span: base.span.end..base.span.end,
        },
    };
    let end = end.map(|end| Box::new(check_expr(env, end, &Type::Int64)));
    let slice = |ty| typed::Expr {
        kind: typed::ExprKind::Slice(
            Box::new(text.clone()),
            Box::new(start.clone()),
            end.clone(),
            inclusive,
        ),
        ty,
        span: span.clone(),
    };
    match text.ty.clone() {
        Type::String | Type::BStr if mutable => {
            env.error(
                Diagnostic::error("E0216", "text cannot be sliced as mutable")
                    .primary(span.clone(), "a `&mut` slice of text")
                    .help("change a `String` with its methods, such as `push_str`"),
            );
            error_expr(span)
        }
        Type::String | Type::BStr => slice(Type::BStr),
        Type::Slice(_, false) if mutable => {
            env.error(
                Diagnostic::error("E0216", "cannot borrow the items of a `&` slice as mutable")
                    .primary(base.span.clone(), format!("this is `{}`", text.ty))
                    .help("make it a `&mut` slice"),
            );
            error_expr(span)
        }
        Type::Vec(item) | Type::Slice(item, _) => {
            if mutable && matches!(text.ty, Type::Vec(_)) {
                if let Some(place) = &place {
                    require_writable(env, place, base, "borrow");
                }
            }
            slice(Type::Slice(item, mutable))
        }
        ty if ty.is_unknown() => base_or_error(text, span),
        ty => {
            env.error(
                Diagnostic::error("E0212", format!("cannot slice `{}`", ty))
                    .primary(base.span.clone(), format!("this is `{}`", ty))
                    .note("only text, a `Vec` or a slice can be sliced"),
            );
            error_expr(span)
        }
    }
}

/// Add the parts of a `++` chain in order. Returns whether `expr` is text, or
/// `None` after an error.
fn concat_parts(env: &mut TcEnv, expr: &ast::Expr, parts: &mut Vec<typed::Expr>) -> Option<bool> {
    if let ExprKind::Concat(l, r) = &expr.kind {
        let l_text = concat_parts(env, l, parts);
        let r_text = concat_parts(env, r, parts);
        let (l_text, r_text) = (l_text?, r_text?);
        if !l_text && !r_text {
            env.error(
                Diagnostic::error("E0212", "`++` needs text on at least one side")
                    .primary(expr.span.clone(), "neither side is a `String` or `BStr`")
                    .help("start with text, as in `\"\" ++ a ++ b`, or use `a.to_string()`"),
            );
            return None;
        }
        return Some(true);
    }
    let value = deref_all(infer_expr(env, expr));
    if value.ty == Type::Unit {
        env.error(
            Diagnostic::error("E0212", "cannot join `()` to text")
                .primary(value.span.clone(), "has no value"),
        );
        return None;
    }
    if reject_fn_text(env, &value, "cannot join {} to text") {
        return None;
    }
    let text = value.ty.is_text() || value.ty.is_unknown();
    parts.push(value);
    Some(text)
}

/// A global lasts for the whole program, so it cannot hold a reference to
/// anything that does not. Reports `ty` if it has one.
fn no_stored_refs(env: &mut TcEnv, ty: &Type, span: Span, place: &str) -> bool {
    if !ty.contains_ref() {
        return true;
    }
    env.error(
        Diagnostic::error("E0230", format!("{} cannot hold a reference", place))
            .primary(span, format!("this is `{}`", ty))
            .note("a reference only lasts as long as what it borrows"),
    );
    false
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
            (check_expr(env, value, &expected), expected)
        }
        None => {
            let value = infer_expr(env, value);
            let ty = value.ty.clone();
            (value, ty)
        }
    };
    let diverges = value.ty == Type::Never;

    let stmt = match &binding.kind {
        BindingKind::Name(name) => {
            let local = env.push_name(name, ty.clone(), mutable, binding.span.clone());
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
            let pattern = bind_pattern(env, binding, &ty, mutable);
            // Each name with `mut` can change; codegen gives them all slots.
            Some(typed::Stmt::LetPattern {
                pattern,
                mutable: mutable || has_mut_name(binding),
                value,
            })
        }
        // Only inside a tuple, which the grammar sees to.
        BindingKind::MutName(_) => None,
    };
    (stmt, diverges)
}

/// The pattern of `let (a, (b, _)) = ...`, which declares its names.
fn bind_pattern(
    env: &mut TcEnv,
    binding: &ast::Binding,
    ty: &Type,
    mutable: bool,
) -> typed::Pattern {
    match &binding.kind {
        BindingKind::Name(name) | BindingKind::MutName(name) => {
            let mutable = mutable || matches!(binding.kind, BindingKind::MutName(_));
            let local = env.push_name(name, ty.clone(), mutable, binding.span.clone());
            if let Some(local) = env.scopes.last_mut().and_then(|s| s.get_mut(name)) {
                local.is_let = true;
            }
            typed::Pattern::Bind(local)
        }
        BindingKind::Wildcard => typed::Pattern::Wildcard,
        BindingKind::Tuple(items) => match ty {
            Type::Tuple(types) if types.len() == items.len() => typed::Pattern::Tuple(
                items
                    .iter()
                    .zip(types)
                    .map(|(b, t)| bind_pattern(env, b, t, mutable))
                    .collect(),
            ),
            _ => {
                if !ty.is_unknown() {
                    env.error(
                        Diagnostic::error(
                            "E0214",
                            format!(
                                "expected a tuple of {}, found `{}`",
                                count(items.len(), "item"),
                                ty
                            ),
                        )
                        .primary(binding.span.clone(), "this pattern")
                        .note(format!("the value is `{}`", ty)),
                    );
                }
                push_unknown(env, binding);
                typed::Pattern::Wildcard
            }
        },
    }
}

fn has_mut_name(binding: &ast::Binding) -> bool {
    match &binding.kind {
        BindingKind::MutName(_) => true,
        BindingKind::Tuple(items) => items.iter().any(has_mut_name),
        BindingKind::Name(_) | BindingKind::Wildcard => false,
    }
}

/// Declare the names in an unsupported binding, so their uses are not errors.
fn push_unknown(env: &mut TcEnv, binding: &ast::Binding) {
    match &binding.kind {
        BindingKind::Name(name) | BindingKind::MutName(name) => {
            env.push_name(name, Type::Error, true, binding.span.clone());
        }
        BindingKind::Wildcard => {}
        BindingKind::Tuple(items) => items.iter().for_each(|b| push_unknown(env, b)),
    }
}

/// Γ ⊢ expr ⇐ expected
fn check_expr(env: &mut TcEnv, expr: &ast::Expr, expected: &Type) -> typed::Expr {
    if let ExprKind::Error = expr.kind {
        return error_expr(expr.span.clone());
    }
    // A closure takes its parameters' types from the function type expected.
    if let ExprKind::Closure(params, body, is_move) = &expr.kind {
        let closure = check_closure(
            env,
            params,
            body,
            *is_move,
            Some(expected),
            expr.span.clone(),
        );
        if !compatible(&closure.ty, expected) {
            env.error(mismatch(expected, &closure.ty, expr.span.clone()));
            return error_expr(expr.span.clone());
        }
        return closure;
    }
    if let ExprKind::If(s) = &expr.kind {
        return check_if(env, s, Some(expected), expr.span.clone());
    }
    if let ExprKind::Match { value, arms } = &expr.kind {
        return check_match(env, value, arms, Some(expected), expr.span.clone());
    }
    // `None`, `Ok(..)` and `Err(..)` need the expected type for the rest of
    // theirs; `Some(1)` uses it for the literal.
    if let ExprKind::Variant(name, payload) = &expr.kind {
        let wanted = if name == "Some" || name == "None" {
            typed::OPTION
        } else {
            typed::RESULT
        };
        match expected {
            Type::Enum(named, _) if named.id == wanted => {
                return builtin_variant(
                    env,
                    name,
                    payload.as_deref(),
                    Some(expected),
                    expr.span.clone(),
                );
            }
            // The expected type is already an error: say nothing more.
            Type::Error => {
                if let Some(payload) = payload {
                    infer_expr(env, payload);
                }
                return error_expr(expr.span.clone());
            }
            ty if ty.is_unknown() => {}
            _ if name == "Some" => {}
            _ => {
                let found = if wanted == typed::OPTION {
                    "Option<_>"
                } else {
                    "Result<_, _>"
                };
                env.error(
                    Diagnostic::error(
                        "E0214",
                        format!("expected `{}`, found `{}`", expected, found),
                    )
                    .primary(expr.span.clone(), format!("this is `{}`", found)),
                );
                if let Some(payload) = payload {
                    infer_expr(env, payload);
                }
                return error_expr(expr.span.clone());
            }
        }
    }
    // `&s` where text is wanted is a view of the `String`.
    if let (ExprKind::Reference(inner), Type::BStr) = (&expr.kind, expected) {
        return check_view(env, inner, expr.span.clone());
    }
    // `&v` where a slice is wanted is a slice of all of the `Vec`.
    if let (
        ExprKind::Reference(inner) | ExprKind::MutReference(inner),
        Type::Slice(item, wanted_mut),
    ) = (&expr.kind, expected)
    {
        let borrowed_mut = matches!(expr.kind, ExprKind::MutReference(_));
        return check_slice_view(
            env,
            inner,
            item,
            borrowed_mut,
            *wanted_mut,
            expr.span.clone(),
        );
    }
    // `let r: &i32 = &5;` makes the 5 an i32.
    if let (ExprKind::Reference(inner) | ExprKind::MutReference(inner), Type::Ref(pointee, _)) =
        (&expr.kind, expected)
    {
        let mutable = matches!(expr.kind, ExprKind::MutReference(_));
        return check_borrow(env, inner, mutable, Some(pointee), expr.span.clone());
    }
    // Each item against the `Vec`'s item type.
    if let (ExprKind::Array(items), Type::Vec(item)) = (&expr.kind, expected) {
        return vec_literal(env, items, Some(item), expr.span.clone());
    }
    // The expected type was an error, already reported: say nothing more.
    if let (ExprKind::Array(items), Type::Error) = (&expr.kind, expected) {
        items.iter().for_each(|e| {
            infer_expr(env, e);
        });
        return error_expr(expr.span.clone());
    }
    // Each item against its type, so that `let t: (i32, f32) = (1, 2.0);` works.
    if let (ExprKind::Tuple(items), Type::Tuple(types)) = (&expr.kind, expected) {
        if items.len() == types.len() {
            return tuple_expr(env, items, Some(types), expr.span.clone());
        }
    }
    // Literals take the expected type, and so do operands of operators that
    // give their operands' type, so `let x: f32 = 2.0 * 1.5;` is all f32.
    if expected.is_number() {
        if let Some(value) = literal(expr).filter(|_| expected.is_int()) {
            return check_literal(env, value, expected, expr.span.clone());
        }
        if let Some(value) = float_literal(expr).filter(|_| expected.is_float()) {
            if *expected == Type::Float32 && (value as f32).is_infinite() {
                env.error(
                    Diagnostic::error("E0213", format!("`{:e}` does not fit in `f32`", value))
                        .primary(expr.span.clone(), "out of range")
                        .note(format!("`f32` holds up to about {:e}", f32::MAX)),
                );
                return error_expr(expr.span.clone());
            }
            return float_expr(value, expected, expr.span.clone());
        }
        if let ExprKind::Neg(inner) = &expr.kind {
            let inner = check_expr(env, inner, expected);
            return neg(inner, expr.span.clone());
        }
        // So that `let x: i32 = !0;` makes the 0 an i32.
        if let ExprKind::Not(inner) = &expr.kind {
            if expected.is_int() {
                let inner = check_expr(env, inner, expected);
                return not(inner, expr.span.clone());
            }
        }
        // Bitwise operators on a float are reported by `infer_expr`.
        let pushes = |op: &BinaryOp| expected.is_int() || !op.is_bitwise();
        if let Some((op, l, r)) = arithmetic(expr).filter(|(op, ..)| pushes(op)) {
            let l = check_expr(env, l, expected);
            let r = check_expr(env, r, expected);
            return binary(op, l, r, expected.clone(), expr.span.clone());
        }
    }

    // Values whose type arguments the expected type can tell.
    let span = expr.span.clone();
    let found = match &expr.kind {
        ExprKind::Call(callee, args) => infer_call(env, callee, args, Some(expected), span),
        ExprKind::StructLit(name, fields) => {
            infer_struct_literal(env, name, fields, Some(expected), span)
        }
        ExprKind::FieldAccess(base, variant) if path_of(base).is_some() => {
            path_value(env, expr, base, variant, Some(expected), span)
        }
        // A function named where a function type is expected, which tells a
        // generic one's type arguments.
        ExprKind::Identifier(name)
            if env.lookup(name).is_none() && env.global_named(name).is_none() =>
        {
            match env.function_named(name) {
                Some(Some(id)) => fn_value(env, id, Some(expected), span),
                _ => infer_expr(env, expr),
            }
        }
        _ => infer_expr(env, expr),
    };
    // A reference to a `Vec`, where a slice is wanted, is looked through;
    // only a `&mut` one makes a `&mut` slice.
    if let (Type::Slice(_, wanted_mut), Type::Ref(_, mutable)) = (expected, &found.ty) {
        let target = deref_all(found.clone());
        if let Type::Vec(_) = target.ty {
            let item = vec_item(&target.ty);
            if (*mutable || !wanted_mut)
                && compatible(&Type::Slice(Box::new(item), *wanted_mut), expected)
            {
                return slice_of(target, *wanted_mut);
            }
        }
    }
    // A `&mut` slice where a `&` one is wanted is lent as one.
    if let (Type::Slice(item, false), Type::Slice(found_item, true)) = (expected, &found.ty) {
        if compatible(found_item, item) {
            return reslice(found, false);
        }
    }
    // A reference to text, where text is wanted, is looked through.
    if *expected == Type::BStr && matches!(found.ty, Type::Ref(..)) {
        let target = deref_all(found.clone());
        match target.ty {
            Type::String => return view(target),
            Type::BStr => return target,
            _ => {}
        }
    }
    if !compatible(&found.ty, expected) {
        let mut error = mismatch(expected, &found.ty, expr.span.clone());
        if let Some(n) = literal(expr).filter(|_| expected.is_float()) {
            error = error.help(format!("write `{}.0` for a float", n));
        } else if found.ty.is_number() && expected.is_number() {
            error = error.help(format!("convert it with `as {}`", expected));
        } else if *expected == Type::BStr && found.ty == Type::String {
            error = error.help("view it with `&`, or pass a literal");
        } else if *expected == Type::String && found.ty == Type::BStr {
            error = error.help("make an owned `String` of it with `.to_string()`");
        } else if *expected == Type::Unit {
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
    if let ExprKind::Error = expr.kind {
        return error_expr(span);
    }
    if let Some(value) = literal(expr) {
        return check_literal(env, value, &Type::Int64, span);
    }
    if let Some((op, l, r)) = arithmetic(expr) {
        let symbol = op.to_string();
        let (l, r) = infer_operands(env, l, r, |env, e| {
            let found = infer_operand(env, e, &symbol);
            if op.is_bitwise() && found.ty.is_float() {
                return reject_operand(env, found, &symbol);
            }
            found
        });
        let ty = join(&l.ty, &r.ty);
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
            // Numbers convert to numbers, and a char to its code point.
            let converts = (inner.ty.is_number() || inner.ty == Type::Char) && target.is_number();
            if !converts || (inner.ty == Type::Char && !target.is_int()) {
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
        ExprKind::Call(callee, args) => return infer_call(env, callee, args, None, span),
        ExprKind::Pipe(value, target) => return infer_pipe(env, value, target, span),
        ExprKind::If(s) => return check_if(env, s, None, span),
        ExprKind::Match { value, arms } => return check_match(env, value, arms, None, span),
        ExprKind::Bool(b) => {
            return typed::Expr {
                kind: typed::ExprKind::Bool(*b),
                ty: Type::Bool,
                span,
            }
        }
        ExprKind::Not(inner) => {
            let inner = infer_expr(env, inner);
            if !(inner.ty.is_int() || inner.ty == Type::Bool) {
                return require_bool_or_int(env, inner, "!");
            }
            return not(inner, span);
        }
        ExprKind::LogicalAnd(l, r) | ExprKind::LogicalOr(l, r) => {
            let l = Box::new(check_expr(env, l, &Type::Bool));
            let r = Box::new(check_expr(env, r, &Type::Bool));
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
        ExprKind::Number(ast::Number::Float64(f)) => return float_expr(*f, &Type::Float64, span),
        ExprKind::Tuple(items) if items.is_empty() => {
            return typed::Expr {
                kind: typed::ExprKind::Unit,
                ty: Type::Unit,
                span,
            }
        }
        ExprKind::Tuple(items) => return tuple_expr(env, items, None, span),
        ExprKind::TupleIndex(base, index) => return infer_tuple_index(env, base, *index, span),
        ExprKind::DotAccess(base, field) => return infer_field(env, base, field, span),
        ExprKind::StructLit(name, fields) => {
            return infer_struct_literal(env, name, fields, None, span)
        }
        ExprKind::FieldAccess(base, variant) if path_of(base).is_some() => {
            return path_value(env, expr, base, variant, None, span);
        }
        ExprKind::Variant(name, payload) => {
            return builtin_variant(env, name, payload.as_deref(), None, span)
        }
        ExprKind::Try(inner) => return infer_try(env, inner, span),
        ExprKind::String(text) => {
            return typed::Expr {
                kind: typed::ExprKind::Str(text.clone()),
                ty: Type::BStr,
                span,
            }
        }
        ExprKind::Concat(..) => return infer_concat(env, expr),
        ExprKind::Char(c) => {
            return typed::Expr {
                kind: typed::ExprKind::Int(i64::from(u32::from(*c))),
                ty: Type::Char,
                span,
            }
        }
        ExprKind::Array(items) => return vec_literal(env, items, None, span),
        ExprKind::Index(base, index) => return infer_index(env, base, index, span),
        ExprKind::Reference(inner) => return check_borrow(env, inner, false, None, span),
        ExprKind::MutReference(inner) => return check_borrow(env, inner, true, None, span),
        ExprKind::Deref(inner) => return infer_deref(env, inner, span),
        ExprKind::Await(inner) => return infer_await(env, inner, span),

        ExprKind::Range(..) | ExprKind::RangeInclusive(..) => "ranges",
        ExprKind::FieldAccess(..) | ExprKind::AssocCall(..) => "paths with more than one `::`",
        ExprKind::MethodCall(..) => "methods",
        ExprKind::Closure(params, body, is_move) => {
            return check_closure(env, params, body, *is_move, None, span)
        }
        _ => "this operator",
    };
    env.unsupported(what, span.clone());
    error_expr(span)
}

/// `(a, b)`, each item checked against its type if the tuple's is known.
fn tuple_expr(
    env: &mut TcEnv,
    items: &[ast::Expr],
    expected: Option<&[Type]>,
    span: Span,
) -> typed::Expr {
    let items: Vec<typed::Expr> = match expected {
        Some(types) => items
            .iter()
            .zip(types)
            .map(|(e, t)| check_expr(env, e, t))
            .collect(),
        None => items.iter().map(|e| infer_expr(env, e)).collect(),
    };
    let ty = Type::Tuple(items.iter().map(|e| e.ty.clone()).collect());
    aggregate(typed::ExprKind::Tuple, items, ty, span)
}

/// A value built from parts: if one of them never finishes, neither does it.
fn aggregate(
    kind: fn(Vec<typed::Expr>) -> typed::ExprKind,
    parts: Vec<typed::Expr>,
    ty: Type,
    span: Span,
) -> typed::Expr {
    let ty = if parts.iter().any(|p| p.ty == Type::Never) {
        Type::Never
    } else {
        ty
    };
    typed::Expr {
        kind: kind(parts),
        ty,
        span,
    }
}

fn field_expr(base: typed::Expr, index: usize, ty: Type, span: Span) -> typed::Expr {
    typed::Expr {
        kind: typed::ExprKind::Field(Box::new(base), index),
        ty,
        span,
    }
}

/// `Shape::Circle(1.5)`, or `Color::Red` when `args` is `None`.
fn variant_expr(
    env: &mut TcEnv,
    enum_name: &ast::Ident,
    variant: &ast::Ident,
    args: Option<&[ast::Expr]>,
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let Some((ty, index)) = resolve_variant(env, enum_name, variant) else {
        args.into_iter().flatten().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    };
    let Type::Enum(named, enum_args) = &ty else {
        unreachable!("resolve_variant gives an enum")
    };
    let fields = env.types.variant_fields(named, enum_args, index);
    let full_name = format!("{}::{}", enum_name.kind, variant.kind);
    let args = args.unwrap_or(&[]);
    if args.len() != fields.len() {
        let error = Diagnostic::error(
            "E0206",
            format!(
                "`{}` has {}, but {} given",
                full_name,
                count(fields.len(), "field"),
                match args.len() {
                    1 => "1 was".to_string(),
                    n => format!("{} were", n),
                }
            ),
        )
        .primary(span.clone(), "in this value");
        env.error(match fields.len() {
            0 => error.help(format!("write `{}` alone", full_name)),
            _ => error.help(format!(
                "write `{}({})`",
                full_name,
                vec!["..."; fields.len()].join(", ")
            )),
        });
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    }
    // A generic enum's type arguments come from the expected type and the fields.
    let mut solver = Solver::new(enum_args.len());
    if let Some(expected) = expected {
        solver.unify(&ty, expected);
    }
    let to_check: Vec<(&ast::Expr, &Type)> = args.iter().zip(&fields).collect();
    let values = solve_args(env, &mut solver, &to_check);
    let names = generic_names(&env.type_names, &named.name);
    let Some(type_args) = solver.finish(env, &names, &full_name, &span) else {
        return error_expr(span);
    };
    let ty = Type::Enum(named.clone(), type_args);
    variant_value(index, values, ty, span)
}

fn variant_value(index: usize, values: Vec<typed::Expr>, ty: Type, span: Span) -> typed::Expr {
    let ty = if values.iter().any(|v| v.ty == Type::Never) {
        Type::Never
    } else {
        ty
    };
    typed::Expr {
        kind: typed::ExprKind::Variant(index, values),
        ty,
        span,
    }
}

/// `Some(x)`, `None`, `Ok(x)` or `Err(e)`. Only `Some(x)` shows its whole
/// type; the others need `expected`.
fn builtin_variant(
    env: &mut TcEnv,
    name: &str,
    payload: Option<&ast::Expr>,
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let (enum_id, index) = match name {
        "None" => (typed::OPTION, 0),
        "Some" => (typed::OPTION, 1),
        "Ok" => (typed::RESULT, 0),
        _ => (typed::RESULT, 1),
    };
    match expected {
        Some(ty @ Type::Enum(named, args)) if named.id == enum_id => {
            let fields = env.types.variant_fields(named, args, index);
            let values = payload
                .iter()
                .zip(&fields)
                .map(|(p, t)| check_expr(env, p, t))
                .collect();
            variant_value(index, values, ty.clone(), span)
        }
        _ if name == "Some" => {
            let value = infer_expr(env, payload.expect("`Some` has a value"));
            let ty = Type::option(value.ty.clone());
            variant_value(index, vec![value], ty, span)
        }
        _ => {
            if let Some(payload) = payload {
                infer_expr(env, payload);
            }
            let (what, example) = if enum_id == typed::OPTION {
                ("`Option`", "let x: Option<int> = None;")
            } else {
                ("`Result`", "let r: Result<int, bool> = Ok(1);")
            };
            env.error(
                Diagnostic::error("E0226", format!("cannot tell which {} `{}` is", what, name))
                    .primary(span.clone(), "its type is not known here")
                    .help(format!("give it a type: `{}`", example)),
            );
            error_expr(span)
        }
    }
}

/// `value?`: the value inside a `Some` or `Ok`, or else return the `None` or
/// `Err` from the function. It becomes a `match`:
///
///     match value { Some(x) => x, None => return None }
///     match value { Ok(x) => x, Err(e) => return Err(e) }
fn infer_try(env: &mut TcEnv, inner: &ast::Expr, span: Span) -> typed::Expr {
    let value = infer_expr(env, inner);
    let (named, args) = match &value.ty {
        Type::Enum(named, args) if named.id == typed::OPTION || named.id == typed::RESULT => {
            (named.clone(), args.clone())
        }
        ty if ty.is_unknown() => return base_or_error(value, span),
        ty => {
            env.error(
                Diagnostic::error("E0227", "`?` needs an `Option` or a `Result`")
                    .primary(inner.span.clone(), format!("this is `{}`", ty)),
            );
            return error_expr(span);
        }
    };
    let is_option = named.id == typed::OPTION;
    let ret = env.ret.clone().unwrap_or(Type::Error);
    let fits = match &ret {
        Type::Enum(ret_named, ret_args) if ret_named.id == named.id => {
            is_option || compatible(&args[1], &ret_args[1])
        }
        ty => ty.is_unknown(),
    };
    if !fits {
        let message = if is_option {
            "`?` on an `Option` needs a function that returns an `Option`".to_string()
        } else {
            format!(
                "`?` would return `Err` of `{}`, which the function cannot",
                args[1]
            )
        };
        let mut error = Diagnostic::error("E0227", message).primary(span.clone(), "here");
        if let Some(ret_span) = env.ret_span.clone() {
            error = error.secondary(ret_span, format!("the function returns `{}`", ret));
        }
        if !is_option {
            error = error.note("there is no conversion between error types yet");
        }
        env.error(error);
        return error_expr(span);
    }

    let inner_ty = args[0].clone();
    let x = env.fresh_local();
    let local = |id, ty: &Type| typed::Expr {
        kind: typed::ExprKind::Local(id),
        ty: ty.clone(),
        span: span.clone(),
    };
    let (good, bad) = if is_option { (1, 0) } else { (0, 1) };
    let good_arm = typed::Arm {
        pattern: typed::Pattern::Variant(good, vec![typed::Pattern::Bind(x)]),
        guard: None,
        body: typed::Block {
            stmts: Vec::new(),
            value: Some(local(x, &inner_ty)),
            ty: inner_ty.clone(),
        },
    };
    let (bad_pattern, returned) = if is_option {
        (Vec::new(), Vec::new())
    } else {
        let e = env.fresh_local();
        (vec![typed::Pattern::Bind(e)], vec![local(e, &args[1])])
    };
    let bad_arm = typed::Arm {
        pattern: typed::Pattern::Variant(bad, bad_pattern),
        guard: None,
        body: typed::Block {
            stmts: vec![typed::Stmt::Return(Some(variant_value(
                bad,
                returned,
                ret,
                span.clone(),
            )))],
            value: None,
            ty: Type::Never,
        },
    };
    let ty = if value.ty == Type::Never {
        Type::Never
    } else {
        inner_ty
    };
    typed::Expr {
        kind: typed::ExprKind::Match(Box::new(typed::Match {
            value,
            local: env.fresh_local(),
            arms: vec![good_arm, bad_arm],
        })),
        ty,
        span,
    }
}

/// `t.0`
fn infer_tuple_index(env: &mut TcEnv, base: &ast::Expr, index: usize, span: Span) -> typed::Expr {
    let base = infer_expr(env, base);
    tuple_index_of(env, base, index, span)
}

fn tuple_index_of(env: &mut TcEnv, base: typed::Expr, index: usize, span: Span) -> typed::Expr {
    let base = deref_all(base);
    match &base.ty {
        Type::Tuple(items) if index < items.len() => {
            let ty = items[index].clone();
            field_expr(base, index, ty, span)
        }
        ty if ty.is_unknown() => base_or_error(base, span),
        ty => {
            let mut error =
                Diagnostic::error("E0222", format!("`{}` has no field `{}`", ty, index))
                    .primary(span.clone(), "no such field");
            error = match ty {
                Type::Tuple(items) => {
                    error.note(format!("its fields are numbered 0 to {}", items.len() - 1))
                }
                Type::Struct(..) => error.help("a struct's fields have names: write `p.x`"),
                _ => error,
            };
            env.error(error);
            error_expr(span)
        }
    }
}

/// Report the use of a field that is not `pub` outside its struct's module.
fn report_private_field(env: &mut TcEnv, named: &typed::Named, index: usize, span: &Span) {
    let public = env
        .public_fields
        .get(&named.id)
        .and_then(|p| p.get(index))
        .copied()
        .unwrap_or(true);
    let owner = env
        .visibility
        .get(&*named.name)
        .map(|(o, _)| o.clone())
        .unwrap_or_default();
    if public || within(&env.module, &owner) {
        return;
    }
    let field = env.types.structs[named.id].fields[index].name.clone();
    env.error(
        Diagnostic::error(
            "E0253",
            format!("field `{}` of `{}` is private", field, named.name),
        )
        .primary(span.clone(), "used outside its module")
        .help(format!(
            "add `pub` before `{}` in the struct's declaration",
            field
        )),
    );
}

/// `p.x`
fn infer_field(env: &mut TcEnv, base: &ast::Expr, field: &ast::Ident, span: Span) -> typed::Expr {
    let base = infer_expr(env, base);
    field_of(env, base, field, span)
}

fn field_of(env: &mut TcEnv, base: typed::Expr, field: &ast::Ident, span: Span) -> typed::Expr {
    let base = deref_all(base);
    match &base.ty {
        Type::Struct(named, _) => {
            let def = &env.types.structs[named.id];
            match def.fields.iter().position(|f| f.name == field.kind) {
                Some(i) => {
                    let named = named.clone();
                    report_private_field(env, &named, i, &field.span);
                    let ty = env.types.fields(&base.ty)[i].clone();
                    field_expr(base, i, ty, span)
                }
                None => {
                    let error = unknown_field(&def.name, &def.fields, field);
                    env.error(error);
                    error_expr(span)
                }
            }
        }
        ty if ty.is_unknown() => base_or_error(base, span),
        ty => {
            let mut error =
                Diagnostic::error("E0222", format!("`{}` has no field `{}`", ty, field.kind))
                    .primary(field.span.clone(), "no such field");
            if let Type::Tuple(_) = ty {
                error = error.help("a tuple's fields are numbered: write `t.0`");
            }
            env.error(error);
            error_expr(span)
        }
    }
}

/// An expression on a value that never finishes never finishes either; one
/// on a value with an error is an error.
fn base_or_error(base: typed::Expr, span: Span) -> typed::Expr {
    match base.ty {
        Type::Never => base,
        _ => error_expr(span),
    }
}

fn unknown_field(owner: &str, fields: &[typed::FieldDef], field: &ast::Ident) -> Diagnostic {
    let names: Vec<String> = fields.iter().map(|f| format!("`{}`", f.name)).collect();
    let error = Diagnostic::error(
        "E0222",
        format!("`{}` has no field `{}`", owner, field.kind),
    )
    .primary(field.span.clone(), "no such field");
    match names.len() {
        0 => error.note(format!("`{}` has no fields", owner)),
        _ => error.note(format!("its fields are {}", names.join(", "))),
    }
}

/// `Point <- (x: 1, y: 2)`. Fields left out take their default values.
fn infer_struct_literal(
    env: &mut TcEnv,
    name: &ast::Ident,
    fields: &[(ast::Ident, ast::Expr)],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let named = match env.type_by_name(&name.kind).as_ref() {
        Some(Type::Struct(named, _)) => named.clone(),
        found => {
            match found {
                // Already reported.
                Some(Type::Error) => {}
                Some(_) => env.error(
                    Diagnostic::error("E0205", format!("`{}` is not a struct", name.kind))
                        .primary(name.span.clone(), "an enum")
                        .help(format!("write `{}::Variant`", name.kind)),
                ),
                None => env.error(
                    Diagnostic::error("E0203", format!("unknown struct `{}`", name.kind))
                        .primary(name.span.clone(), "not found"),
                ),
            }
            fields.iter().for_each(|(_, e)| {
                infer_expr(env, e);
            });
            return error_expr(span);
        }
    };
    let def = env.types.structs[named.id].clone();
    env.report_private(&def.name, &name.span);
    // A generic struct's type arguments come from the expected type and the
    // fields' values.
    let mut solver = Solver::new(def.params);
    if let Some(expected @ Type::Struct(..)) = expected {
        if let Some(generic) = env.type_names.get(&def.name).cloned() {
            solver.unify(&generic, expected);
        }
    }

    let mut written = Vec::new();
    let mut ok = true;
    for (field, value) in fields {
        match def.fields.iter().position(|f| f.name == field.kind) {
            None => {
                env.error(unknown_field(&def.name, &def.fields, field));
                infer_expr(env, value);
                ok = false;
            }
            Some(i) if written.iter().any(|(j, _)| *j == i) => {
                env.error(
                    Diagnostic::error("E0202", format!("field `{}` is given twice", field.kind))
                        .primary(field.span.clone(), "given again here"),
                );
                infer_expr(env, value);
                ok = false;
            }
            Some(i) => {
                report_private_field(env, &named, i, &field.span);
                written.push((i, value));
            }
        }
    }
    let to_check: Vec<(&ast::Expr, &Type)> = written
        .iter()
        .map(|(i, v)| (*v, &def.fields[*i].ty))
        .collect();
    let checked = solve_args(env, &mut solver, &to_check);
    let mut values: Vec<Option<typed::Expr>> = vec![None; def.fields.len()];
    for ((i, _), value) in written.iter().zip(checked) {
        values[*i] = Some(value);
    }
    let written: Vec<usize> = written.iter().map(|(i, _)| *i).collect();

    let mut missing = Vec::new();
    for (i, field) in def.fields.iter().enumerate() {
        if values[i].is_some() {
            continue;
        }
        match env.defaults[named.id][i].clone() {
            Some(default) => {
                let value = match solver.apply(&field.ty) {
                    Some(ty) => check_default(env, &default, &ty),
                    None => {
                        let value = check_default(env, &default, &Type::Error);
                        solver.unify(&field.ty, &value.ty);
                        value
                    }
                };
                values[i] = Some(value);
            }
            None => missing.push(format!("`{}`", field.name)),
        }
    }
    if !missing.is_empty() {
        let fields = if missing.len() == 1 {
            "field"
        } else {
            "fields"
        };
        env.error(
            Diagnostic::error(
                "E0223",
                format!(
                    "missing {} {} in `{}`",
                    fields,
                    missing.join(", "),
                    def.name
                ),
            )
            .primary(span.clone(), "not given")
            .help(format!(
                "give {} a value: `{}: ...`",
                if missing.len() == 1 { "it" } else { "them" },
                missing[0].trim_matches('`')
            )),
        );
        return error_expr(span);
    }
    if !ok {
        return error_expr(span);
    }
    let Some(type_args) = solver.finish(
        env,
        &generic_names(&env.type_names, &def.name),
        &def.name,
        &span,
    ) else {
        return error_expr(span);
    };
    let ty = Type::Struct(named, type_args);
    let values: Vec<typed::Expr> = values.into_iter().flatten().collect();
    in_written_order(env, values, &written, |values| {
        aggregate(typed::ExprKind::Struct, values, ty, span)
    })
}

/// A struct's fields are stored in the order they are declared, but evaluated
/// in the order they are written: those written out of order are evaluated
/// into `let`s first.
fn in_written_order(
    env: &mut TcEnv,
    mut values: Vec<typed::Expr>,
    written: &[usize],
    build: impl FnOnce(Vec<typed::Expr>) -> typed::Expr,
) -> typed::Expr {
    if written.windows(2).all(|w| w[0] < w[1]) {
        return build(values);
    }
    let mut lets = Vec::new();
    for &i in written {
        let local = env.fresh_local();
        let name = typed::Expr {
            kind: typed::ExprKind::Local(local),
            ty: values[i].ty.clone(),
            span: values[i].span.clone(),
        };
        lets.push((local, std::mem::replace(&mut values[i], name)));
    }
    let mut result = build(values);
    for (local, value) in lets.into_iter().rev() {
        let ty = if value.ty == Type::Never {
            Type::Never
        } else {
            result.ty.clone()
        };
        let span = result.span.clone();
        result = typed::Expr {
            kind: typed::ExprKind::Let(local, Box::new(value), Box::new(result)),
            ty,
            span,
        };
    }
    result
}

/// A field's default value, which cannot see the locals where it is used.
fn check_default(env: &mut TcEnv, default: &ast::Expr, ty: &Type) -> typed::Expr {
    let scopes = std::mem::take(&mut env.scopes);
    env.push_scope();
    let value = check_expr(env, default, ty);
    env.scopes = scopes;
    value
}

fn infer_name(env: &mut TcEnv, name: &str, span: Span) -> typed::Expr {
    if let Some(local) = env.lookup(name) {
        return typed::Expr {
            kind: typed::ExprKind::Local(local.id),
            ty: local.ty,
            span,
        };
    }
    if let Some(id) = env.global_named(name) {
        let path = env
            .candidates(name)
            .into_iter()
            .find(|p| env.global_names.contains_key(p))
            .unwrap_or_default();
        env.report_private(&path, &span);
        let ty = check_global(env, id);
        if ty.is_unknown() {
            return error_expr(span);
        }
        return typed::Expr {
            kind: typed::ExprKind::Global(id),
            ty,
            span,
        };
    }
    match env.function_named(name) {
        Some(Some(id)) => return fn_value(env, id, None, span),
        // Declared with an error, which has been reported.
        Some(None) => return error_expr(span),
        None => {}
    }
    if is_print(name) {
        env.error(
            Diagnostic::error("E0205", format!("`{}` cannot be used as a value", name))
                .primary(span.clone(), "only called")
                .help(format!(
                    "wrap it in a closure, as in `|s: BStr| {}(\"{{}}\", s) end`",
                    name
                )),
        );
    } else {
        env.error(
            Diagnostic::error("E0201", format!("cannot find `{}`", name))
                .primary(span.clone(), "not defined here"),
        );
    }
    error_expr(span)
}

/// `|x, y| body end` or `move |x| { ... }`. Its parameters' types are
/// written, or come from the function type `expected`; so does its result's,
/// or else the body gives it. A type that still has type parameters in it,
/// as in a call of a generic function, says nothing.
fn check_closure(
    env: &mut TcEnv,
    params: &[ast::Param],
    body: &ast::Block,
    is_move: bool,
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let known = |t: &Type| !has_placeholder(t) && !t.is_unknown();
    let (expected_params, expected_ret) = match expected {
        Some(Type::Fn(ps, ret)) if ps.len() == params.len() => (
            ps.iter().map(|t| Some(t.clone()).filter(known)).collect(),
            Some((**ret).clone()).filter(known),
        ),
        Some(Type::Fn(ps, _)) => {
            env.error(
                Diagnostic::error(
                    "E0206",
                    format!(
                        "this closure takes {}, but {} expected",
                        count(params.len(), "parameter"),
                        ps.len()
                    ),
                )
                .primary(span.clone(), format!("`{}` is expected", expected.unwrap())),
            );
            return error_expr(span);
        }
        _ => (vec![None; params.len()], None),
    };

    let first_inner = env.next_local;
    env.push_scope();
    let mut typed_params = Vec::new();
    let mut ok = true;
    for (param, wanted) in params.iter().zip(expected_params) {
        if param.mode != ParamMode::Value {
            env.unsupported(
                "`&` and `&mut` before closure parameters",
                param.name.span.clone(),
            );
            ok = false;
        }
        let ty = match (&param.ty, wanted) {
            // A type written that is not the one expected makes the closure's
            // type mismatch, which is reported for it as a whole.
            (Some(written), _) => env.resolve_type(written),
            (None, Some(wanted)) => wanted,
            (None, None) => {
                env.error(
                    Diagnostic::error(
                        "E0234",
                        format!("cannot tell the type of `{}`", param.name.kind),
                    )
                    .primary(param.name.span.clone(), "nothing here says")
                    .help(format!("write it, as in `|{}: int|`", param.name.kind)),
                );
                ok = false;
                Type::Error
            }
        };
        let id = env.push_name(&param.name.kind, ty.clone(), false, param.name.span.clone());
        typed_params.push((id, ty));
    }

    // The body is a function of its own: `return` leaves it, and it is in
    // no loop.
    let outer_ret = std::mem::replace(&mut env.ret, expected_ret.clone());
    let outer_ret_span = env.ret_span.take();
    let outer_loops = std::mem::take(&mut env.loops);
    let outer_returns = std::mem::replace(
        &mut env.closure_returns,
        expected_ret.is_none().then(Vec::new),
    );
    let outer_async = std::mem::replace(&mut env.in_async, false);
    let mut body = match &expected_ret {
        Some(ret) => check_branch(env, body, ret),
        None => check_block(env, body, None),
    };
    let returns = std::mem::replace(&mut env.closure_returns, outer_returns).unwrap_or_default();
    env.ret = outer_ret;
    env.ret_span = outer_ret_span;
    env.loops = outer_loops;
    env.in_async = outer_async;
    env.drop_scope();

    // Without a type expected, the body and the `return`s decide.
    let ret = match expected_ret {
        Some(ret) => ret,
        None => {
            let mut ret = if body.ty == Type::Never {
                None
            } else {
                Some(body.ty.clone())
            };
            for (ty, at) in &returns {
                match &ret {
                    None => ret = Some(ty.clone()),
                    Some(found) if !compatible(ty, found) => {
                        env.error(mismatch(found, ty, at.clone()))
                    }
                    Some(_) => {}
                }
            }
            ret.unwrap_or(Type::Never)
        }
    };
    if !ok {
        return error_expr(span);
    }

    let captures = crate::analysis::captures::capture(&mut body, first_inner, is_move, &mut |_| {
        env.fresh_local()
    });
    for capture in &captures {
        let name = place_name(&env.names, &env.types, &capture.place);
        env.names.insert(capture.local, name);
    }
    let ty = Type::Fn(
        typed_params.iter().map(|(_, t)| t.clone()).collect(),
        Box::new(ret.clone()),
    );
    typed::Expr {
        kind: typed::ExprKind::Closure(Box::new(typed::Closure {
            params: typed_params,
            ret,
            body,
            captures,
        })),
        ty,
        span,
    }
}

/// Whether a type has a type argument in it that is not solved yet, which
/// `Solver::partial` leaves as a type parameter named `_`. The enclosing
/// generic function's own type parameters are real types in its body.
fn has_placeholder(ty: &Type) -> bool {
    let mut found = Vec::new();
    ty.type_params(&mut found);
    !found.is_empty() && placeholder_names(ty)
}

fn placeholder_names(ty: &Type) -> bool {
    match ty {
        Type::Param(param) => &*param.name == "_",
        Type::Tuple(items) | Type::Struct(_, items) | Type::Enum(_, items) => {
            items.iter().any(placeholder_names)
        }
        Type::Ref(inner, _) | Type::Vec(inner) | Type::Slice(inner, _) => placeholder_names(inner),
        Type::Fn(params, ret) => params.iter().any(placeholder_names) || placeholder_names(ret),
        _ => false,
    }
}

/// How a place of fields is written: `p.pos.x` or `t.0`.
fn place_name(
    names: &HashMap<typed::LocalId, String>,
    types: &typed::Types,
    place: &typed::Expr,
) -> String {
    match &place.kind {
        typed::ExprKind::Local(id) => names
            .get(id)
            .cloned()
            .unwrap_or_else(|| "value".to_string()),
        typed::ExprKind::Field(base, index) => {
            let field = match &base.ty {
                Type::Struct(named, _) => types.structs[named.id].fields[*index].name.clone(),
                _ => index.to_string(),
            };
            format!("{}.{}", place_name(names, types, base), field)
        }
        _ => "value".to_string(),
    }
}

/// `await f` in an `async fn`: the result of a `Future` or `JoinHandle`.
fn infer_await(env: &mut TcEnv, inner: &ast::Expr, span: Span) -> typed::Expr {
    let value = infer_expr(env, inner);
    if !env.in_async {
        env.error(
            Diagnostic::error("E0255", "`await` can only be used in an `async fn`")
                .primary(span.clone(), "not in an `async fn`")
                .help("make the function `async fn`"),
        );
        return error_expr(span);
    }
    match value.ty.clone() {
        Type::Future(result) | Type::Task(result) => typed::Expr {
            kind: typed::ExprKind::Await(Box::new(value)),
            ty: *result,
            span,
        },
        ty if ty.is_unknown() => base_or_error(value, span),
        ty => {
            env.error(
                Diagnostic::error("E0214", format!("cannot await `{}`", ty))
                    .primary(value.span.clone(), format!("this is `{}`", ty))
                    .note("only a `Future`, from calling an `async fn`, or a `JoinHandle` can be awaited"),
            );
            error_expr(span)
        }
    }
}

/// `spawn(f)`: the future `f`, started as a task of its own.
fn infer_spawn(env: &mut TcEnv, args: &[ast::Expr], span: Span) -> typed::Expr {
    let [future] = args else {
        env.error(
            Diagnostic::error(
                "E0206",
                format!("`spawn` takes 1 argument, but {} given", args.len()),
            )
            .primary(span.clone(), "in this call"),
        );
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    };
    let value = infer_expr(env, future);
    match value.ty.clone() {
        Type::Future(result) => typed::Expr {
            kind: typed::ExprKind::Spawn(Box::new(value)),
            ty: Type::Task(result),
            span,
        },
        ty if ty.is_unknown() => base_or_error(value, span),
        ty => {
            env.error(
                Diagnostic::error("E0214", format!("expected a `Future`, found `{}`", ty))
                    .primary(value.span.clone(), format!("this is `{}`", ty))
                    .note("`spawn` starts what calling an `async fn` gives"),
            );
            error_expr(span)
        }
    }
}

/// A named function as a value. A generic one's type arguments come from
/// the type expected, as nothing else says what they are.
fn fn_value(env: &mut TcEnv, id: FnId, expected: Option<&Type>, span: Span) -> typed::Expr {
    let sig = env.signatures[id.0].clone();
    env.report_private(&sig.full_name, &span);
    let ty = Type::Fn(sig.params.clone(), Box::new(sig.ret.clone()));
    if sig.generics.is_empty() {
        return typed::Expr {
            kind: typed::ExprKind::FnRef(id, Vec::new()),
            ty,
            span,
        };
    }
    let mut solver = Solver::new(sig.generics.len());
    if let Some(expected) = expected {
        solver.unify(&ty, expected);
    }
    if let Some(i) = solver.solved.iter().position(|t| t.is_none()) {
        env.error(
            Diagnostic::error(
                "E0234",
                format!(
                    "cannot tell what `{}` is in `{}`",
                    sig.generics[i], sig.full_name
                ),
            )
            .primary(span.clone(), "nothing here says")
            .help(format!(
                "give the value a type, as in `let f: {} = {};`",
                example_fn_type(&ty),
                sig.full_name
            )),
        );
        return error_expr(span);
    }
    let Some(type_args) = solver.finish(env, &sig.generics, &sig.full_name, &span) else {
        return error_expr(span);
    };
    if !meets_bounds(env, &sig, &type_args, &span) {
        return error_expr(span);
    }
    typed::Expr {
        kind: typed::ExprKind::FnRef(id, type_args.clone()),
        ty: ty.substitute(&type_args),
        span,
    }
}

/// A function type with `int` for each type parameter, for messages.
fn example_fn_type(ty: &Type) -> Type {
    let mut params = Vec::new();
    ty.type_params(&mut params);
    let count = params.iter().max().map_or(0, |m| m + 1);
    ty.substitute(&vec![Type::Int64; count])
}

/// A call of a function value: a variable, or any expression, of type
/// `fn(A) -> R`.
fn call_value(env: &mut TcEnv, callee: typed::Expr, args: &[ast::Expr], span: Span) -> typed::Expr {
    let Type::Fn(params, ret) = callee.ty.clone() else {
        if !callee.ty.is_unknown() {
            env.error(
                Diagnostic::error("E0205", format!("cannot call `{}`", callee.ty)).primary(
                    callee.span.clone(),
                    format!("this is `{}`, not a function", callee.ty),
                ),
            );
        }
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    };
    if args.len() != params.len() {
        env.error(
            Diagnostic::error(
                "E0206",
                format!(
                    "this function takes {}, but {} given",
                    count(params.len(), "argument"),
                    match args.len() {
                        1 => "1 was".to_string(),
                        n => format!("{} were", n),
                    }
                ),
            )
            .primary(span.clone(), "in this call")
            .secondary(callee.span.clone(), format!("this is `{}`", callee.ty)),
        );
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    }
    let checked: Vec<typed::Expr> = args
        .iter()
        .zip(&params)
        .map(|(a, ty)| check_expr(env, a, ty))
        .collect();
    let checked = reborrow_args(checked, &params);
    typed::Expr {
        kind: typed::ExprKind::CallValue(Box::new(callee), checked),
        ty: *ret,
        span,
    }
}

/// A path written with `::`, as `a::b::c`, if the expression is one.
fn path_of(expr: &ast::Expr) -> Option<String> {
    match &expr.kind {
        ExprKind::Identifier(name) => Some(name.clone()),
        ExprKind::FieldAccess(base, item) => Some(format!("{}::{}", path_of(base)?, item.kind)),
        _ => None,
    }
}

/// A path not called: a function or global in a module, or else `Type::item`.
fn path_value(
    env: &mut TcEnv,
    expr: &ast::Expr,
    base: &ast::Expr,
    item: &ast::Ident,
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let full = path_of(expr).expect("a path");
    if let Some(Some(id)) = env.function_named(&full) {
        return fn_value(env, id, expected, span);
    }
    if env.global_named(&full).is_some() {
        return infer_name(env, &full, span);
    }
    let type_name = ast::Ident::new(path_of(base).expect("a path"), base.span.clone());
    path_expr(env, &type_name, item, expected, span)
}

/// `Type::item` not called: a variant of an enum, or else a function or
/// method of the type as a value.
fn path_expr(
    env: &mut TcEnv,
    type_name: &ast::Ident,
    item: &ast::Ident,
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let ty = env.type_by_name(&type_name.kind);
    let is_variant = match &ty {
        Some(Type::Enum(named, _)) => env.types.enums[named.id]
            .variants
            .iter()
            .any(|v| v.name == item.kind),
        _ => false,
    };
    if !is_variant {
        match ty.as_ref().and_then(|t| env.method(t, &item.kind)) {
            Some(Some(id)) => return fn_value(env, id, expected, span),
            Some(None) => return error_expr(span),
            None => {}
        }
    }
    variant_expr(env, type_name, item, None, expected, span)
}

fn field_index(env: &TcEnv, ty: &Type, name: &str) -> Option<(usize, Type)> {
    let Type::Struct(named, _) = ty else {
        return None;
    };
    let index = env.types.structs[named.id]
        .fields
        .iter()
        .position(|f| f.name == name)?;
    Some((index, env.types.fields(ty)[index].clone()))
}

/// Whether a value of the type contains a function, which cannot be shown.
fn contains_fn(env: &TcEnv, ty: &Type) -> bool {
    env.types.any_part(ty, |t| {
        matches!(t, Type::Fn(..) | Type::Future(_) | Type::Task(_))
    })
}

/// Report a value that cannot be turned into text, as it holds a function.
/// `what` says what was tried, with `{}` for the type. True if reported.
fn reject_fn_text(env: &mut TcEnv, value: &typed::Expr, what: &str) -> bool {
    if !contains_fn(env, &value.ty) {
        return false;
    }
    env.error(
        Diagnostic::error("E0212", what.replace("{}", &format!("`{}`", value.ty))).primary(
            value.span.clone(),
            "a function or future cannot be shown as text",
        ),
    );
    true
}

/// Check an `if`, with each branch against `expected` if there is one.
fn check_if(env: &mut TcEnv, s: &ast::IfStmt, expected: Option<&Type>, span: Span) -> typed::Expr {
    let cond = check_expr(env, &s.cond, &Type::Bool);

    let (then_block, else_block) = match (&s.else_branch, expected) {
        (None, _) => {
            if let Some(expected) = expected.filter(|e| e.is_value()) {
                env.error(
                    mismatch(expected, &Type::Unit, span.clone())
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
            let then_block = check_other_branch(env, &s.then_branch, &other.ty.clone());
            (then_block, Some(other))
        }
        (Some(other), None) => {
            let then_block = check_block(env, &s.then_branch, None);
            let other = check_other_branch(env, other, &then_block.ty.clone());
            (then_block, Some(other))
        }
    };

    let ty = match &else_block {
        // Even if the branch diverges, the condition may be false.
        None => Type::Unit,
        Some(other) => join(&then_block.ty, &other.ty),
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

/// Check a `match`, with each arm's body against `expected` if there is one.
fn check_match(
    env: &mut TcEnv,
    value: &ast::Expr,
    arms: &[ast::MatchArm],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    // Matching a reference matches what it points to.
    let value = deref_all(infer_expr(env, value));
    let scrutinee = value.ty.clone();

    // With nothing expected, the first arm decides the type, unless it is
    // only literals: the same rule as for `if`. Check that arm first.
    let first = match expected {
        Some(_) => 0,
        None => arms
            .iter()
            .position(|a| !literal_block(&a.body))
            .unwrap_or(0),
    };
    let order = (first..arms.len()).chain(0..first);
    let mut reference: Option<Type> = expected.cloned();
    let mut checked: Vec<Option<(typed::Arm, bool)>> = vec![None; arms.len()];
    for i in order {
        let arm = &arms[i];
        env.push_scope();
        let pattern = check_pattern(env, &arm.pattern, &scrutinee);
        let guard = arm.guard.as_ref().map(|g| check_expr(env, g, &Type::Bool));
        let body = match (expected, &reference) {
            (Some(expected), _) => check_branch(env, &arm.body, expected),
            (None, Some(first)) => check_other_branch(env, &arm.body, first),
            (None, None) => check_block(env, &arm.body, None),
        };
        env.drop_scope();
        // A later arm decides the type if this one never finishes.
        if !matches!(&reference, Some(t) if !t.is_unknown()) {
            reference = Some(body.ty.clone());
        }
        let ok = pattern.is_some();
        let pattern = pattern.unwrap_or(typed::Pattern::Wildcard);
        checked[i] = Some((
            typed::Arm {
                pattern,
                guard,
                body,
            },
            ok,
        ));
    }
    let checked: Vec<(typed::Arm, bool)> = checked.into_iter().flatten().collect();

    let all_ok = checked.iter().all(|(_, ok)| *ok);
    let ast_arms = arms;
    let arms: Vec<typed::Arm> = checked.into_iter().map(|(arm, _)| arm).collect();
    // An error in the value's type was reported already. A syntax error may
    // have left out an arm, or made one match anything.
    if all_ok && !scrutinee.is_unknown() && !scrutinee.has_error() && !env.at_syntax_error(&span) {
        check_coverage(env, ast_arms, &arms, &scrutinee, &value.span);
    }

    let ty = arms
        .iter()
        .fold(Type::Never, |ty, arm| join(&ty, &arm.body.ty));
    // An error in an arm has been reported; a statement has no value anyway.
    let ty = match expected {
        Some(expected) if ty != Type::Never => expected.clone(),
        _ => ty,
    };
    typed::Expr {
        kind: typed::ExprKind::Match(Box::new(typed::Match {
            value,
            local: env.fresh_local(),
            arms,
        })),
        ty,
        span,
    }
}

/// Check a pattern against the type of the value it is matched with, and
/// declare its names. `None` if it has an error, which has been reported.
fn check_pattern(env: &mut TcEnv, pattern: &ast::Pattern, ty: &Type) -> Option<typed::Pattern> {
    use ast::PatternKind as P;
    let span = pattern.span.clone();
    // Literals are fine against a value that already had an error.
    let unknown = ty.is_unknown();
    match &pattern.kind {
        P::Wildcard | P::Error => Some(typed::Pattern::Wildcard),
        P::Path(ast::PathExpr::Single(name)) => {
            let id = env.push_name(&name.kind, ty.clone(), false, name.span.clone());
            Some(typed::Pattern::Bind(id))
        }
        P::Number(ast::Number::Float64(f)) => {
            env.error(
                Diagnostic::error("E0218", "a float cannot be a pattern")
                    .primary(span, "float pattern")
                    .note("floats are rarely exactly equal, and NaN equals nothing")
                    .help(format!("use a guard instead: `x if x == {:?} =>`", f)),
            );
            None
        }
        P::Number(n) => {
            let n = match n {
                ast::Number::Int32(n) => i64::from(*n),
                ast::Number::Int64(n) => *n,
                ast::Number::Float64(_) => unreachable!(),
            };
            if !(ty.is_int() || unknown) {
                env.error(mismatch(ty, &Type::Int64, span).note("the pattern is an integer"));
                return None;
            }
            if *ty == Type::Int32 && i32::try_from(n).is_err() {
                check_literal(env, n, ty, span);
                return None;
            }
            Some(typed::Pattern::Int(n))
        }
        P::Char(c) => {
            if !(*ty == Type::Char || unknown) {
                env.error(mismatch(ty, &Type::Char, span));
                return None;
            }
            Some(typed::Pattern::Int(i64::from(u32::from(*c))))
        }
        P::Bool(b) => {
            if !(*ty == Type::Bool || unknown) {
                env.error(mismatch(ty, &Type::Bool, span));
                return None;
            }
            Some(typed::Pattern::Bool(*b))
        }
        // `()` matches the only unit value.
        P::Tuple(items) if items.is_empty() => {
            if !(*ty == Type::Unit || unknown) {
                env.error(mismatch(ty, &Type::Unit, span));
                return None;
            }
            Some(typed::Pattern::Wildcard)
        }
        P::Tuple(items) => {
            let types = match ty {
                Type::Tuple(types) if types.len() == items.len() => types.clone(),
                _ if unknown => vec![ty.clone(); items.len()],
                _ => {
                    env.error(
                        Diagnostic::error(
                            "E0214",
                            format!(
                                "expected `{}`, found a tuple of {}",
                                ty,
                                count(items.len(), "item")
                            ),
                        )
                        .primary(span, "this pattern"),
                    );
                    return None;
                }
            };
            let checked: Vec<_> = items
                .iter()
                .zip(&types)
                .map(|(p, t)| check_pattern(env, p, t))
                .collect();
            checked
                .into_iter()
                .collect::<Option<Vec<_>>>()
                .map(typed::Pattern::Tuple)
        }
        P::Or(alternatives) => {
            if let Some(name) = alternatives
                .iter()
                .find(|a| matches!(a.kind, P::Path(ast::PathExpr::Single(_))))
            {
                env.unsupported("names in `|` patterns", name.span.clone());
                return None;
            }
            let checked: Vec<_> = alternatives
                .iter()
                .map(|a| check_pattern(env, a, ty))
                .collect();
            checked
                .into_iter()
                .collect::<Option<Vec<_>>>()
                .map(typed::Pattern::Or)
        }
        P::None => check_variant_pattern(env, ty, None, &[], span),
        P::Some(inner) => {
            check_variant_pattern(env, ty, None, std::slice::from_ref(&**inner), span)
        }
        P::Variant(path, items) => check_variant_pattern(env, ty, Some(path), items, span),
        P::Path(path) => check_variant_pattern(env, ty, Some(path), &[], span),
        P::String(text) => {
            if !(ty.is_text() || unknown) {
                env.error(mismatch(ty, &Type::BStr, span).note("the pattern is text"));
                return None;
            }
            Some(typed::Pattern::Str(text.clone()))
        }
        // Given the value if it is `Copy`, and a reference to it otherwise.
        P::Expr(test) => {
            let given = if env.is_copy(ty) {
                ty.clone()
            } else {
                Type::Ref(Box::new(ty.clone()), false)
            };
            let wanted = Type::Fn(vec![given], Box::new(Type::Bool));
            if !matches!(test.kind, ExprKind::Closure(..)) {
                env.error(
                    Diagnostic::error("E0214", "a pattern in parentheses must be a closure")
                        .primary(span, "not a closure")
                        .help("write a test as `(|x| x > 0 end)`"),
                );
                return None;
            }
            let test = check_expr(env, test, &wanted);
            if test.ty.is_unknown() {
                return None;
            }
            Some(typed::Pattern::Test(Box::new(test)))
        }
    }
}

/// `Shape::Circle(r)`, `Color::Red`, `Some(x)`, `None`, `Ok(v)` or `Err(e)`.
/// `path` is `None` for `None` and the `Some` of the AST's own variant.
fn check_variant_pattern(
    env: &mut TcEnv,
    ty: &Type,
    path: Option<&ast::PathExpr>,
    items: &[ast::Pattern],
    span: Span,
) -> Option<typed::Pattern> {
    let found = match path {
        None if items.is_empty() => Some((Type::option(Type::Error), 0)),
        None => Some((Type::option(Type::Error), 1)),
        Some(ast::PathExpr::Single(name)) => match name.kind.as_str() {
            "Some" => Some((Type::option(Type::Error), 1)),
            "Ok" => Some((Type::result(Type::Error, Type::Error), 0)),
            "Err" => Some((Type::result(Type::Error, Type::Error), 1)),
            // A lone name without parentheses is a binding, and never here.
            other => {
                env.error(
                    Diagnostic::error("E0203", format!("unknown variant `{}`", other))
                        .primary(name.span.clone(), "not `Some`, `Ok` or `Err`")
                        .help(format!(
                            "write an enum's variant with its enum: `Enum::{}(...)`",
                            other
                        )),
                );
                None
            }
        },
        Some(ast::PathExpr::Nested(base, variant)) => match &**base {
            ast::PathExpr::Single(enum_name) => resolve_variant(env, enum_name, variant),
            ast::PathExpr::Nested(..) => {
                env.unsupported("paths with more than one `::`", span.clone());
                None
            }
        },
    };
    // Check the inner patterns anyway, so that their names are declared.
    let Some((pattern_ty, variant)) = found else {
        items.iter().for_each(|p| {
            check_pattern(env, p, &Type::Error);
        });
        return None;
    };
    let (named, args) = match (ty, &pattern_ty) {
        (Type::Enum(named, args), Type::Enum(pattern_named, _)) if named == pattern_named => {
            (named.clone(), args.clone())
        }
        _ if ty.is_unknown() => match pattern_ty {
            Type::Enum(named, args) => (named, args),
            _ => unreachable!(),
        },
        _ => {
            let shown = match &pattern_ty {
                Type::Enum(named, args) if !args.is_empty() => {
                    format!("{}<{}>", named.name, vec!["_"; args.len()].join(", "))
                }
                other => other.to_string(),
            };
            env.error(
                Diagnostic::error("E0214", format!("expected `{}`, found `{}`", ty, shown))
                    .primary(span, "this pattern"),
            );
            items.iter().for_each(|p| {
                check_pattern(env, p, &Type::Error);
            });
            return None;
        }
    };
    let fields = env.types.variant_fields(&named, &args, variant);
    if fields.len() != items.len() {
        let def = &env.types.enums[named.id];
        let name = match named.id {
            typed::OPTION | typed::RESULT => def.variants[variant].name.clone(),
            _ => format!("{}::{}", def.name, def.variants[variant].name),
        };
        env.error(
            Diagnostic::error(
                "E0206",
                format!(
                    "`{}` has {}, but the pattern has {}",
                    name,
                    count(fields.len(), "field"),
                    items.len()
                ),
            )
            .primary(span, "this pattern"),
        );
        return None;
    }
    let checked: Vec<_> = items
        .iter()
        .zip(&fields)
        .map(|(p, t)| check_pattern(env, p, t))
        .collect();
    let items = checked.into_iter().collect::<Option<Vec<_>>>()?;
    Some(typed::Pattern::Variant(variant, items))
}

/// The enum type and variant index of `Enum::Variant`. Reports what is wrong
/// if there is no such variant.
fn resolve_variant(
    env: &mut TcEnv,
    enum_name: &ast::Ident,
    variant: &ast::Ident,
) -> Option<(Type, usize)> {
    let named = match env.type_by_name(&enum_name.kind).as_ref() {
        Some(Type::Enum(named, _)) => named.clone(),
        found => {
            match found {
                Some(Type::Error) => {}
                Some(_) => env.error(
                    Diagnostic::error("E0205", format!("`{}` is not an enum", enum_name.kind))
                        .primary(enum_name.span.clone(), "a struct")
                        .help(format!("build one with `{} <- (...)`", enum_name.kind)),
                ),
                None => env.error(
                    Diagnostic::error("E0203", format!("unknown enum `{}`", enum_name.kind))
                        .primary(enum_name.span.clone(), "not found"),
                ),
            }
            return None;
        }
    };
    let def = &env.types.enums[named.id];
    match def.variants.iter().position(|v| v.name == variant.kind) {
        // The generic form: `Maybe<T>`.
        Some(index) => Some((Type::Enum(named, type_params_of(def.params)), index)),
        None => {
            let names: Vec<String> = def
                .variants
                .iter()
                .map(|v| format!("`{}`", v.name))
                .collect();
            let error = Diagnostic::error(
                "E0222",
                format!("`{}` has no variant `{}`", def.name, variant.kind),
            )
            .primary(variant.span.clone(), "no such variant");
            env.error(match names.len() {
                0 => error.note(format!("`{}` has no variants", def.name)),
                _ => error.note(format!("its variants are {}", names.join(", "))),
            });
            None
        }
    }
}

// ---- Coverage ----
//
// Exhaustiveness and unreachable arms come from one question, as in Rust:
// is a pattern *useful* after some rows of patterns, that is, does it match a
// value none of them do? An arm is unreachable if its pattern is not useful
// after the arms above it, and a match is exhaustive if `_` is not useful
// after all of them. (Luc Maranget, "Warnings for pattern matching", 2007.)

/// A pattern reduced to what matters for coverage.
#[derive(Clone)]
enum Pat {
    Wild,
    Ctor(Ctor, Vec<Pat>),
    Or(Vec<Pat>),
}

/// What a value is built with: one of several for bools and enums, or the
/// only one there is for a tuple.
#[derive(Clone, PartialEq)]
enum Ctor {
    Int(i64),
    Bool(bool),
    Str(String),
    Variant(usize),
    Tuple,
}

fn to_pat(pattern: &typed::Pattern) -> Pat {
    match pattern {
        typed::Pattern::Wildcard | typed::Pattern::Bind(_) => Pat::Wild,
        typed::Pattern::Int(n) => Pat::Ctor(Ctor::Int(*n), Vec::new()),
        typed::Pattern::Bool(b) => Pat::Ctor(Ctor::Bool(*b), Vec::new()),
        typed::Pattern::Str(s) => Pat::Ctor(Ctor::Str(s.clone()), Vec::new()),
        // It may match anything; its arm covers nothing, as with a guard.
        typed::Pattern::Test(_) => Pat::Wild,
        typed::Pattern::Or(items) => Pat::Or(items.iter().map(to_pat).collect()),
        typed::Pattern::Tuple(items) => Pat::Ctor(Ctor::Tuple, items.iter().map(to_pat).collect()),
        typed::Pattern::Variant(v, items) => {
            Pat::Ctor(Ctor::Variant(*v), items.iter().map(to_pat).collect())
        }
    }
}

struct Coverage<'a> {
    types: &'a typed::Types,
}

impl Coverage<'_> {
    /// A value, one pattern per column, that `v` matches and no row does, or
    /// `None` if there is none.
    fn useful(&self, rows: &[Vec<Pat>], v: &[Pat], tys: &[Type]) -> Option<Vec<String>> {
        let Some((first, rest)) = v.split_first() else {
            return rows.is_empty().then(Vec::new);
        };
        let rows = expand_or(rows);
        match first {
            Pat::Or(items) => items.iter().find_map(|item| {
                let v: Vec<Pat> = std::iter::once(item.clone())
                    .chain(rest.iter().cloned())
                    .collect();
                self.useful(&rows, &v, tys)
            }),
            Pat::Ctor(ctor, items) => self.useful_ctor(&rows, ctor, items.clone(), rest, tys),
            Pat::Wild => {
                let used: Vec<Ctor> = rows
                    .iter()
                    .filter_map(|r| match &r[0] {
                        Pat::Ctor(c, _) => Some(c.clone()),
                        _ => None,
                    })
                    .collect();
                let all = self.ctors(&tys[0]);
                if let Some(all) = all
                    .as_ref()
                    .filter(|all| all.iter().all(|c| used.contains(c)))
                {
                    // Every constructor appears, so try each.
                    return all.iter().find_map(|ctor| {
                        let wild = vec![Pat::Wild; self.fields(&tys[0], ctor).len()];
                        self.useful_ctor(&rows, ctor, wild, rest, tys)
                    });
                }
                // Some constructor is missing: the rows with `_` first decide.
                let defaults: Vec<Vec<Pat>> = rows
                    .iter()
                    .filter(|r| matches!(r[0], Pat::Wild))
                    .map(|r| r[1..].to_vec())
                    .collect();
                let mut witness = self.useful(&defaults, rest, &tys[1..])?;
                let missing = match all {
                    Some(all) => {
                        let ctor = all
                            .into_iter()
                            .find(|c| !used.contains(c))
                            .unwrap_or(Ctor::Tuple);
                        let wild = vec!["_".to_string(); self.fields(&tys[0], &ctor).len()];
                        self.show(&tys[0], &ctor, wild)
                    }
                    None if tys[0].is_int() && !used.is_empty() => {
                        let n = (0..).find(|n| !used.contains(&Ctor::Int(*n))).unwrap_or(0);
                        n.to_string()
                    }
                    None => "_".to_string(),
                };
                witness.insert(0, missing);
                Some(witness)
            }
        }
    }

    /// Usefulness of `ctor(items)` followed by `rest`.
    fn useful_ctor(
        &self,
        rows: &[Vec<Pat>],
        ctor: &Ctor,
        items: Vec<Pat>,
        rest: &[Pat],
        tys: &[Type],
    ) -> Option<Vec<String>> {
        let ty = &tys[0];
        let fields = self.fields(ty, ctor);
        let rows = specialize(rows, ctor, fields.len());
        let v: Vec<Pat> = items.into_iter().chain(rest.iter().cloned()).collect();
        let inner_tys: Vec<Type> = fields
            .iter()
            .cloned()
            .chain(tys[1..].iter().cloned())
            .collect();
        let mut witness = self.useful(&rows, &v, &inner_tys)?;
        let inner: Vec<String> = witness.drain(..fields.len()).collect();
        witness.insert(0, self.show(ty, ctor, inner));
        Some(witness)
    }

    /// Every constructor of a type, if it has a fixed set.
    fn ctors(&self, ty: &Type) -> Option<Vec<Ctor>> {
        match ty {
            Type::Bool => Some(vec![Ctor::Bool(false), Ctor::Bool(true)]),
            Type::Tuple(_) => Some(vec![Ctor::Tuple]),
            Type::Enum(named, _) => Some(
                (0..self.types.enums[named.id].variants.len())
                    .map(Ctor::Variant)
                    .collect(),
            ),
            _ => None,
        }
    }

    fn fields(&self, ty: &Type, ctor: &Ctor) -> Vec<Type> {
        match (ty, ctor) {
            (Type::Tuple(items), Ctor::Tuple) => items.clone(),
            (Type::Enum(named, args), Ctor::Variant(v)) => {
                self.types.variant_fields(named, args, *v)
            }
            _ => Vec::new(),
        }
    }

    /// A value built with `ctor`, as Cobblr writes it.
    fn show(&self, ty: &Type, ctor: &Ctor, fields: Vec<String>) -> String {
        match ctor {
            Ctor::Int(n) if *ty == Type::Char => {
                format!("{:?}", char::from_u32(*n as u32).unwrap_or('?'))
            }
            Ctor::Int(n) => n.to_string(),
            Ctor::Bool(b) => b.to_string(),
            Ctor::Str(s) => format!("{:?}", s),
            Ctor::Tuple if fields.len() == 1 => format!("({},)", fields[0]),
            Ctor::Tuple => format!("({})", fields.join(", ")),
            Ctor::Variant(v) => {
                let Type::Enum(named, _) = ty else {
                    return "_".to_string();
                };
                let def = &self.types.enums[named.id];
                let name = &def.variants[*v].name;
                let name = if named.id == typed::OPTION || named.id == typed::RESULT {
                    name.clone()
                } else {
                    format!("{}::{}", def.name, name)
                };
                if fields.is_empty() {
                    name
                } else {
                    format!("{}({})", name, fields.join(", "))
                }
            }
        }
    }
}

/// Rows whose first pattern is an or-pattern become a row per alternative.
fn expand_or(rows: &[Vec<Pat>]) -> Vec<Vec<Pat>> {
    let mut out = Vec::new();
    for row in rows {
        match row.first() {
            Some(Pat::Or(items)) => {
                let split: Vec<Vec<Pat>> = items
                    .iter()
                    .map(|item| {
                        std::iter::once(item.clone())
                            .chain(row[1..].iter().cloned())
                            .collect()
                    })
                    .collect();
                out.extend(expand_or(&split));
            }
            _ => out.push(row.clone()),
        }
    }
    out
}

/// The rows that match a value built with `ctor`, with that first pattern
/// replaced by the patterns for its fields.
fn specialize(rows: &[Vec<Pat>], ctor: &Ctor, arity: usize) -> Vec<Vec<Pat>> {
    rows.iter()
        .filter_map(|row| {
            let fields = match &row[0] {
                Pat::Ctor(c, items) if c == ctor => items.clone(),
                Pat::Ctor(..) => return None,
                _ => vec![Pat::Wild; arity],
            };
            Some(fields.into_iter().chain(row[1..].iter().cloned()).collect())
        })
        .collect()
}

/// Every value must match an arm, and every pattern must be able to match
/// something the arms above it do not.
fn check_coverage(
    env: &mut TcEnv,
    ast_arms: &[ast::MatchArm],
    arms: &[typed::Arm],
    ty: &Type,
    value: &Span,
) {
    let coverage = Coverage { types: &env.types };
    let mut errors = Vec::new();
    let mut rows: Vec<Vec<Pat>> = Vec::new();
    for (ast_arm, arm) in ast_arms.iter().zip(arms) {
        // Each alternative of a top-level `|` on its own, to point at it.
        let alternatives: Vec<(Pat, Span)> = match (&arm.pattern, &ast_arm.pattern.kind) {
            (typed::Pattern::Or(items), ast::PatternKind::Or(ast_items)) => items
                .iter()
                .zip(ast_items)
                .map(|(p, a)| (to_pat(p), a.span.clone()))
                .collect(),
            _ => vec![(to_pat(&arm.pattern), ast_arm.pattern.span.clone())],
        };
        let mut seen = rows.clone();
        for (pat, span) in &alternatives {
            if coverage
                .useful(&seen, std::slice::from_ref(pat), std::slice::from_ref(ty))
                .is_none()
            {
                errors.push(
                    Diagnostic::error("E0220", "unreachable pattern")
                        .primary(span.clone(), "earlier patterns match everything this does")
                        .help("remove it, or move it before the arm that matches it"),
                );
            }
            seen.push(vec![pat.clone()]);
        }
        // An arm with a guard or a test may not match, so it covers nothing
        // for sure.
        if ast_arm.guard.is_none() && !has_test(&arm.pattern) {
            rows.extend(alternatives.into_iter().map(|(p, _)| vec![p]));
        }
    }
    if let Some(witness) = coverage.useful(&rows, &[Pat::Wild], std::slice::from_ref(ty)) {
        let missing = match witness[0].as_str() {
            "_" => "some values are".to_string(),
            w if ty.is_int() => format!("`{}` and others are", w),
            w => format!("`{}` is", w),
        };
        let mut error = Diagnostic::error("E0219", "`match` does not cover every value")
            .primary(value.clone(), format!("{} not matched", missing));
        if ast_arms.iter().any(|a| a.guard.is_some()) {
            error = error.note("arms with an `if` guard may not match, so they do not count");
        }
        if arms.iter().any(|a| has_test(&a.pattern)) {
            error = error.note("arms with a closure test may not match, so they do not count");
        }
        errors.push(error.help("add an arm for it, or `_ => ...` for the rest"));
    }
    env.errors.extend(errors);
}

fn has_test(pattern: &typed::Pattern) -> bool {
    let mut found = false;
    pattern.tests(&mut |_| found = true);
    found
}

/// Check the block of an `if` without an `else`.
fn check_if_only(env: &mut TcEnv, block: &ast::Block, expected: Option<&Type>) -> typed::Block {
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
fn check_other_branch(env: &mut TcEnv, block: &ast::Block, first: &Type) -> typed::Block {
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
    // Comparing looks through references: `r == 5` compares what r points to.
    let infer = |env: &mut TcEnv, e: &ast::Expr| {
        let found = deref_all(infer_expr(env, e));
        let rejected = match &found.ty {
            Type::Unit => true,
            Type::Bool => !op.is_equality(),
            _ => false,
        };
        if rejected {
            return reject_operand(env, found, &op.to_string());
        }
        found
    };
    let check = |env: &mut TcEnv, e: &ast::Expr, other: &Type| {
        // A variable or field has its own type, which may be a reference:
        // infer it, then look through it. Anything else is checked as usual,
        // so that, say, an `if` of literals takes the other side's type.
        let named = matches!(
            e.kind,
            ExprKind::Identifier(_)
                | ExprKind::DotAccess(..)
                | ExprKind::TupleIndex(..)
                | ExprKind::Deref(_)
        );
        // Text compares with text, `String` or `BStr`.
        if other.is_text() {
            let found = infer(env, e);
            if !(found.ty.is_text() || found.ty.is_unknown()) {
                env.error(
                    mismatch(other, &found.ty, e.span.clone())
                        .note("text can only be compared with text"),
                );
                return error_expr(e.span.clone());
            }
            return found;
        }
        if !named || !other.is_value() {
            return check_expr(env, e, other);
        }
        let found = infer(env, e);
        if !compatible(&found.ty, other) {
            let mut error = mismatch(other, &found.ty, e.span.clone());
            if found.ty.is_number() && other.is_number() {
                error = error.help(format!("convert it with `as {}`", other));
            }
            env.error(error);
            return error_expr(e.span.clone());
        }
        found
    };
    let (l, r) = if only_literals(l) && !only_literals(r) {
        let r = infer(env, r);
        (check(env, l, &r.ty.clone()), r)
    } else {
        let l = infer(env, l);
        let r = check(env, r, &l.ty.clone());
        (l, r)
    };
    // Tuples, structs and enums are checked once, for the two together.
    // Text may be a `String` on one side and a `BStr` on the other.
    let ty = if l.ty.is_text() && r.ty.is_text() {
        l.ty.clone()
    } else {
        join(&l.ty, &r.ty)
    };
    let generic = matches!(ty, Type::Param(_));
    let function = contains_fn(env, &ty);
    if (ty.is_aggregate() || generic || function) && !(op.is_equality() && env.is_eq(&ty)) {
        let mut error =
            Diagnostic::error("E0224", format!("cannot compare `{}` with `{}`", ty, op))
                .primary(l.span.clone(), format!("this is `{}`", ty));
        error = match &ty {
            _ if function => error.note("functions cannot be compared"),
            _ if !op.is_equality() => error.note(
                "only `==` and `!=` work on tuples, structs, enums, `Vec`s and type parameters",
            ),
            Type::Struct(named, _) | Type::Enum(named, _) => error.help(format!(
                "add `#derive(PartialEq)` before `{}`'s declaration",
                named.name
            )),
            Type::Param(param) => error.note(format!(
                "`{}` could be any type, and not all can be compared",
                param.name
            )),
            _ => error.note("every part must be comparable"),
        };
        env.error(error);
        return error_expr(span);
    }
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
    let check = |env: &mut TcEnv, e: &ast::Expr, other: &Type| {
        if other.is_value() {
            check_expr(env, e, other)
        } else {
            infer(env, e)
        }
    };
    if only_literals(l) && !only_literals(r) {
        let r = infer(env, r);
        (check(env, l, &r.ty.clone()), r)
    } else {
        let l = infer(env, l);
        let r = check(env, r, &l.ty.clone());
        (l, r)
    }
}

/// The type of something that is one of two types, which should be the same.
fn join(a: &Type, b: &Type) -> Type {
    match (a, b) {
        (Type::Never, other) | (other, Type::Never) => other.clone(),
        (a, b) if a == b => a.clone(),
        _ => Type::Error,
    }
}

/// Whether a value of one type can be used as the other: the same type, or
/// one involving an error already reported or a value never produced.
fn compatible(found: &Type, expected: &Type) -> bool {
    match (found, expected) {
        _ if found.is_unknown() || expected.is_unknown() => true,
        (Type::Tuple(a), Type::Tuple(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(a, b)| compatible(a, b))
        }
        (Type::Enum(a, x), Type::Enum(b, y)) => {
            a == b && x.len() == y.len() && x.iter().zip(y).all(|(a, b)| compatible(a, b))
        }
        _ => found == expected,
    }
}

fn infer_operand(env: &mut TcEnv, expr: &ast::Expr, op: &str) -> typed::Expr {
    let found = infer_expr(env, expr);
    require_number(env, found, op)
}

/// Check an operand against the other one's type, when that is known.
fn check_operand(env: &mut TcEnv, expr: &ast::Expr, other: &Type, op: &str) -> typed::Expr {
    if other.is_number() {
        check_expr(env, expr, other)
    } else {
        infer_operand(env, expr, op)
    }
}

fn require_number(env: &mut TcEnv, found: typed::Expr, op: &str) -> typed::Expr {
    if !found.ty.is_number() && !found.ty.is_unknown() {
        return reject_operand(env, found, op);
    }
    found
}

fn reject_operand(env: &mut TcEnv, found: typed::Expr, op: &str) -> typed::Expr {
    let mut error = Diagnostic::error("E0212", format!("cannot use `{}` on `{}`", op, found.ty))
        .primary(found.span.clone(), format!("this is `{}`", found.ty));
    if let Type::Ref(..) = found.ty {
        error = error.help("use the value it points to: `*r`");
    }
    env.error(error);
    error_expr(found.span)
}

fn infer_call(
    env: &mut TcEnv,
    callee: &ast::Expr,
    args: &[ast::Expr],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    // `Shape::Circle(r)` builds a variant; `Rect::new(1, 2)` calls an
    // associated function.
    // `geometry::area(1)` calls a function in a module.
    if let ExprKind::FieldAccess(base, item) = &callee.kind {
        if let (Some(full), Some(type_path)) = (path_of(callee), path_of(base)) {
            if let Some(Some(id)) = env.function_named(&full) {
                return call_fn(env, id, Vec::new(), args, expected, span);
            }
            let type_name = ast::Ident::new(type_path, base.span.clone());
            return infer_path_call(env, &type_name, item, args, expected, span);
        }
    }
    if let ExprKind::DotAccess(receiver, method) = &callee.kind {
        return infer_method_call(env, receiver, method, args, expected, span);
    }
    let ExprKind::Identifier(name) = &callee.kind else {
        if let ExprKind::FieldAccess(..) = &callee.kind {
            env.unsupported("paths with more than one `::`", callee.span.clone());
            return error_expr(span);
        }
        // Any other expression whose value is a function, such as `add(1)(2)`.
        let value = infer_expr(env, callee);
        return call_value(env, value, args, span);
    };

    if let Some(local) = env.lookup(name) {
        if matches!(local.ty, Type::Fn(..)) {
            let value = infer_name(env, name, callee.span.clone());
            return call_value(env, value, args, span);
        }
        if local.ty != Type::Error {
            env.error(
                Diagnostic::error("E0205", format!("`{}` is not a function", name))
                    .primary(callee.span.clone(), format!("this is `{}`", local.ty)),
            );
        }
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    }

    let id = match env.function_named(name) {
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
        None if name == "spawn" => return infer_spawn(env, args, span),
        // The standard library's own way to wait for the runtime.
        None if name == "suspend"
            && env.in_async
            && (env.module == "std" || env.module.starts_with("std::")) =>
        {
            return typed::Expr {
                kind: typed::ExprKind::Suspend,
                ty: Type::Unit,
                span,
            };
        }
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

    call_fn(env, id, Vec::new(), args, expected, span)
}

/// Call a function with arguments already checked, such as a method's
/// receiver, followed by the rest. `expected` is the type the call's value
/// should have, if known, which can tell a generic function's type arguments.
fn call_fn(
    env: &mut TcEnv,
    id: FnId,
    mut checked: Vec<typed::Expr>,
    args: &[ast::Expr],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let sig = env.signatures[id.0].clone();
    env.report_private(&sig.full_name, &span);
    let given = checked.len() + args.len();
    if given != sig.params.len() {
        // A method's receiver is not counted, as it is not written in the parentheses.
        let hidden = checked.len();
        let mut error = Diagnostic::error(
            "E0206",
            format!(
                "`{}` takes {}, but {} given",
                sig.full_name,
                count(sig.params.len() - hidden, "argument"),
                match given - hidden {
                    1 => "1 was".to_string(),
                    n => format!("{} were", n),
                }
            ),
        )
        .primary(span.clone(), "in this call");
        if !sig.prelude {
            error = error.secondary(sig.name.span.clone(), "defined here");
        }
        if sig.curried {
            error = error.help(format!(
                "`{}` is curried: give its groups one at a time, as in `f(a)(b)`",
                sig.name.kind
            ));
        }
        env.error(error);
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return error_expr(span);
    }

    if sig.generics.is_empty() {
        let rest = &sig.params[checked.len()..];
        checked.extend(args.iter().zip(rest).map(|(a, ty)| check_expr(env, a, ty)));
        let checked = reborrow_args(checked, &sig.params);
        return typed::Expr {
            kind: typed::ExprKind::Call(id, Vec::new(), checked),
            ty: sig.ret,
            span,
        };
    }

    // Work out the type arguments from the expected type and the arguments.
    let mut solver = Solver::new(sig.generics.len());
    if let Some(expected) = expected {
        solver.unify(&sig.ret, expected);
    }
    for (arg, param) in checked.iter().zip(&sig.params) {
        solver.unify(param, &arg.ty);
    }
    let rest: Vec<(&ast::Expr, &Type)> = args.iter().zip(&sig.params[checked.len()..]).collect();
    let values = solve_args(env, &mut solver, &rest);
    checked.extend(values);
    let Some(type_args) = solver.finish(env, &sig.generics, &sig.full_name, &span) else {
        return error_expr(span);
    };
    if !meets_bounds(env, &sig, &type_args, &span) {
        return error_expr(span);
    }
    // A channel's values may go to another task, which may outlive any
    // borrow.
    if sig.full_name == "std::sync::channel"
        && type_args.iter().any(|t| env.types.may_borrow(t, true))
    {
        env.error(
            Diagnostic::error(
                "E0257",
                format!(
                    "a channel cannot carry `{}`, which may hold a borrow",
                    type_args[0]
                ),
            )
            .primary(span.clone(), "in this channel")
            .help("send owned values, such as `String` rather than `BStr`"),
        );
        return error_expr(span);
    }
    let checked = reborrow_args(checked, &sig.params);
    typed::Expr {
        kind: typed::ExprKind::Call(id, type_args.clone(), checked),
        ty: sig.ret.substitute(&type_args),
        span,
    }
}

/// Whether each type argument meets its parameter's bounds; reports the
/// first that does not.
fn meets_bounds(env: &mut TcEnv, sig: &Signature, type_args: &[Type], span: &Span) -> bool {
    for ((arg, bounds), name) in type_args.iter().zip(&sig.bounds).zip(&sig.generics) {
        let Some(missing) = env.missing_bound(arg, bounds) else {
            continue;
        };
        let derived = missing == "Copy" || missing == "PartialEq" || missing == "Clone";
        let mut error = Diagnostic::error(
            "E0236",
            format!("`{}` does not implement `{}`", arg, missing),
        )
        .primary(
            span.clone(),
            format!("needed for `{}` in `{}`", name, sig.full_name),
        );
        error = match arg {
            Type::Struct(named, _) | Type::Enum(named, _)
                if derived && named.id >= 2 || matches!(arg, Type::Struct(..)) && derived =>
            {
                error.help(format!(
                    "add `#derive({})` before `{}`'s declaration",
                    missing, named.name
                ))
            }
            Type::Param(param) => {
                error.help(format!("add the bound `{}: {}`", param.name, missing))
            }
            _ if !derived => error.help(format!("add `impl {} for {} {{ ... }}`", missing, arg)),
            _ => error,
        };
        env.error(error);
        return false;
    }
    true
}

/// A `&mut` reference variable passed where a `&mut` parameter is declared
/// is lent, as `&mut *r`, rather than moved: `r` can be used again once the
/// call returns. Moving it would leave it unusable, as a `&mut` cannot be
/// copied.
fn reborrow_args(args: Vec<typed::Expr>, params: &[Type]) -> Vec<typed::Expr> {
    args.into_iter()
        .enumerate()
        .map(|(i, arg)| match params.get(i) {
            Some(Type::Ref(_, true))
                if matches!(arg.ty, Type::Ref(_, true)) && is_typed_place(&arg) =>
            {
                let span = arg.span.clone();
                let ty = arg.ty.clone();
                let Type::Ref(pointee, _) = &ty else {
                    unreachable!()
                };
                let target = deref(arg, (**pointee).clone());
                typed::Expr {
                    kind: typed::ExprKind::AddressOf(Box::new(target), true),
                    ty,
                    span,
                }
            }
            // A `&mut` slice too, as `&mut *s`.
            Some(Type::Slice(_, true))
                if matches!(arg.ty, Type::Slice(_, true)) && is_typed_place(&arg) =>
            {
                reslice(arg, true)
            }
            _ => arg,
        })
        .collect()
}

/// Whether a checked expression is a place: a variable, or a field, item or
/// referent of one.
fn is_typed_place(e: &typed::Expr) -> bool {
    match &e.kind {
        typed::ExprKind::Local(_) => true,
        typed::ExprKind::Field(base, _)
        | typed::ExprKind::Index(base, _)
        | typed::ExprKind::Deref(base) => is_typed_place(base),
        _ => false,
    }
}

/// Check values against types that may hold type parameters, solving them
/// as it goes. Values that are not just literals go first, as they tell
/// their own types; then the literals, against what is solved, so that
/// `max(1, x)` with an `i32` x makes the 1 an `i32`. The values are returned
/// in their own order.
fn solve_args(
    env: &mut TcEnv,
    solver: &mut Solver,
    args: &[(&ast::Expr, &Type)],
) -> Vec<typed::Expr> {
    let mut values: Vec<Option<typed::Expr>> = vec![None; args.len()];
    // Three rounds: values that tell their own types, then literals, then
    // values whose type only comes from around them, like `None`.
    let round = |arg: &ast::Expr| match () {
        // Last, so that the other arguments tell its parameters' types.
        _ if matches!(arg.kind, ExprKind::Closure(..)) => 2,
        _ if !only_literals(arg) => 0,
        _ if needs_context(arg) => 2,
        _ => 1,
    };
    for current in 0..3 {
        for (i, (arg, param)) in args.iter().enumerate() {
            if round(arg) != current {
                continue;
            }
            let value = match solver.apply(param) {
                Some(ty) => check_expr(env, arg, &ty),
                // A closure takes what is solved of its type, and its result
                // may solve the rest: `apply(|x| x * 2 end, 3)`.
                None if matches!(arg.kind, ExprKind::Closure(..)) => {
                    let ExprKind::Closure(params, body, is_move) = &arg.kind else {
                        unreachable!()
                    };
                    let partial = solver.partial(param);
                    let value = check_closure(
                        env,
                        params,
                        body,
                        *is_move,
                        Some(&partial),
                        arg.span.clone(),
                    );
                    if !solver.unify(param, &value.ty) {
                        env.error(mismatch(&partial, &value.ty, arg.span.clone()));
                    }
                    value
                }
                None => {
                    let value = infer_expr(env, arg);
                    if !solver.unify(param, &value.ty) {
                        let shown = solver.show(param);
                        env.error(
                            Diagnostic::error(
                                "E0214",
                                format!("expected `{}`, found `{}`", shown, value.ty),
                            )
                            .primary(arg.span.clone(), format!("this is `{}`", value.ty)),
                        );
                    }
                    value
                }
            };
            values[i] = Some(value);
        }
    }
    values.into_iter().flatten().collect()
}

/// Works out the type parameters of a generic function, struct or enum from
/// the types around a use of it.
struct Solver {
    solved: Vec<Option<Type>>,
}

impl Solver {
    fn new(params: usize) -> Self {
        Solver {
            solved: vec![None; params],
        }
    }

    /// Match a type with parameters against an actual type, solving the
    /// parameters it shows. False if the two cannot match.
    fn unify(&mut self, pattern: &Type, actual: &Type) -> bool {
        match (pattern, actual) {
            (_, actual) if actual.is_unknown() => true,
            (Type::Param(param), actual) => match &self.solved[param.id] {
                Some(found) => compatible(actual, found),
                None => {
                    self.solved[param.id] = Some(actual.clone());
                    true
                }
            },
            (Type::Tuple(a), Type::Tuple(b)) => {
                a.len() == b.len() && a.iter().zip(b).all(|(a, b)| self.unify(a, b))
            }
            (Type::Struct(a, x), Type::Struct(b, y)) | (Type::Enum(a, x), Type::Enum(b, y)) => {
                a == b && x.len() == y.len() && x.iter().zip(y).all(|(a, b)| self.unify(a, b))
            }
            (Type::Ref(a, m), Type::Ref(b, n)) => m == n && self.unify(a, b),
            (Type::Vec(a), Type::Vec(b)) => self.unify(a, b),
            (Type::Slice(a, m), Type::Slice(b, n)) => m == n && self.unify(a, b),
            (Type::Fn(a, x), Type::Fn(b, y)) => {
                a.len() == b.len()
                    && a.iter().zip(b).all(|(a, b)| self.unify(a, b))
                    && self.unify(x, y)
            }
            (pattern, actual) => compatible(actual, pattern),
        }
    }

    /// The type with its parameters filled in, if they all are solved.
    fn apply(&self, pattern: &Type) -> Option<Type> {
        let args: Option<Vec<Type>> = self.solved.iter().cloned().collect();
        match args {
            Some(args) => Some(pattern.substitute(&args)),
            None if !mentions_params(pattern) => Some(pattern.clone()),
            None => {
                // Fill in what is solved, if that is all it needs.
                let partial: Vec<Type> = self
                    .solved
                    .iter()
                    .map(|t| t.clone().unwrap_or(Type::Error))
                    .collect();
                let applied = pattern.substitute(&partial);
                (!applied.has_error()).then_some(applied)
            }
        }
    }

    /// The type with what is solved filled in, and the rest left as type
    /// parameters.
    fn partial(&self, pattern: &Type) -> Type {
        let partial: Vec<Type> = self
            .solved
            .iter()
            .enumerate()
            .map(|(i, t)| t.clone().unwrap_or(Type::param(i, "_")))
            .collect();
        pattern.substitute(&partial)
    }

    /// The type as far as it is known, with `_` for the rest, for messages.
    fn show(&self, pattern: &Type) -> String {
        let partial: Vec<Type> = self
            .solved
            .iter()
            .map(|t| t.clone().unwrap_or(Type::param(0, "_")))
            .collect();
        pattern.substitute(&partial).to_string()
    }

    /// The type arguments, or `None` if one could not be worked out, which
    /// is reported.
    fn finish(
        self,
        env: &mut TcEnv,
        names: &[String],
        what: &str,
        span: &Span,
    ) -> Option<Vec<Type>> {
        if let Some(i) = self.solved.iter().position(|t| t.is_none()) {
            env.error(
                Diagnostic::error(
                    "E0234",
                    format!("cannot tell what `{}` is in `{}`", names[i], what),
                )
                .primary(span.clone(), "nothing here says")
                .help("give the value a type, as in `let x: Pair<int> = ...`"),
            );
            return None;
        }
        Some(self.solved.into_iter().flatten().collect())
    }
}

/// Whether a type has type parameters in it.
fn mentions_params(ty: &Type) -> bool {
    match ty {
        Type::Param(_) => true,
        Type::Tuple(items) | Type::Struct(_, items) | Type::Enum(_, items) => {
            items.iter().any(mentions_params)
        }
        Type::Ref(inner, _) | Type::Vec(inner) | Type::Slice(inner, _) => mentions_params(inner),
        Type::Fn(params, ret) => params.iter().any(mentions_params) || mentions_params(ret),
        _ => false,
    }
}

/// `Type::item(args)`: a variant of an enum, or else an associated function
/// or method of the type, with any `self` passed as the first argument.
fn infer_path_call(
    env: &mut TcEnv,
    type_name: &ast::Ident,
    item: &ast::Ident,
    args: &[ast::Expr],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    // `Vec::new()`, an empty `Vec` of the type expected.
    if type_name.kind == "Vec" && item.kind == "new" && env.type_by_name("Vec").is_none() {
        if !args.is_empty() {
            env.error(
                Diagnostic::error(
                    "E0206",
                    format!("`Vec::new` takes no arguments, but {} given", args.len()),
                )
                .primary(span.clone(), "in this call"),
            );
            return error_expr(span);
        }
        return match expected {
            Some(ty @ Type::Vec(_)) => typed::Expr {
                kind: typed::ExprKind::VecLit(Vec::new()),
                ty: ty.clone(),
                span,
            },
            Some(Type::Error) => error_expr(span),
            _ => {
                env.error(
                    Diagnostic::error("E0234", "cannot tell what the items of this `Vec` are")
                        .primary(span.clone(), "an empty `Vec`")
                        .help("give it a type, as in `let v: Vec<int> = Vec::new();`"),
                );
                error_expr(span)
            }
        };
    }
    if type_name.kind == "String" && item.kind == "new" {
        if !args.is_empty() {
            env.error(
                Diagnostic::error(
                    "E0206",
                    format!("`String::new` takes no arguments, but {} given", args.len()),
                )
                .primary(span.clone(), "in this call"),
            );
            return error_expr(span);
        }
        return typed::Expr {
            kind: typed::ExprKind::Concat(Vec::new()),
            ty: Type::String,
            span,
        };
    }
    let ty = env.type_by_name(&type_name.kind);
    let is_variant = match &ty {
        Some(Type::Enum(named, _)) => env.types.enums[named.id]
            .variants
            .iter()
            .any(|v| v.name == item.kind),
        _ => false,
    };
    let method = ty.as_ref().and_then(|t| env.method(t, &item.kind));
    match (ty, method) {
        (Some(_), Some(Some(id))) if !is_variant => {
            call_fn(env, id, Vec::new(), args, expected, span)
        }
        // Declared with an error, which has been reported.
        (Some(_), Some(None)) if !is_variant => {
            args.iter().for_each(|a| {
                infer_expr(env, a);
            });
            error_expr(span)
        }
        (Some(Type::Struct(..)), None) => {
            env.error(
                Diagnostic::error(
                    "E0222",
                    format!("`{}` has no function `{}`", type_name.kind, item.kind),
                )
                .primary(item.span.clone(), "not found")
                .help(format!(
                    "add it in an `impl {} {{ ... }}` block",
                    type_name.kind
                )),
            );
            args.iter().for_each(|a| {
                infer_expr(env, a);
            });
            error_expr(span)
        }
        _ => variant_expr(env, type_name, item, Some(args), expected, span),
    }
}

/// `receiver.method(args)`. The receiver is borrowed for a method taking
/// `&self` or `&mut self`, and looked through if it is already a reference.
fn infer_method_call(
    env: &mut TcEnv,
    receiver: &ast::Expr,
    method: &ast::Ident,
    args: &[ast::Expr],
    expected: Option<&Type>,
    span: Span,
) -> typed::Expr {
    let give_up = |env: &mut TcEnv, span: Span| {
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        error_expr(span)
    };
    // A place, so that it can be borrowed where it is, with its mutability.
    let place = if is_place(receiver) {
        let Some(place) = check_place(env, receiver) else {
            return give_up(env, span);
        };
        Some(place)
    } else {
        None
    };
    let value = match &place {
        Some(place) => place.expr.clone(),
        None => infer_expr(env, receiver),
    };
    if value.ty.is_unknown() {
        return give_up(env, span);
    }
    let (reference, target_ty) = match &value.ty {
        Type::Ref(inner, mutable) => (Some(*mutable), (**inner).clone()),
        other => (None, other.clone()),
    };

    // The method: the type's own, a trait's through a type parameter's
    // bounds, or a trait's through an impl for the type.
    let found = match env.method(&target_ty, &method.kind) {
        Some(Some(id)) => Method::Fn(id),
        Some(None) => return give_up(env, span),
        None => find_trait_method(env, &target_ty, &method.kind),
    };
    if matches!(found, Method::Missing) {
        if let Some(result) = builtin_method(
            env,
            receiver,
            place.as_ref(),
            &value,
            &target_ty,
            method,
            args,
            span.clone(),
        ) {
            return result;
        }
    }
    let (mode, name) = match &found {
        Method::Fn(id) => {
            let sig = &env.signatures[id.0];
            (sig.receiver, sig.full_name.clone())
        }
        Method::Trait(trait_id, index) => {
            let def = &env.types.traits[*trait_id];
            let m = &def.methods[*index];
            let mode = m.has_self.then(|| match &m.params[0] {
                Type::Ref(_, false) => ParamMode::Ref,
                Type::Ref(_, true) => ParamMode::MutRef,
                _ => ParamMode::Value,
            });
            (mode, format!("{}::{}", def.name, m.name))
        }
        Method::Ambiguous(traits) => {
            env.error(
                Diagnostic::error(
                    "E0222",
                    format!("`{}` is a method of more than one trait", method.kind),
                )
                .primary(method.span.clone(), "which one is meant is not clear")
                .note(format!(
                    "`{}` implements {}, which all have it",
                    target_ty,
                    traits.join(", ")
                )),
            );
            return give_up(env, span);
        }
        // A field holding a function, with no method of its name, is called.
        Method::Missing
            if field_index(env, &target_ty, &method.kind)
                .is_some_and(|(_, t)| matches!(t, Type::Fn(..))) =>
        {
            let (index, ty) = field_index(env, &target_ty, &method.kind).expect("checked above");
            let field = typed::Expr {
                kind: typed::ExprKind::Field(Box::new(deref_all(value)), index),
                ty,
                span: receiver.span.start..method.span.end,
            };
            return call_value(env, field, args, span);
        }
        Method::Missing => {
            let mut error = Diagnostic::error(
                "E0222",
                format!("`{}` has no method `{}`", target_ty, method.kind),
            )
            .primary(method.span.clone(), "not found");
            let is_field = matches!(&target_ty, Type::Struct(named, _)
                if env.types.structs[named.id].fields.iter().any(|f| f.name == method.kind));
            if is_field {
                error = error.note(format!("`{}` is a field, not a method", method.kind));
            } else if let Type::Param(param) = &target_ty {
                error = error.help(format!(
                    "a bound such as `{}: SomeTrait` gives it the trait's methods",
                    param.name
                ));
            }
            env.error(error);
            return give_up(env, span);
        }
    };
    let Some(mode) = mode else {
        env.error(
            Diagnostic::error("E0222", format!("`{}` has no `self`", name))
                .primary(method.span.clone(), "not a method")
                .help(format!("call it as `{}(...)`", name)),
        );
        return give_up(env, span);
    };
    let sig_name = name;

    let value_span = value.span.clone();
    let self_arg = match (mode, reference) {
        // A reference of the right kind is passed as it is.
        (ParamMode::Ref, Some(_)) | (ParamMode::MutRef, Some(true)) => value,
        (ParamMode::MutRef, Some(false)) => {
            env.error(
                Diagnostic::error("E0216", format!("`{}` needs `&mut self`", sig_name))
                    .primary(receiver.span.clone(), "this is a `&` reference")
                    .help("make it a `&mut` reference"),
            );
            return give_up(env, span);
        }
        (ParamMode::Value, Some(_)) => deref(value, target_ty.clone()),
        (ParamMode::Value, None) => value,
        (ParamMode::Ref | ParamMode::MutRef, None) => {
            let mutable = mode == ParamMode::MutRef;
            if let Some(place) = place.as_ref().filter(|_| mutable) {
                require_writable(env, place, receiver, "borrow");
            }
            typed::Expr {
                kind: typed::ExprKind::AddressOf(Box::new(value), mutable),
                ty: Type::Ref(Box::new(target_ty.clone()), mutable),
                span: value_span,
            }
        }
    };
    let (trait_id, index) = match found {
        Method::Fn(id) => return call_fn(env, id, vec![self_arg], args, expected, span),
        Method::Trait(trait_id, index) => (trait_id, index),
        Method::Ambiguous(_) | Method::Missing => unreachable!("handled above"),
    };

    // A trait's method on a type parameter: its types, with `Self` as the
    // parameter. Monomorphization picks the impl once the type is known.
    let wanted = env.types.traits[trait_id].methods[index].clone();
    let this = [target_ty.clone()];
    let params: Vec<Type> = wanted.params[1..]
        .iter()
        .map(|t| t.substitute(&this))
        .collect();
    if args.len() != params.len() {
        env.error(
            Diagnostic::error(
                "E0206",
                format!(
                    "`{}` takes {}, but {} given",
                    sig_name,
                    count(params.len(), "argument"),
                    args.len()
                ),
            )
            .primary(span.clone(), "in this call"),
        );
        return give_up(env, span);
    }
    let mut values = vec![self_arg];
    values.extend(args.iter().zip(&params).map(|(a, t)| check_expr(env, a, t)));
    let values = reborrow_args(values, &wanted.params);
    typed::Expr {
        kind: typed::ExprKind::TraitCall(trait_id, index, target_ty, values),
        ty: wanted.ret.substitute(&this),
        span,
    }
}

/// The methods that come with the language, for a receiver with no method of
/// that name of its own: `clone` and `to_string` on any type, `len` on text,
/// `into` on a `BStr`, and `push_str` on a `String`. `None` if `method` is
/// none of these, so that it is reported as missing.
#[allow(clippy::too_many_arguments)]
fn builtin_method(
    env: &mut TcEnv,
    receiver: &ast::Expr,
    place: Option<&Place>,
    value: &typed::Expr,
    ty: &Type,
    method: &ast::Ident,
    args: &[ast::Expr],
    span: Span,
) -> Option<typed::Expr> {
    let name = method.kind.as_str();
    if let Type::Vec(item) | Type::Slice(item, _) = ty {
        if let Some(result) = vec_method(
            env,
            receiver,
            place,
            value,
            item,
            method,
            args,
            span.clone(),
        ) {
            return Some(result);
        }
    }
    // The methods of text in the prelude, given the text as a `BStr`.
    if ty.is_text() {
        if let Some(Some(id)) = env
            .functions
            .get(&format!("{}{}", PRELUDE_TEXT, name))
            .copied()
        {
            let text = deref_all(value.clone());
            let text = if text.ty == Type::String {
                view(text)
            } else {
                text
            };
            return Some(call_fn(env, id, vec![text], args, None, span));
        }
    }
    if matches!(name, "chars" | "bytes") && ty.is_text() {
        env.error(
            Diagnostic::error(
                "E0301",
                format!("`{}()` can only be used in a `for` loop, for now", name),
            )
            .primary(span.clone(), "not what a `for` loop goes through")
            .help(format!("write `for c in s.{}() {{ ... }}`", name)),
        );
        return Some(error_expr(span));
    }
    let wanted = match (name, ty) {
        ("clone" | "to_string", _) | ("len", Type::String | Type::BStr) | ("into", Type::BStr) => 0,
        ("push_str", Type::String) => 1,
        _ => return None,
    };
    if args.len() != wanted {
        env.error(
            Diagnostic::error(
                "E0206",
                format!(
                    "`{}` takes {}, but {} given",
                    name,
                    count(wanted, "argument"),
                    args.len()
                ),
            )
            .primary(span.clone(), "in this call"),
        );
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return Some(error_expr(span));
    }
    // The receiver is only looked at, through any references.
    let value = deref_all(value.clone());
    let expr = |kind, ty| typed::Expr {
        kind,
        ty,
        span: span.clone(),
    };
    Some(match name {
        "clone" => {
            if !env.is_clone(ty) {
                let mut error =
                    Diagnostic::error("E0236", format!("`{}` does not implement `Clone`", ty))
                        .primary(method.span.clone(), "cannot be cloned");
                error = match ty {
                    Type::Struct(named, _) | Type::Enum(named, _) => error.help(format!(
                        "add `#derive(Clone)` before `{}`'s declaration",
                        named.name
                    )),
                    Type::Param(param) => {
                        error.help(format!("add the bound `{}: Clone`", param.name))
                    }
                    _ => error,
                };
                env.error(error);
                return Some(error_expr(span));
            }
            expr(typed::ExprKind::Clone(Box::new(value)), ty.clone())
        }
        "to_string" | "into" => {
            if reject_fn_text(env, &value, "cannot convert {} to text") {
                return Some(error_expr(span));
            }
            if *ty == Type::Unit {
                env.error(
                    Diagnostic::error("E0212", "cannot convert `()` to text")
                        .primary(span.clone(), "has no value"),
                );
                return Some(error_expr(span));
            }
            expr(typed::ExprKind::Concat(vec![value]), Type::String)
        }
        "len" => expr(typed::ExprKind::Len(Box::new(value)), Type::Int64),
        _ => {
            // `push_str` changes the `String`: through a `&mut` reference,
            // or in a place that can change.
            match (&value.kind, place) {
                (typed::ExprKind::Deref(r), _) if matches!(r.ty, Type::Ref(_, false)) => {
                    env.error(
                        Diagnostic::error("E0216", "`push_str` needs a `&mut String`")
                            .primary(receiver.span.clone(), "this is a `&` reference")
                            .help("make it a `&mut` reference"),
                    );
                    return Some(error_expr(span));
                }
                (typed::ExprKind::Deref(_), _) => {}
                (_, Some(place)) => require_writable(env, place, receiver, "borrow"),
                _ => {}
            }
            // A `BStr`, so that `&s` is a view the borrow checker follows.
            let text = check_expr(env, &args[0], &Type::BStr);
            if matches!(text.kind, typed::ExprKind::Error) {
                return Some(error_expr(span));
            }
            expr(
                typed::ExprKind::Append(Box::new(value), Box::new(text)),
                Type::Unit,
            )
        }
    })
}

/// The methods of `Vec<item>`, or `None` if `method` is not one of them.
#[allow(clippy::too_many_arguments)]
fn vec_method(
    env: &mut TcEnv,
    receiver: &ast::Expr,
    place: Option<&Place>,
    value: &typed::Expr,
    item: &Type,
    method: &ast::Ident,
    args: &[ast::Expr],
    span: Span,
) -> Option<typed::Expr> {
    use typed::VecOp;
    // The methods taking closures are the prelude's functions, given the
    // items as a slice.
    if let Some(Some(id)) = env
        .functions
        .get(&format!("{}{}", PRELUDE_VEC, method.kind))
        .copied()
    {
        let value = deref_all(value.clone());
        let items = match &value.ty {
            Type::Vec(_) => slice_of(value, false),
            _ => reslice(value, false),
        };
        return Some(call_fn(env, id, vec![items], args, None, span));
    }
    let (op, params, ret) = match method.kind.as_str() {
        "push" => (VecOp::Push, vec![item.clone()], Type::Unit),
        "pop" => (VecOp::Pop, vec![], Type::option(item.clone())),
        "len" => (VecOp::Len, vec![], Type::Int64),
        "is_empty" => (VecOp::IsEmpty, vec![], Type::Bool),
        "insert" => (VecOp::Insert, vec![Type::Int64, item.clone()], Type::Unit),
        "remove" => (VecOp::Remove, vec![Type::Int64], item.clone()),
        "contains" => (VecOp::Contains, vec![item.clone()], Type::Bool),
        "clear" => (VecOp::Clear, vec![], Type::Unit),
        "first" => (
            VecOp::First,
            vec![],
            Type::option(Type::Ref(Box::new(item.clone()), false)),
        ),
        "last" => (
            VecOp::Last,
            vec![],
            Type::option(Type::Ref(Box::new(item.clone()), false)),
        ),
        "reverse" => (VecOp::Reverse, vec![], Type::Unit),
        "split_at_mut" => {
            let half = Type::Slice(Box::new(item.clone()), true);
            (
                VecOp::SplitAtMut,
                vec![Type::Int64],
                Type::Tuple(vec![half.clone(), half]),
            )
        }
        _ => return None,
    };
    let name = &method.kind;
    if args.len() != params.len() {
        env.error(
            Diagnostic::error(
                "E0206",
                format!(
                    "`{}` takes {}, but {} given",
                    name,
                    count(params.len(), "argument"),
                    args.len()
                ),
            )
            .primary(span.clone(), "in this call"),
        );
        args.iter().for_each(|a| {
            infer_expr(env, a);
        });
        return Some(error_expr(span));
    }
    let value = deref_all(value.clone());
    if op.resizes() && matches!(value.ty, Type::Slice(..)) {
        env.error(
            Diagnostic::error("E0222", format!("a slice has no method `{}`", name))
                .primary(method.span.clone(), "a slice cannot change its length")
                .help("call it on the `Vec` itself"),
        );
        return Some(error_expr(span));
    }
    if op.changes() {
        match (&value.kind, place) {
            // A `&mut` slice can change its items, wherever it is.
            _ if matches!(value.ty, Type::Slice(_, true)) => {}
            _ if matches!(value.ty, Type::Slice(_, false)) => {
                env.error(
                    Diagnostic::error("E0216", format!("`{}` needs a `&mut` slice", name))
                        .primary(receiver.span.clone(), format!("this is `{}`", value.ty))
                        .help("make it a `&mut` slice"),
                );
                return Some(error_expr(span));
            }
            (typed::ExprKind::Deref(r), _) if matches!(r.ty, Type::Ref(_, false)) => {
                env.error(
                    Diagnostic::error("E0216", format!("`{}` needs a `&mut Vec`", name))
                        .primary(receiver.span.clone(), "this is a `&` reference")
                        .help("make it a `&mut` reference"),
                );
                return Some(error_expr(span));
            }
            (typed::ExprKind::Deref(_), _) => {}
            (_, Some(place)) => require_writable(env, place, receiver, "borrow"),
            _ => {}
        }
    }
    let mut values = vec![value];
    for (arg, param) in args.iter().zip(&params) {
        // `contains` only looks at its argument, through any reference.
        // `None` and literals take the items' type.
        let checked = if op == VecOp::Contains && !needs_context(arg) && !only_literals(arg) {
            let found = deref_all(infer_expr(env, arg));
            if !compatible(&found.ty, param) {
                env.error(mismatch(param, &found.ty, found.span.clone()));
                return Some(error_expr(span));
            }
            found
        } else {
            check_expr(env, arg, param)
        };
        values.push(checked);
    }
    if op == VecOp::Contains && !env.is_eq(item) && !item.has_error() {
        env.error(
            Diagnostic::error("E0224", format!("cannot compare `{}` with `==`", item))
                .primary(method.span.clone(), "`contains` compares each item")
                .note("its items must be comparable"),
        );
        return Some(error_expr(span));
    }

    Some(typed::Expr {
        kind: typed::ExprKind::VecOp(op, values),
        ty: ret,
        span,
    })
}

/// Where a method call goes.
enum Method {
    /// A function: the type's own method, or an impl's for the type.
    Fn(FnId),
    /// A trait's method, by index, on a type parameter bounded by the trait.
    Trait(usize, usize),
    /// Several traits the type has give it a method of that name.
    Ambiguous(Vec<String>),
    Missing,
}

/// A trait method of a type: through a type parameter's bounds, or through
/// the impls for it.
fn find_trait_method(env: &TcEnv, ty: &Type, name: &str) -> Method {
    let index_in = |trait_id: usize| {
        env.types.traits[trait_id]
            .methods
            .iter()
            .position(|m| m.name == name)
    };
    let mut found: Vec<(usize, Method)> = Vec::new();
    if let Type::Param(param) = ty {
        let bounds = env
            .type_params
            .get(param.id)
            .map(|(_, _, b)| b.traits.clone())
            .unwrap_or_default();
        for trait_id in bounds {
            if let Some(index) = index_in(trait_id) {
                found.push((trait_id, Method::Trait(trait_id, index)));
            }
        }
    } else {
        for imp in &env.types.impls {
            let Some(index) = index_in(imp.trait_id) else {
                continue;
            };
            if env.find_impl(imp.trait_id, ty).is_some() {
                let mut solved = vec![None; imp.generics.len()];
                if imp.target.matches(ty, &mut solved) {
                    found.push((imp.trait_id, Method::Fn(imp.methods[index])));
                }
            }
        }
    }
    match found.len() {
        0 => Method::Missing,
        1 => found.pop().map(|(_, m)| m).unwrap_or(Method::Missing),
        _ => Method::Ambiguous(
            found
                .iter()
                .map(|(t, _)| format!("`{}`", env.types.traits[*t].name))
                .collect(),
        ),
    }
}

/// `x |> f(a, b)` is `f(a, b, x)`, and `x |> f` is `f(x)`.
fn infer_pipe(env: &mut TcEnv, value: &ast::Expr, target: &ast::Expr, span: Span) -> typed::Expr {
    // `x |> |n| n * 2 end`: the closure's parameter has the value's type.
    if let ExprKind::Closure(params, body, is_move) = &target.kind {
        let value = infer_expr(env, value);
        let expected = Type::Fn(vec![value.ty.clone()], Box::new(Type::param(0, "_")));
        let closure = check_closure(
            env,
            params,
            body,
            *is_move,
            Some(&expected),
            target.span.clone(),
        );
        let Type::Fn(param_types, ret) = closure.ty.clone() else {
            return error_expr(span);
        };
        if !compatible(&value.ty, &param_types[0]) {
            env.error(mismatch(&param_types[0], &value.ty, value.span.clone()));
            return error_expr(span);
        }
        let args = reborrow_args(vec![value], &param_types);
        return typed::Expr {
            kind: typed::ExprKind::CallValue(Box::new(closure), args),
            ty: *ret,
            span,
        };
    }
    // `x |> add(3)`, where `add(3)` already has all its arguments and gives
    // a function, as a curried function does: that function is called.
    if let ExprKind::Call(callee, args) = &target.kind {
        if let ExprKind::Identifier(name) = &callee.kind {
            let named = env
                .lookup(name)
                .is_none()
                .then(|| env.function_named(name).flatten())
                .flatten();
            if let Some(id) = named {
                let sig = &env.signatures[id.0];
                if sig.params.len() == args.len() && matches!(sig.ret, Type::Fn(..)) {
                    let function = infer_call(env, callee, args, None, target.span.clone());
                    let call = call_value(env, function, std::slice::from_ref(value), span);
                    return evaluate_last_first(env, call);
                }
            }
        }
    }
    let (callee, mut args) = match &target.kind {
        ExprKind::Call(callee, args) => ((**callee).clone(), args.clone()),
        ExprKind::Identifier(_) => (target.clone(), vec![]),
        _ => {
            infer_expr(env, value);
            env.error(
                Diagnostic::error(
                    "E0217",
                    "the right side of `|>` must be a function or a call",
                )
                .primary(target.span.clone(), "not a function")
                .help("write `x |> f` or `x |> f(a)`, which call `f(x)` and `f(a, x)`"),
            );
            return error_expr(span);
        }
    };
    args.push(value.clone());
    // Checking it as a call gives the value its parameter's type, so that a
    // literal can be an i32.
    let call = infer_call(env, &callee, &args, None, span);
    evaluate_last_first(env, call)
}

/// The piped value is written first, so evaluate it first, before the other
/// arguments: move it into a `let` around the call.
fn evaluate_last_first(env: &mut TcEnv, mut call: typed::Expr) -> typed::Expr {
    let last = match &mut call.kind {
        typed::ExprKind::Call(_, _, args) if args.len() > 1 => args.last_mut(),
        typed::ExprKind::CallValue(_, args) if !args.is_empty() => args.last_mut(),
        typed::ExprKind::Print(parts, _) => parts
            .iter_mut()
            .filter_map(|p| match p {
                PrintPart::Value(e) => Some(e),
                PrintPart::Text(_) => None,
            })
            .last(),
        _ => None,
    };
    let Some(last) = last else {
        return call;
    };
    let local = env.fresh_local();
    let name = typed::Expr {
        kind: typed::ExprKind::Local(local),
        ty: last.ty.clone(),
        span: last.span.clone(),
    };
    let value = std::mem::replace(last, name);
    let (ty, span) = match value.ty {
        Type::Never => (Type::Never, call.span.clone()),
        _ => (call.ty.clone(), call.span.clone()),
    };
    typed::Expr {
        kind: typed::ExprKind::Let(local, Box::new(value), Box::new(call)),
        ty,
        span,
    }
}

fn is_print(name: &str) -> bool {
    matches!(name, "print" | "println" | "eprint" | "eprintln")
}

fn infer_print(env: &mut TcEnv, name: &str, args: &[ast::Expr], span: Span) -> typed::Expr {
    let newline = name.ends_with("ln");
    let Some((format, values)) = args.split_first() else {
        if newline {
            return print_expr(
                vec![PrintPart::Text("\n".to_string())],
                name.starts_with('e'),
                span,
            );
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
            let value = deref_all(infer_expr(env, v));
            if value.ty == Type::Unit {
                env.error(
                    Diagnostic::error("E0212", "cannot print `()`")
                        .primary(value.span.clone(), "has no value"),
                );
            }
            if reject_fn_text(env, &value, "cannot print {}") {
                return error_expr(value.span);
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
    print_expr(parts, name.starts_with('e'), span)
}

fn print_expr(parts: Vec<PrintPart>, stderr: bool, span: Span) -> typed::Expr {
    typed::Expr {
        kind: typed::ExprKind::Print(parts, stderr),
        ty: Type::Unit,
        span,
    }
}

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

/// The value of a float literal, which may have a minus sign.
fn float_literal(expr: &ast::Expr) -> Option<f64> {
    match &expr.kind {
        ExprKind::Number(ast::Number::Float64(f)) => Some(*f),
        ExprKind::Neg(inner) => match &inner.kind {
            ExprKind::Number(ast::Number::Float64(f)) => Some(-f),
            _ => None,
        },
        _ => None,
    }
}

fn float_expr(value: f64, ty: &Type, span: Span) -> typed::Expr {
    let value = match ty {
        Type::Float32 => f64::from(value as f32),
        _ => value,
    };
    typed::Expr {
        kind: typed::ExprKind::Float(value),
        ty: ty.clone(),
        span,
    }
}

fn check_literal(env: &mut TcEnv, value: i64, ty: &Type, span: Span) -> typed::Expr {
    if *ty == Type::Int32 && i32::try_from(value).is_err() {
        env.error(
            Diagnostic::error("E0213", format!("`{}` does not fit in `i32`", value))
                .primary(span.clone(), "out of range")
                .note(format!("`i32` holds {} to {}", i32::MIN, i32::MAX)),
        );
        return error_expr(span);
    }
    typed::Expr {
        kind: typed::ExprKind::Int(value),
        ty: ty.clone(),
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
        ExprKind::And(l, r) => Some((BinaryOp::BitAnd, l, r)),
        ExprKind::Or(l, r) => Some((BinaryOp::BitOr, l, r)),
        ExprKind::Xor(l, r) => Some((BinaryOp::BitXor, l, r)),
        ExprKind::Shl(l, r) => Some((BinaryOp::Shl, l, r)),
        ExprKind::Shr(l, r) => Some((BinaryOp::Shr, l, r)),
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

/// Whether nothing in an expression fixes its type, so that it should take
/// the type of what it is compared or combined with.
fn only_literals(expr: &ast::Expr) -> bool {
    if let Some((_, l, r)) = arithmetic(expr) {
        return only_literals(l) && only_literals(r);
    }
    match &expr.kind {
        ExprKind::Neg(inner) | ExprKind::Not(inner) => only_literals(inner),
        // Their types come from where they are used, as for literals.
        ExprKind::Variant(name, payload) => match payload {
            Some(inner) if name == "Some" => only_literals(inner),
            _ => true,
        },
        ExprKind::If(s) => {
            literal_block(&s.then_branch) && s.else_branch.as_ref().is_some_and(literal_block)
        }
        _ => literal(expr).is_some() || float_literal(expr).is_some(),
    }
}

fn literal_block(block: &ast::Block) -> bool {
    block
        .kind
        .implicit_return
        .as_ref()
        .is_some_and(only_literals)
}

fn not(inner: typed::Expr, span: Span) -> typed::Expr {
    typed::Expr {
        ty: inner.ty.clone(),
        kind: typed::ExprKind::Not(Box::new(inner)),
        span,
    }
}

/// Report an operand of `!`, unless it is already an error or never reached.
fn require_bool_or_int(env: &mut TcEnv, found: typed::Expr, op: &str) -> typed::Expr {
    match found.ty {
        Type::Error | Type::Never => found,
        _ => reject_operand(env, found, op),
    }
}

fn neg(inner: typed::Expr, span: Span) -> typed::Expr {
    typed::Expr {
        ty: inner.ty.clone(),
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

fn mismatch(expected: &Type, found: &Type, span: Span) -> Diagnostic {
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
        DeclKind::Struct(..) | DeclKind::Derived(..) => "structs",
        DeclKind::Enum(..) => "enums",
        DeclKind::Trait(..) => "traits",
        DeclKind::Impl(..) | DeclKind::ImplTrait(..) => "`impl` blocks",
        DeclKind::Let(..) | DeclKind::LetMut(..) => "global variables",
        DeclKind::Import(..) => "imports",
        DeclKind::Module(..) => "modules",
        DeclKind::Pub(..) => "`pub`",
        DeclKind::Extern(..) => "`extern` functions",
        DeclKind::Function(..) | DeclKind::AsyncFunction(..) => "functions",
    }
}

fn named(id: usize, name: &str) -> typed::Named {
    typed::Named {
        id,
        name: name.into(),
    }
}

/// The types standing for a list of type parameters: `T` is parameter 0.
fn type_params(generics: &[ast::GenericParam]) -> Vec<Type> {
    generics
        .iter()
        .enumerate()
        .map(|(i, g)| Type::param(i, &g.name.kind))
        .collect()
}

/// What a type's methods are recorded under: its name, whatever its type
/// arguments. Only structs and enums have methods.
fn method_key(ty: &Type) -> Option<String> {
    match ty {
        Type::Struct(named, _) | Type::Enum(named, _) => Some(named.name.to_string()),
        _ => None,
    }
}

/// The names of a generic struct's or enum's type parameters, for messages.
fn generic_names(type_names: &HashMap<String, Type>, name: &str) -> Vec<String> {
    match type_names.get(name) {
        Some(Type::Struct(_, args) | Type::Enum(_, args)) => {
            args.iter().map(|t| t.to_string()).collect()
        }
        _ => Vec::new(),
    }
}

/// Stand-ins for a generic type's own parameters, numbered from 0. Names
/// are not needed where only the numbers are matched.
fn type_params_of(count: usize) -> Vec<Type> {
    (0..count).map(|i| Type::param(i, "T")).collect()
}

/// Whether a value's type can only come from where it is used: `None`,
/// `Ok(..)` or `Err(..)`, which do not show the whole of theirs.
fn needs_context(expr: &ast::Expr) -> bool {
    matches!(&expr.kind, ExprKind::Variant(name, _) if name != "Some")
}

/// A type parameter in scope: its name, the type standing for it, and its bounds.
type TypeParam = (String, Type, typed::Bounds);

/// Whether two impl targets could be the same type: a type parameter in
/// either could be anything.
fn could_overlap(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::Param(_), _) | (_, Type::Param(_)) => true,
        (Type::Tuple(x), Type::Tuple(y)) => {
            x.len() == y.len() && x.iter().zip(y).all(|(a, b)| could_overlap(a, b))
        }
        (Type::Struct(n, x), Type::Struct(m, y)) | (Type::Enum(n, x), Type::Enum(m, y)) => {
            n == m && x.iter().zip(y).all(|(a, b)| could_overlap(a, b))
        }
        (Type::Ref(x, p), Type::Ref(y, q)) => p == q && could_overlap(x, y),
        _ => a == b,
    }
}
