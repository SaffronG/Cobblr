//! Monomorphization: a copy of each generic function for each set of type
//! arguments it is called with, as Rust and C++ do. Codegen then only sees
//! concrete types, and lays each copy out for its own.
//!
//! Starting from `main`, each function reached is copied with its type
//! parameters replaced, and each call in it is pointed at the copy it needs.
//! Functions never reached are left out.

use crate::diagnostics::{Diagnostic, Span};
use crate::typed::{
    Block, Expr, ExprKind, FnId, ForSource, Function, PrintPart, Program, Stmt, Type, Types,
};
use std::collections::{HashMap, VecDeque};

/// A generic function calling itself with ever larger types, such as
/// `f<T>` calling `f<(T, T)>`, would need copies without end.
const MAX_DEPTH: usize = 32;

pub fn instantiate(program: Program) -> Result<Program, Vec<Diagnostic>> {
    let mut mono = Mono {
        source: &program.functions,
        types: &program.types,
        instances: HashMap::new(),
        functions: Vec::new(),
        queue: VecDeque::new(),
        errors: Vec::new(),
    };
    let main = mono.instance(program.main.0, Vec::new(), &Span::default());
    while let Some((original, args, id)) = mono.queue.pop_front() {
        let function = mono.copy(original, &args);
        mono.functions[id] = Some(function);
        if !mono.errors.is_empty() {
            return Err(mono.errors);
        }
    }
    Ok(Program {
        functions: mono.functions.into_iter().flatten().collect(),
        main: FnId(main),
        types: program.types,
        globals: program.globals,
    })
}

struct Mono<'a> {
    source: &'a [Function],
    types: &'a Types,
    /// The copy made for each function and type arguments.
    instances: HashMap<(usize, Vec<Type>), usize>,
    functions: Vec<Option<Function>>,
    /// Copies to make: the function, its type arguments, and the copy's index.
    queue: VecDeque<(usize, Vec<Type>, usize)>,
    errors: Vec<Diagnostic>,
}

impl Mono<'_> {
    /// The index of the copy of a function for these type arguments, which
    /// is queued to be made if it is new.
    fn instance(&mut self, original: usize, args: Vec<Type>, at: &Span) -> usize {
        if let Some(&id) = self.instances.get(&(original, args.clone())) {
            return id;
        }
        if args.iter().any(|t| depth(t) > MAX_DEPTH) {
            if self.errors.is_empty() {
                self.errors.push(
                    Diagnostic::error(
                        "E0235",
                        format!("the calls to `{}` here would never end", self.source[original].name),
                    )
                    .primary(at.clone(), "each call needs a larger type than the last")
                    .note("a generic function cannot call itself with a type built from its own"),
                );
            }
            return 0;
        }
        let id = self.functions.len();
        self.functions.push(None);
        self.instances.insert((original, args.clone()), id);
        self.queue.push_back((original, args, id));
        id
    }

    /// The method of the impl of a trait for a type, and the impl's type
    /// arguments. The type checker made sure that there is one.
    fn find_impl(&self, trait_id: usize, method: usize, ty: &Type) -> (FnId, Vec<Type>) {
        for imp in self.types.impls.iter().filter(|i| i.trait_id == trait_id) {
            let mut solved = vec![None; imp.generics.len()];
            if imp.target.matches(ty, &mut solved) {
                return (imp.methods[method], solved.into_iter().flatten().collect());
            }
        }
        unreachable!("the type checker found an impl of the trait for `{}`", ty)
    }

    fn copy(&mut self, original: usize, args: &[Type]) -> Function {
        let mut function = self.source[original].clone();
        if !args.is_empty() {
            let shown: Vec<String> = args.iter().map(|t| t.to_string()).collect();
            function.name = format!("{}<{}>", function.name, shown.join(", "));
        }
        for (_, ty) in &mut function.params {
            *ty = ty.substitute(args);
        }
        function.ret = function.ret.substitute(args);
        self.block(&mut function.body, args);
        function
    }

    fn block(&mut self, block: &mut Block, args: &[Type]) {
        for stmt in &mut block.stmts {
            self.stmt(stmt, args);
        }
        if let Some(value) = &mut block.value {
            self.expr(value, args);
        }
        block.ty = block.ty.substitute(args);
    }

    fn stmt(&mut self, stmt: &mut Stmt, args: &[Type]) {
        match stmt {
            Stmt::Let { ty, value, .. } => {
                *ty = ty.substitute(args);
                self.expr(value, args);
            }
            Stmt::LetPattern { value, .. } | Stmt::Expr(value) => self.expr(value, args),
            Stmt::Assign(target, value) => {
                self.expr(target, args);
                self.expr(value, args);
            }
            Stmt::Return(value) => {
                if let Some(value) = value {
                    self.expr(value, args);
                }
            }
            Stmt::While(cond, body) => {
                self.expr(cond, args);
                self.block(body, args);
            }
            Stmt::Loop(body) => self.block(body, args),
            Stmt::For(f) => {
                f.ty = f.ty.substitute(args);
                match &mut f.source {
                    ForSource::Range { start, end, .. } => {
                        self.expr(start, args);
                        self.expr(end, args);
                    }
                    ForSource::Items(e)
                    | ForSource::ItemRefs(e, _)
                    | ForSource::SliceItems(e)
                    | ForSource::Chars(e)
                    | ForSource::Bytes(e) => {
                        self.expr(e, args)
                    }
                }
                self.block(&mut f.body, args);
            }
            Stmt::Break | Stmt::Continue => {}
        }
    }

    /// Replace the type parameters in an expression, and point its calls at
    /// the copies they need.
    fn expr(&mut self, e: &mut Expr, args: &[Type]) {
        e.ty = e.ty.substitute(args);
        match &mut e.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Unit
            | ExprKind::Local(_)
            | ExprKind::Str(_)
            | ExprKind::Global(_)
            | ExprKind::Error => {}
            ExprKind::Concat(parts) => {
                for part in parts {
                    self.expr(part, args);
                }
            }
            ExprKind::Append(l, r) => {
                self.expr(l, args);
                self.expr(r, args);
            }
            ExprKind::View(inner) | ExprKind::Clone(inner) | ExprKind::Len(inner) => self.expr(inner, args),
            ExprKind::Index(l, r) => {
                self.expr(l, args);
                self.expr(r, args);
            }
            ExprKind::Slice(text, start, end, _) => {
                self.expr(text, args);
                self.expr(start, args);
                if let Some(end) = end {
                    self.expr(end, args);
                }
            }
            ExprKind::VecLit(items) | ExprKind::VecOp(_, items) => {
                for item in items {
                    self.expr(item, args);
                }
            }
            ExprKind::Neg(inner)
            | ExprKind::Not(inner)
            | ExprKind::Cast(inner)
            | ExprKind::Field(inner, _)
            | ExprKind::AddressOf(inner, _)
            | ExprKind::Deref(inner) => self.expr(inner, args),
            ExprKind::Binary(_, l, r)
            | ExprKind::Compare(_, l, r)
            | ExprKind::And(l, r)
            | ExprKind::Or(l, r)
            | ExprKind::Let(_, l, r) => {
                self.expr(l, args);
                self.expr(r, args);
            }
            // The impl for the type it is called for, now that the type is known.
            ExprKind::TraitCall(trait_id, method, self_ty, values) => {
                let self_ty = self_ty.substitute(args);
                let (function, impl_args) = self.find_impl(*trait_id, *method, &self_ty);
                let id = self.instance(function.0, impl_args, &e.span);
                for value in values.iter_mut() {
                    self.expr(value, args);
                }
                e.kind = ExprKind::Call(FnId(id), Vec::new(), std::mem::take(values));
            }
            ExprKind::Call(id, type_args, values) => {
                let type_args: Vec<Type> = std::mem::take(type_args)
                    .iter()
                    .map(|t| t.substitute(args))
                    .collect();
                *id = FnId(self.instance(id.0, type_args, &e.span));
                for value in values {
                    self.expr(value, args);
                }
            }
            ExprKind::FnRef(id, type_args) => {
                let type_args: Vec<Type> = std::mem::take(type_args)
                    .iter()
                    .map(|t| t.substitute(args))
                    .collect();
                *id = FnId(self.instance(id.0, type_args, &e.span));
            }
            ExprKind::CallValue(callee, values) => {
                self.expr(callee, args);
                for value in values {
                    self.expr(value, args);
                }
            }
            ExprKind::Block(b) => self.block(b, args),
            ExprKind::Await(inner) | ExprKind::Spawn(inner) => self.expr(inner, args),
            ExprKind::Suspend => {}
            ExprKind::Closure(c) => {
                for (_, ty) in &mut c.params {
                    *ty = ty.substitute(args);
                }
                c.ret = c.ret.substitute(args);
                for capture in &mut c.captures {
                    self.expr(&mut capture.place, args);
                }
                self.block(&mut c.body, args);
            }
            ExprKind::Tuple(items) | ExprKind::Struct(items) | ExprKind::Variant(_, items) => {
                for item in items {
                    self.expr(item, args);
                }
            }
            ExprKind::If(s) => {
                self.expr(&mut s.cond, args);
                self.block(&mut s.then_block, args);
                if let Some(other) = &mut s.else_block {
                    self.block(other, args);
                }
            }
            ExprKind::Match(m) => {
                self.expr(&mut m.value, args);
                for arm in &mut m.arms {
                    arm.pattern.tests_mut(&mut |test| self.expr(test, args));
                    if let Some(guard) = &mut arm.guard {
                        self.expr(guard, args);
                    }
                    self.block(&mut arm.body, args);
                }
            }
            ExprKind::Print(parts, _) => {
                for part in parts {
                    if let PrintPart::Value(value) = part {
                        self.expr(value, args);
                    }
                }
            }
        }
    }
}

/// How deeply types are nested in a type.
fn depth(ty: &Type) -> usize {
    match ty {
        Type::Tuple(items) | Type::Struct(_, items) | Type::Enum(_, items) => {
            1 + items.iter().map(depth).max().unwrap_or(0)
        }
        Type::Ref(inner, _) | Type::Vec(inner) | Type::Slice(inner, _) => 1 + depth(inner),
        Type::Fn(params, ret) => 1 + params.iter().map(depth).max().unwrap_or(0).max(depth(ret)),
        Type::Future(inner) | Type::Task(inner) => 1 + depth(inner),
        _ => 0,
    }
}
