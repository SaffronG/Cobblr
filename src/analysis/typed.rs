//! The typed AST: what the type checker produces and codegen consumes.
//!
//! Names are resolved to ids, every expression has a type, and only supported
//! features can be represented, so codegen has no errors to report.

use std::fmt;
use std::ops::Range;
use std::rc::Rc;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Type {
    Int32,
    Int64,
    Float32,
    Float64,
    Bool,
    /// A Unicode scalar value: an i32 holding the code point.
    Char,
    Unit,
    /// A growable list on the heap: `{ ptr, len, cap }`, as `String` is.
    Vec(Box<Type>),
    /// `&[T]` or `&mut [T]`, and whether it is `&mut`: a borrowed run of
    /// items in a `Vec`, `{ ptr, len }`.
    Slice(Box<Type>, bool),
    /// Owned text on the heap: `{ ptr, len, cap }`.
    String,
    /// Text that is not owned: `{ ptr, len }`. A literal's text is in the
    /// executable; a view of a `String` is a borrow of it.
    BStr,
    Tuple(Vec<Type>),
    Struct(Named, Vec<Type>),
    Enum(Named, Vec<Type>),
    /// A reference, and whether it is `&mut`. For now only parameters and
    /// locals hold them: not fields, items or returns.
    Ref(Box<Type>, bool),
    /// A function or closure value, `fn(A, B) -> R`: its parameters and
    /// result. It is `{ code, environment }`, where the environment holds a
    /// closure's captured variables and a count of the copies sharing it;
    /// copying the value adds one, and dropping a copy takes one away.
    Fn(Vec<Type>, Box<Type>),
    /// `Future<T>`: what calling an `async fn` gives, a suspended coroutine
    /// that runs when awaited or spawned. A pointer to its frame.
    Future(Box<Type>),
    /// `JoinHandle<T>`: a spawned task, to await for its result.
    Task(Box<Type>),
    /// A type parameter of a generic function, struct or enum: its index
    /// among them, and its name.
    Param(Named),
    /// The type of code that never finishes, such as a block ending in
    /// `return`. It is compatible with everything.
    Never,
    /// Stands in after an error, and is compatible with everything so that one
    /// mistake is not reported again by everything that uses it. Never reaches
    /// codegen.
    Error,
}

/// A struct or enum: its index in `Types::structs` or `Types::enums`, and its
/// name, so that a type can be shown without looking it up.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Named {
    pub id: usize,
    pub name: Rc<str>,
}

impl Type {
    pub fn is_int(&self) -> bool {
        matches!(self, Type::Int32 | Type::Int64)
    }

    pub fn is_float(&self) -> bool {
        matches!(self, Type::Float32 | Type::Float64)
    }

    pub fn is_number(&self) -> bool {
        self.is_int() || self.is_float()
    }

    /// Whether the type has values that exist at run time.
    pub fn is_value(&self) -> bool {
        match self {
            Type::Unit | Type::Never | Type::Error => false,
            _ => true,
        }
    }

    pub fn is_text(&self) -> bool {
        matches!(self, Type::String | Type::BStr)
    }

    /// Whether a `BStr` is part of it, which may be a view of a `String`.
    pub fn contains_bstr(&self) -> bool {
        match self {
            Type::BStr => true,
            Type::Tuple(items) | Type::Struct(_, items) | Type::Enum(_, items) => {
                items.iter().any(Type::contains_bstr)
            }
            Type::Ref(inner, _) | Type::Vec(inner) | Type::Slice(inner, _) => inner.contains_bstr(),
            _ => false,
        }
    }

    pub fn type_params(&self, found: &mut Vec<usize>) {
        match self {
            Type::Param(param) => found.push(param.id),
            Type::Tuple(items) | Type::Struct(_, items) | Type::Enum(_, items) => {
                items.iter().for_each(|t| t.type_params(found))
            }
            Type::Ref(inner, _) | Type::Vec(inner) | Type::Slice(inner, _) => {
                inner.type_params(found)
            }
            Type::Fn(params, ret) => {
                params.iter().for_each(|t| t.type_params(found));
                ret.type_params(found);
            }
            Type::Future(inner) | Type::Task(inner) => inner.type_params(found),
            _ => {}
        }
    }

    /// A `BStr`, or a reference to one, however deep: a value that may be a
    /// view of a `String` itself, rather than hold one in a field.
    pub fn is_bstr_like(&self) -> bool {
        match self {
            Type::BStr => true,
            Type::Ref(inner, _) => inner.is_bstr_like(),
            _ => false,
        }
    }

    pub fn is_aggregate(&self) -> bool {
        matches!(
            self,
            Type::Tuple(_) | Type::Struct(..) | Type::Enum(..) | Type::Vec(_) | Type::Slice(..)
        )
    }

    /// `Never` or `Error`, which are compatible with every type.
    pub fn is_unknown(&self) -> bool {
        matches!(self, Type::Never | Type::Error)
    }

    pub fn param(id: usize, name: &str) -> Type {
        Type::Param(builtin(id, name))
    }

    pub fn option(of: Type) -> Type {
        Type::Enum(builtin(OPTION, "Option"), vec![of])
    }

    pub fn result(ok: Type, err: Type) -> Type {
        Type::Enum(builtin(RESULT, "Result"), vec![ok, err])
    }

    pub fn substitute(&self, args: &[Type]) -> Type {
        match self {
            Type::Param(param) => args[param.id].clone(),
            Type::Struct(named, inner) => Type::Struct(
                named.clone(),
                inner.iter().map(|t| t.substitute(args)).collect(),
            ),
            Type::Tuple(items) => Type::Tuple(items.iter().map(|t| t.substitute(args)).collect()),
            Type::Enum(named, inner) => Type::Enum(
                named.clone(),
                inner.iter().map(|t| t.substitute(args)).collect(),
            ),
            Type::Ref(inner, mutable) => Type::Ref(Box::new(inner.substitute(args)), *mutable),
            Type::Fn(params, ret) => Type::Fn(
                params.iter().map(|t| t.substitute(args)).collect(),
                Box::new(ret.substitute(args)),
            ),
            Type::Future(inner) => Type::Future(Box::new(inner.substitute(args))),
            Type::Task(inner) => Type::Task(Box::new(inner.substitute(args))),
            Type::Vec(item) => Type::Vec(Box::new(item.substitute(args))),
            Type::Slice(item, mutable) => Type::Slice(Box::new(item.substitute(args)), *mutable),
            other => other.clone(),
        }
    }
}

fn builtin(id: usize, name: &str) -> Named {
    Named {
        id,
        name: name.into(),
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Type::Int32 => f.write_str("i32"),
            Type::Int64 => f.write_str("i64"),
            Type::Float32 => f.write_str("f32"),
            Type::Float64 => f.write_str("f64"),
            Type::Bool => f.write_str("bool"),
            Type::Char => f.write_str("char"),
            Type::Vec(item) => write!(f, "Vec<{}>", item),
            Type::Slice(item, mutable) => {
                write!(f, "&{}[{}]", if *mutable { "mut " } else { "" }, item)
            }
            Type::Unit => f.write_str("()"),
            Type::String => f.write_str("String"),
            Type::BStr => f.write_str("BStr"),
            Type::Tuple(items) if items.len() == 1 => write!(f, "({},)", items[0]),
            Type::Tuple(items) => write!(f, "({})", join_types(items)),
            Type::Struct(named, args) | Type::Enum(named, args) if args.is_empty() => {
                f.write_str(&named.name)
            }
            Type::Struct(named, args) => write!(f, "{}<{}>", named.name, join_types(args)),
            Type::Enum(named, args) => write!(f, "{}<{}>", named.name, join_types(args)),
            Type::Ref(inner, false) => write!(f, "&{}", inner),
            Type::Ref(inner, true) => write!(f, "&mut {}", inner),
            Type::Future(inner) => write!(f, "Future<{}>", inner),
            Type::Task(inner) => write!(f, "JoinHandle<{}>", inner),
            Type::Fn(params, ret) => {
                let shown: Vec<String> = params.iter().map(|t| t.to_string()).collect();
                write!(f, "fn({})", shown.join(", "))?;
                if **ret != Type::Unit {
                    write!(f, " -> {}", ret)?;
                }
                Ok(())
            }
            Type::Param(param) => f.write_str(&param.name),
            Type::Never => f.write_str("!"),
            Type::Error => f.write_str("<error>"),
        }
    }
}

fn join_types(types: &[Type]) -> String {
    types
        .iter()
        .map(|t| t.to_string())
        .collect::<Vec<_>>()
        .join(", ")
}

/// Index of `Option` in `Types::enums`; `None` is variant 0 and `Some` 1.
pub const OPTION: usize = 0;
/// Index of `Result` in `Types::enums`; `Ok` is variant 0 and `Err` 1.
pub const RESULT: usize = 1;

#[derive(Debug, Clone)]
pub struct Types {
    pub structs: Vec<StructDef>,
    pub enums: Vec<EnumDef>,
    pub traits: Vec<TraitDef>,
    pub impls: Vec<ImplDef>,
}

/// `trait Name { fn method(&self, ...) -> T; ... }`. In the methods, `Self`
/// is `Type::Param` 0, for the type the trait is implemented for.
#[derive(Debug, Clone)]
pub struct TraitDef {
    pub name: String,
    pub methods: Vec<TraitMethodDef>,
}

#[derive(Debug, Clone)]
pub struct TraitMethodDef {
    pub name: String,
    pub params: Vec<Type>,
    pub ret: Type,
    /// Whether the first parameter is `self`, `&self` or `&mut self`.
    pub has_self: bool,
}

/// `impl<T: Bound> Trait for Target<T> { ... }`.
#[derive(Debug, Clone)]
pub struct ImplDef {
    pub trait_id: usize,
    /// The bounds of its own type parameters, which `target` uses.
    pub generics: Vec<Bounds>,
    pub target: Type,
    /// Its methods, in the order the trait declares them.
    pub methods: Vec<FnId>,
}

/// What a type parameter must be, as its bounds say.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Bounds {
    pub copy: bool,
    pub eq: bool,
    pub clone: bool,
    /// The traits, by index in `Types::traits`.
    pub traits: Vec<usize>,
}

#[derive(Debug, Clone)]
pub struct StructDef {
    pub name: String,
    pub fields: Vec<FieldDef>,
    pub derives: Derives,
    pub params: usize,
}

#[derive(Debug, Clone)]
pub struct FieldDef {
    pub name: String,
    pub ty: Type,
}

#[derive(Debug, Clone)]
pub struct EnumDef {
    pub name: String,
    pub params: usize,
    pub variants: Vec<VariantDef>,
    pub derives: Derives,
}

#[derive(Debug, Clone)]
pub struct VariantDef {
    pub name: String,
    /// May contain `Type::Param`.
    pub fields: Vec<Type>,
}

/// Which `#derive`s a type has. For a generic enum each also needs its
/// arguments to have it, as with Rust's derives.
#[derive(Debug, Clone, Copy, Default)]
pub struct Derives {
    pub copy: bool,
    pub eq: bool,
    pub clone: bool,
}

impl Default for Types {
    fn default() -> Self {
        let both = Derives {
            copy: true,
            eq: true,
            clone: true,
        };
        let variant = |name: &str, fields: Vec<Type>| VariantDef {
            name: name.to_string(),
            fields,
        };
        Types {
            structs: Vec::new(),
            traits: Vec::new(),
            impls: Vec::new(),
            enums: vec![
                EnumDef {
                    name: "Option".to_string(),
                    params: 1,
                    variants: vec![
                        variant("None", vec![]),
                        variant("Some", vec![Type::param(0, "T")]),
                    ],
                    derives: both,
                },
                EnumDef {
                    name: "Result".to_string(),
                    params: 2,
                    variants: vec![
                        variant("Ok", vec![Type::param(0, "T")]),
                        variant("Err", vec![Type::param(1, "E")]),
                    ],
                    derives: both,
                },
            ],
        }
    }
}

impl Types {
    /// The types of a variant's fields, for these type arguments.
    pub fn variant_fields(&self, named: &Named, args: &[Type], variant: usize) -> Vec<Type> {
        self.enums[named.id].variants[variant]
            .fields
            .iter()
            .map(|t| t.substitute(args))
            .collect()
    }

    /// The types of the fields of a tuple or struct, in order.
    pub fn fields(&self, ty: &Type) -> Vec<Type> {
        match ty {
            Type::Tuple(items) => items.clone(),
            Type::Struct(named, args) => self.structs[named.id]
                .fields
                .iter()
                .map(|f| f.ty.substitute(args))
                .collect(),
            _ => Vec::new(),
        }
    }

    /// Whether a value of the type is copied, rather than moved. A type
    /// parameter is only if it is bounded by `Copy`; `params` says which are.
    pub fn is_copy_where(&self, ty: &Type, params: &[Bounds]) -> bool {
        let copy = |t: &Type| self.is_copy_where(t, params);
        match ty {
            Type::Tuple(items) => items.iter().all(copy),
            Type::Struct(named, args) => {
                self.structs[named.id].derives.copy && args.iter().all(copy)
            }
            Type::Enum(named, args) => self.enums[named.id].derives.copy && args.iter().all(copy),
            Type::Param(param) => params.get(param.id).is_some_and(|b| b.copy),
            // A `&mut` is the only way to the value while it lives, so it
            // is moved, not copied.
            Type::String | Type::Vec(_) | Type::Ref(_, true) | Type::Slice(_, true) => false,
            Type::Future(_) | Type::Task(_) => false,
            _ => true,
        }
    }

    /// Whether `.clone()` works on it: `Copy` types, `String`, and types
    /// deriving `Clone`, as with `is_copy_where`.
    pub fn is_clone_where(&self, ty: &Type, params: &[Bounds]) -> bool {
        let clone = |t: &Type| self.is_clone_where(t, params);
        match ty {
            Type::Tuple(items) => items.iter().all(clone),
            Type::Struct(named, args) => {
                let d = self.structs[named.id].derives;
                (d.clone || d.copy) && args.iter().all(clone)
            }
            Type::Enum(named, args) => {
                let d = self.enums[named.id].derives;
                (d.clone || d.copy) && args.iter().all(clone)
            }
            Type::Param(param) => params.get(param.id).is_some_and(|b| b.clone || b.copy),
            Type::Vec(item) => clone(item),
            Type::Future(_) | Type::Task(_) => false,
            _ => true,
        }
    }

    /// Whether a value of the type owns memory that must be freed: whether
    /// a `String` is part of it. Only for concrete types.
    pub fn needs_drop(&self, ty: &Type) -> bool {
        match ty {
            // A function value's copies share its environment, which the
            // last one dropped frees.
            Type::String | Type::Vec(_) | Type::Fn(..) | Type::Future(_) | Type::Task(_) => true,
            Type::Tuple(_) | Type::Struct(..) => self.fields(ty).iter().any(|t| self.needs_drop(t)),
            Type::Enum(named, args) => (0..self.enums[named.id].variants.len()).any(|v| {
                self.variant_fields(named, args, v)
                    .iter()
                    .any(|t| self.needs_drop(t))
            }),
            _ => false,
        }
    }

    /// Whether `==` works on it, with `params` saying which type parameters
    /// are bounded by `PartialEq`.
    pub fn is_eq_where(&self, ty: &Type, params: &[Bounds]) -> bool {
        let eq = |t: &Type| self.is_eq_where(t, params);
        match ty {
            Type::Tuple(items) => items.iter().all(eq),
            Type::Struct(named, args) => self.structs[named.id].derives.eq && args.iter().all(eq),
            Type::Enum(named, args) => self.enums[named.id].derives.eq && args.iter().all(eq),
            Type::Param(param) => params.get(param.id).is_some_and(|b| b.eq),
            Type::Vec(item) | Type::Slice(item, _) | Type::Ref(item, _) => eq(item),
            Type::Fn(..) | Type::Future(_) | Type::Task(_) => false,
            _ => true,
        }
    }

    /// Whether a value of the type can hold a borrow: a reference or a
    /// `BStr` in it, however deep, a struct's fields included. A type
    /// parameter could be one when `params_may`.
    pub fn may_borrow(&self, ty: &Type, params_may: bool) -> bool {
        self.any_part(ty, |t| match t {
            // A closure may hold borrows of what it captured.
            // A future holds what its `async fn` was given.
            Type::Ref(..)
            | Type::BStr
            | Type::Slice(..)
            | Type::Fn(..)
            | Type::Future(_)
            | Type::Task(_) => true,
            Type::Param(_) => params_may,
            _ => false,
        })
    }

    pub fn any_part(&self, ty: &Type, test: impl Fn(&Type) -> bool) -> bool {
        let mut stack = vec![ty.clone()];
        let mut seen: std::collections::HashSet<Type> = std::collections::HashSet::new();
        while let Some(t) = stack.pop() {
            if test(&t) {
                return true;
            }
            if seen.contains(&t) {
                continue;
            }
            match &t {
                Type::Tuple(_) | Type::Struct(..) => stack.extend(self.fields(&t)),
                Type::Enum(named, args) => {
                    for variant in 0..self.enums[named.id].variants.len() {
                        stack.extend(self.variant_fields(named, args, variant));
                    }
                }
                Type::Vec(item) | Type::Slice(item, _) | Type::Ref(item, _) => {
                    stack.push((**item).clone())
                }
                _ => {}
            }
            seen.insert(t);
        }
        false
    }

    /// Which parameters, by position, a function's result may borrow from,
    /// by the elision rules: none if the result cannot hold a borrow; only
    /// `self` for a method taking `&self` or `&mut self`; otherwise each
    /// parameter that can hold one. A type parameter in the result carries
    /// its own borrows, as in Rust, so it may also hold those of every
    /// parameter whose type mentions it: `fn keep<T>(&self, x: T) -> T`
    /// may return `x`.
    pub fn returned_borrows(&self, params: &[Type], ret: &Type, self_by_ref: bool) -> Vec<usize> {
        if !self.may_borrow(ret, true) {
            return Vec::new();
        }
        let mut in_ret = Vec::new();
        ret.type_params(&mut in_ret);
        let carries = |ty: &Type| {
            let mut found = Vec::new();
            ty.type_params(&mut found);
            found.iter().any(|p| in_ret.contains(p))
        };
        (0..params.len())
            .filter(|&i| {
                let elided = if self_by_ref {
                    i == 0
                } else {
                    self.may_borrow(&params[i], true)
                };
                elided || carries(&params[i])
            })
            .collect()
    }

    pub fn is_copy(&self, ty: &Type) -> bool {
        self.is_copy_where(ty, &[])
    }

    pub fn is_eq(&self, ty: &Type) -> bool {
        self.is_eq_where(ty, &[])
    }
}

/// Index into `Program::functions`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FnId(pub usize);

/// A parameter or variable, unique within its function.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LocalId(pub usize);

#[derive(Debug, Clone)]
pub struct Program {
    pub functions: Vec<Function>,
    pub main: FnId,
    pub types: Types,
    pub globals: Vec<Global>,
}

/// A global variable, which cannot change: its value is a constant, worked
/// out while compiling, and copied wherever the global is used.
#[derive(Debug, Clone)]
pub struct Global {
    pub name: String,
    pub ty: Type,
    /// Only literals, and tuples, structs and variants of them.
    pub value: Expr,
}

#[derive(Debug, Clone)]
pub struct Function {
    pub name: String,
    /// Whether it is written in C, outside the program: its body is empty,
    /// and it is called by the last part of its name.
    pub external: bool,
    /// Whether it is an `async fn`: a coroutine, whose `ret` is the
    /// `Future<T>` a call gives, and whose body gives the `T`.
    pub is_async: bool,
    pub params: Vec<(LocalId, Type)>,
    pub ret: Type,
    /// The names of the locals that have one, for messages.
    pub names: std::collections::HashMap<LocalId, String>,
    /// The bounds of its type parameters, which decide whether a value of
    /// one may be copied.
    pub bounds: Vec<Bounds>,
    /// The parameters, by position, its result may borrow from: see
    /// `Types::returned_borrows`.
    pub ret_borrows: Vec<usize>,
    pub body: Block,
}

#[derive(Debug, Clone)]
pub struct Block {
    pub stmts: Vec<Stmt>,
    pub value: Option<Expr>,
    /// `Never` if the end is not reached, even when there is a value.
    pub ty: Type,
}

#[derive(Debug, Clone)]
pub enum Stmt {
    Let {
        local: LocalId,
        ty: Type,
        mutable: bool,
        value: Expr,
    },
    /// `let (a, b) = value;`: a pattern that always matches, whose names are
    /// all mutable or all not.
    LetPattern {
        pattern: Pattern,
        mutable: bool,
        value: Expr,
    },
    /// The target is a place: a `Local`, or a `Field` or `Deref` of one.
    Assign(Expr, Expr),
    Expr(Expr),
    Return(Option<Expr>),
    While(Expr, Block),
    Loop(Block),
    For(Box<For>),
    Break,
    Continue,
}

/// A `for` loop: its variable, of type `ty`, takes each value of `source`.
#[derive(Debug, Clone)]
pub struct For {
    pub local: LocalId,
    pub local_span: Range<usize>,
    pub ty: Type,
    pub source: ForSource,
    pub body: Block,
}

#[derive(Debug, Clone)]
pub enum ForSource {
    /// `a..b` or `a..=b`.
    Range {
        start: Expr,
        end: Expr,
        inclusive: bool,
    },
    /// `for x in v`: the `Vec` is taken, and each item with it.
    Items(Expr),
    /// `for x in &v` or `&mut v`: a reference to the `Vec`, and whether it
    /// is `&mut`. The variable is a reference to each item.
    ItemRefs(Expr, bool),
    /// `for x in s` where `s` is a slice: a reference to each item.
    SliceItems(Expr),
    /// `for c in s.chars()`: the text, only looked at.
    Chars(Expr),
    /// `for b in s.bytes()`: each byte as an `int`.
    Bytes(Expr),
}

#[derive(Debug, Clone)]
pub struct Expr {
    pub kind: ExprKind,
    pub ty: Type,
    pub span: Range<usize>,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    Int(i64),
    /// An f32 holds the value rounded to f32.
    Float(f64),
    Bool(bool),
    /// `()`, which has no value at run time.
    Unit,
    Local(LocalId),
    Neg(Box<Expr>),
    /// Logical on `bool`, bitwise on integers.
    Not(Box<Expr>),
    Binary(BinaryOp, Box<Expr>, Box<Expr>),
    Compare(CompareOp, Box<Expr>, Box<Expr>),
    /// Short-circuiting `&&` and `||`.
    And(Box<Expr>, Box<Expr>),
    Or(Box<Expr>, Box<Expr>),
    If(Box<If>),
    Match(Box<Match>),
    Cast(Box<Expr>),
    /// A function, its type arguments if it is generic, and the arguments.
    Call(FnId, Vec<Type>, Vec<Expr>),
    /// A named function as a value, with its type arguments if it is
    /// generic: its environment is empty.
    FnRef(FnId, Vec<Type>),
    /// A call of a function value, and the arguments.
    CallValue(Box<Expr>, Vec<Expr>),
    Closure(Box<Closure>),
    /// A block, whose variables are dropped at its end.
    Block(Box<Block>),
    /// `await f`, in an `async fn`: the future's or task's result, once it
    /// has one, suspending meanwhile.
    Await(Box<Expr>),
    /// `spawn(f)`: the future, started as a task of its own.
    Spawn(Box<Expr>),
    /// `suspend()`, only in the standard library's `async fn`s: suspend
    /// until the runtime, told of the coroutine beforehand, resumes it.
    Suspend,
    /// A trait's method, by index, on a type parameter bounded by the trait:
    /// the trait, the method, the type it is called for, and the arguments.
    /// Monomorphization turns it into a call of the right `impl`'s method.
    TraitCall(usize, usize, Type, Vec<Expr>),
    Tuple(Vec<Expr>),
    /// A struct's fields, in the order they are declared.
    Struct(Vec<Expr>),
    /// A variant, by index, of the enum that is the expression's type.
    Variant(usize, Vec<Expr>),
    /// A field of a tuple or struct, by index.
    Field(Box<Expr>, usize),
    /// `&place` or `&mut place`; of anything else, a temporary holding it.
    AddressOf(Box<Expr>, bool),
    Deref(Box<Expr>),
    /// Evaluates the value, names it, then evaluates the body.
    Let(LocalId, Box<Expr>, Box<Expr>),
    /// `print` or `println`, or to stderr when `eprint` or `eprintln`.
    Print(Vec<PrintPart>, bool),
    /// A string literal, a `BStr` of text in the executable.
    Str(String),
    /// A global variable, by index in `Program::globals`.
    Global(usize),
    /// A new `String` of the values written one after another, as `print`
    /// writes them: `a ++ b`, `x.to_string()`. The values are only looked at.
    Concat(Vec<Expr>),
    /// A `BStr` of a `String`'s text, or a slice of all of a `Vec`, which
    /// borrows it.
    View(Box<Expr>),
    /// A deep copy of a value that is only looked at.
    Clone(Box<Expr>),
    /// The length in bytes of a `String` or `BStr`.
    Len(Box<Expr>),
    /// `s.push_str(t)`: the `String` place, and the text added to its end.
    Append(Box<Expr>, Box<Expr>),
    /// `v[i]`: an item of a `Vec`, which is a place. The index is checked.
    Index(Box<Expr>, Box<Expr>),
    /// `s[a..b]` or `s[a..=b]`: a `BStr` of part of some text, by byte
    /// positions that must fall between characters, or a slice of a `Vec`
    /// or of another slice. With no end, it goes to the end.
    Slice(Box<Expr>, Box<Expr>, Option<Box<Expr>>, bool),
    /// `[a, b, c]`: a new `Vec`.
    VecLit(Vec<Expr>),
    /// A method of `Vec`. The first value is the `Vec`: a place, for the
    /// methods that change it.
    VecOp(VecOp, Vec<Expr>),
    /// Paired with `Type::Error`.
    Error,
}

/// The methods of `Vec`. See `VecOp::changes`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecOp {
    Push,
    /// `v.pop()`, an `Option` of the last item.
    Pop,
    Len,
    IsEmpty,
    /// `v.insert(i, x)`, where `i` may be the length.
    Insert,
    /// `v.remove(i)`, the item taken out.
    Remove,
    /// `v.contains(x)`, which only looks at `x`.
    Contains,
    Clear,
    /// `v.first()` and `v.last()`: an `Option` of a reference to the item.
    First,
    Last,
    /// `v.reverse()`, in place.
    Reverse,
    /// `v.split_at_mut(i)`: `&mut` slices of the items before `i`, and from
    /// it, which do not overlap.
    SplitAtMut,
}

impl VecOp {
    /// Whether it changes the length, which only a `Vec` can.
    pub fn resizes(self) -> bool {
        matches!(
            self,
            VecOp::Push | VecOp::Pop | VecOp::Insert | VecOp::Remove | VecOp::Clear
        )
    }

    /// Whether it changes the items, or lends them to change: through a
    /// `&mut`, or in a place that can change.
    pub fn changes(self) -> bool {
        self.resizes() || matches!(self, VecOp::Reverse | VecOp::SplitAtMut)
    }
}

#[derive(Debug, Clone)]
pub struct If {
    pub cond: Expr,
    pub then_block: Block,
    pub else_block: Option<Block>,
}

/// The value is evaluated once, into `local`, and the arms are tried in order.
/// The type checker has made sure that one of them matches.
#[derive(Debug, Clone)]
pub struct Match {
    pub value: Expr,
    pub local: LocalId,
    pub arms: Vec<Arm>,
}

#[derive(Debug, Clone)]
pub struct Arm {
    pub pattern: Pattern,
    pub guard: Option<Expr>,
    pub body: Block,
}

#[derive(Debug, Clone)]
pub enum Pattern {
    /// `_`, and `()`, which is the only unit value.
    Wildcard,
    /// A name, which matches anything and holds the value in the arm.
    Bind(LocalId),
    Int(i64),
    Bool(bool),
    /// Text equal to this, of a `String` or `BStr`.
    Str(String),
    Or(Vec<Pattern>),
    /// A pattern for each field of a tuple.
    Tuple(Vec<Pattern>),
    /// A variant, by index, and a pattern for each of its fields.
    Variant(usize, Vec<Pattern>),
    /// A closure returning a `bool`, which the value matches if it returns
    /// true for: `(|x| x <= 1 end)`. It is given the value itself if that is
    /// `Copy`, and a reference to it otherwise.
    Test(Box<Expr>),
}

/// A function written where it is used: `|x: int| x + n end`.
#[derive(Debug, Clone)]
pub struct Closure {
    pub params: Vec<(LocalId, Type)>,
    pub ret: Type,
    /// Uses of what it captures are uses of each capture's own local.
    pub body: Block,
    pub captures: Vec<Capture>,
}

/// A place a closure captures: a variable, or a field of one however deep,
/// as only that part of it is used.
#[derive(Debug, Clone)]
pub struct Capture {
    /// The local that stands for the place in the closure's body.
    pub local: LocalId,
    /// The place, where the closure is made.
    pub place: Expr,
    pub mode: CaptureMode,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum CaptureMode {
    /// Borrowed, as the body only reads it.
    Ref,
    /// Borrowed as `&mut`, as the body changes it.
    Mut,
    /// Moved or copied into the closure, which is `move`.
    Value,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    BitAnd,
    BitOr,
    BitXor,
    Shl,
    /// Arithmetic: the sign bit is copied in.
    Shr,
}

impl BinaryOp {
    /// Whether it works on the bits, and so only on integers.
    pub fn is_bitwise(self) -> bool {
        matches!(
            self,
            BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor | BinaryOp::Shl | BinaryOp::Shr
        )
    }
}

impl fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(match self {
            BinaryOp::Add => "+",
            BinaryOp::Sub => "-",
            BinaryOp::Mul => "*",
            BinaryOp::Div => "/",
            BinaryOp::Mod => "%",
            BinaryOp::BitAnd => "&",
            BinaryOp::BitOr => "|",
            BinaryOp::BitXor => "^",
            BinaryOp::Shl => "<<",
            BinaryOp::Shr => ">>",
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompareOp {
    Equal,
    NotEqual,
    Less,
    LessEq,
    Greater,
    GreaterEq,
}

impl CompareOp {
    /// Whether it only tests equality, which works on every type.
    pub fn is_equality(self) -> bool {
        matches!(self, CompareOp::Equal | CompareOp::NotEqual)
    }
}

impl fmt::Display for CompareOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(match self {
            CompareOp::Equal => "==",
            CompareOp::NotEqual => "!=",
            CompareOp::Less => "<",
            CompareOp::LessEq => "<=",
            CompareOp::Greater => ">",
            CompareOp::GreaterEq => ">=",
        })
    }
}

#[derive(Debug, Clone)]
pub enum PrintPart {
    Text(String),
    Value(Expr),
}

impl Type {
    /// Whether a reference is part of it, which may not yet be stored in a
    /// field or returned.
    pub fn contains_ref(&self) -> bool {
        match self {
            Type::Ref(..) | Type::Slice(..) => true,
            Type::Tuple(items) | Type::Enum(_, items) => items.iter().any(Type::contains_ref),
            Type::Vec(item) => item.contains_ref(),
            _ => false,
        }
    }
}

impl Type {
    pub fn has_error(&self) -> bool {
        match self {
            Type::Error => true,
            Type::Tuple(items) | Type::Struct(_, items) | Type::Enum(_, items) => {
                items.iter().any(Type::has_error)
            }
            Type::Ref(inner, _) | Type::Vec(inner) | Type::Slice(inner, _) => inner.has_error(),
            Type::Fn(params, ret) => params.iter().any(Type::has_error) || ret.has_error(),
            Type::Future(inner) | Type::Task(inner) => inner.has_error(),
            _ => false,
        }
    }
}

impl Type {
    /// Match a type with parameters against a concrete type, filling in the
    /// parameters. False if they cannot match.
    pub fn matches(&self, actual: &Type, solved: &mut [Option<Type>]) -> bool {
        match (self, actual) {
            (Type::Param(param), actual) => match &solved[param.id] {
                Some(found) => found == actual,
                None => {
                    solved[param.id] = Some(actual.clone());
                    true
                }
            },
            (Type::Tuple(a), Type::Tuple(b)) => {
                a.len() == b.len() && a.iter().zip(b).all(|(a, b)| a.matches(b, solved))
            }
            (Type::Struct(a, x), Type::Struct(b, y)) | (Type::Enum(a, x), Type::Enum(b, y)) => {
                a == b && x.len() == y.len() && x.iter().zip(y).all(|(a, b)| a.matches(b, solved))
            }
            (Type::Ref(a, m), Type::Ref(b, n)) => m == n && a.matches(b, solved),
            (Type::Fn(a, x), Type::Fn(b, y)) => {
                a.len() == b.len()
                    && a.iter().zip(b).all(|(a, b)| a.matches(b, solved))
                    && x.matches(y, solved)
            }
            (Type::Future(a), Type::Future(b)) | (Type::Task(a), Type::Task(b)) => {
                a.matches(b, solved)
            }
            (Type::Vec(a), Type::Vec(b)) => a.matches(b, solved),
            (Type::Slice(a, m), Type::Slice(b, n)) => m == n && a.matches(b, solved),
            (pattern, actual) => pattern == actual,
        }
    }
}

impl Expr {
    /// Visit each expression directly inside this one, in evaluation order.
    /// A closure's are the places it captures, not its body, which is a
    /// function of its own; a `match`'s include its test patterns.
    pub fn children(&self, f: &mut dyn FnMut(&Expr)) {
        match &self.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Unit
            | ExprKind::Local(_)
            | ExprKind::Str(_)
            | ExprKind::Global(_)
            | ExprKind::FnRef(..)
            | ExprKind::Suspend
            | ExprKind::Error => {}
            ExprKind::Neg(e)
            | ExprKind::Not(e)
            | ExprKind::Cast(e)
            | ExprKind::Field(e, _)
            | ExprKind::AddressOf(e, _)
            | ExprKind::Deref(e)
            | ExprKind::View(e)
            | ExprKind::Clone(e)
            | ExprKind::Len(e) => f(e),
            ExprKind::Binary(_, l, r)
            | ExprKind::Compare(_, l, r)
            | ExprKind::And(l, r)
            | ExprKind::Or(l, r)
            | ExprKind::Let(_, l, r)
            | ExprKind::Append(l, r)
            | ExprKind::Index(l, r) => {
                f(l);
                f(r);
            }
            ExprKind::Slice(a, b, c, _) => {
                f(a);
                f(b);
                if let Some(c) = c {
                    f(c);
                }
            }
            ExprKind::Call(_, _, items)
            | ExprKind::TraitCall(_, _, _, items)
            | ExprKind::Tuple(items)
            | ExprKind::Struct(items)
            | ExprKind::Variant(_, items)
            | ExprKind::Concat(items)
            | ExprKind::VecLit(items)
            | ExprKind::VecOp(_, items) => items.iter().for_each(&mut *f),
            ExprKind::CallValue(callee, args) => {
                f(callee);
                args.iter().for_each(&mut *f);
            }
            ExprKind::Closure(c) => c.captures.iter().for_each(|cap| f(&cap.place)),
            ExprKind::Block(b) => b.exprs(f),
            ExprKind::Await(e) | ExprKind::Spawn(e) => f(e),
            ExprKind::Print(parts, _) => {
                for part in parts {
                    if let PrintPart::Value(e) = part {
                        f(e);
                    }
                }
            }
            ExprKind::If(s) => {
                f(&s.cond);
                s.then_block.exprs(f);
                if let Some(other) = &s.else_block {
                    other.exprs(f);
                }
            }
            ExprKind::Match(m) => {
                f(&m.value);
                for arm in &m.arms {
                    arm.pattern.tests(f);
                    if let Some(guard) = &arm.guard {
                        f(guard);
                    }
                    arm.body.exprs(f);
                }
            }
        }
    }

    /// As `children`, able to change them.
    pub fn children_mut(&mut self, f: &mut dyn FnMut(&mut Expr)) {
        match &mut self.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Unit
            | ExprKind::Local(_)
            | ExprKind::Str(_)
            | ExprKind::Global(_)
            | ExprKind::FnRef(..)
            | ExprKind::Suspend
            | ExprKind::Error => {}
            ExprKind::Neg(e)
            | ExprKind::Not(e)
            | ExprKind::Cast(e)
            | ExprKind::Field(e, _)
            | ExprKind::AddressOf(e, _)
            | ExprKind::Deref(e)
            | ExprKind::View(e)
            | ExprKind::Clone(e)
            | ExprKind::Len(e) => f(e),
            ExprKind::Binary(_, l, r)
            | ExprKind::Compare(_, l, r)
            | ExprKind::And(l, r)
            | ExprKind::Or(l, r)
            | ExprKind::Let(_, l, r)
            | ExprKind::Append(l, r)
            | ExprKind::Index(l, r) => {
                f(l);
                f(r);
            }
            ExprKind::Slice(a, b, c, _) => {
                f(a);
                f(b);
                if let Some(c) = c {
                    f(c);
                }
            }
            ExprKind::Call(_, _, items)
            | ExprKind::TraitCall(_, _, _, items)
            | ExprKind::Tuple(items)
            | ExprKind::Struct(items)
            | ExprKind::Variant(_, items)
            | ExprKind::Concat(items)
            | ExprKind::VecLit(items)
            | ExprKind::VecOp(_, items) => items.iter_mut().for_each(&mut *f),
            ExprKind::CallValue(callee, args) => {
                f(callee);
                args.iter_mut().for_each(&mut *f);
            }
            ExprKind::Closure(c) => c.captures.iter_mut().for_each(|cap| f(&mut cap.place)),
            ExprKind::Block(b) => b.exprs_mut(f),
            ExprKind::Await(e) | ExprKind::Spawn(e) => f(e),
            ExprKind::Print(parts, _) => {
                for part in parts {
                    if let PrintPart::Value(e) = part {
                        f(e);
                    }
                }
            }
            ExprKind::If(s) => {
                f(&mut s.cond);
                s.then_block.exprs_mut(f);
                if let Some(other) = &mut s.else_block {
                    other.exprs_mut(f);
                }
            }
            ExprKind::Match(m) => {
                f(&mut m.value);
                for arm in &mut m.arms {
                    arm.pattern.tests_mut(f);
                    if let Some(guard) = &mut arm.guard {
                        f(guard);
                    }
                    arm.body.exprs_mut(f);
                }
            }
        }
    }
}

impl Pattern {
    /// Visit the closures of its test patterns.
    pub fn tests(&self, f: &mut dyn FnMut(&Expr)) {
        match self {
            Pattern::Test(test) => f(test),
            Pattern::Or(items) | Pattern::Tuple(items) | Pattern::Variant(_, items) => {
                items.iter().for_each(|p| p.tests(f))
            }
            _ => {}
        }
    }

    pub fn tests_mut(&mut self, f: &mut dyn FnMut(&mut Expr)) {
        match self {
            Pattern::Test(test) => f(test),
            Pattern::Or(items) | Pattern::Tuple(items) | Pattern::Variant(_, items) => {
                items.iter_mut().for_each(|p| p.tests_mut(f))
            }
            _ => {}
        }
    }
}

impl Block {
    /// Visit the expressions directly in its statements and value. A `for`
    /// loop's are what it goes through, then its body's.
    pub fn exprs(&self, f: &mut dyn FnMut(&Expr)) {
        for stmt in &self.stmts {
            match stmt {
                Stmt::Let { value, .. } | Stmt::LetPattern { value, .. } | Stmt::Expr(value) => {
                    f(value)
                }
                Stmt::Assign(target, value) => {
                    f(value);
                    f(target);
                }
                Stmt::Return(value) => {
                    if let Some(value) = value {
                        f(value);
                    }
                }
                Stmt::While(cond, body) => {
                    f(cond);
                    body.exprs(f);
                }
                Stmt::Loop(body) => body.exprs(f),
                Stmt::For(l) => {
                    match &l.source {
                        ForSource::Range { start, end, .. } => {
                            f(start);
                            f(end);
                        }
                        ForSource::Items(e)
                        | ForSource::ItemRefs(e, _)
                        | ForSource::SliceItems(e)
                        | ForSource::Chars(e)
                        | ForSource::Bytes(e) => f(e),
                    }
                    l.body.exprs(f);
                }
                Stmt::Break | Stmt::Continue => {}
            }
        }
        if let Some(value) = &self.value {
            f(value);
        }
    }

    pub fn exprs_mut(&mut self, f: &mut dyn FnMut(&mut Expr)) {
        for stmt in &mut self.stmts {
            match stmt {
                Stmt::Let { value, .. } | Stmt::LetPattern { value, .. } | Stmt::Expr(value) => {
                    f(value)
                }
                Stmt::Assign(target, value) => {
                    f(value);
                    f(target);
                }
                Stmt::Return(value) => {
                    if let Some(value) = value {
                        f(value);
                    }
                }
                Stmt::While(cond, body) => {
                    f(cond);
                    body.exprs_mut(f);
                }
                Stmt::Loop(body) => body.exprs_mut(f),
                Stmt::For(l) => {
                    match &mut l.source {
                        ForSource::Range { start, end, .. } => {
                            f(start);
                            f(end);
                        }
                        ForSource::Items(e)
                        | ForSource::ItemRefs(e, _)
                        | ForSource::SliceItems(e)
                        | ForSource::Chars(e)
                        | ForSource::Bytes(e) => f(e),
                    }
                    l.body.exprs_mut(f);
                }
                Stmt::Break | Stmt::Continue => {}
            }
        }
        if let Some(value) = &mut self.value {
            f(value);
        }
    }
}
