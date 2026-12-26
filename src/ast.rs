use std::fmt;
use std::ops::Range;

/// A piece of syntax and the byte range it was parsed from.
#[derive(Clone)]
pub struct Node<K> {
    pub kind: K,
    pub span: Range<usize>,
}

impl<K> Node<K> {
    pub fn new(kind: K, span: Range<usize>) -> Self {
        Node { kind, span }
    }
}

// Spans would drown out the structure of a dumped AST, so leave them out.
impl<K: fmt::Debug> fmt::Debug for Node<K> {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        self.kind.fmt(f)
    }
}

pub type Ident = Node<String>;
pub type Decl = Node<DeclKind>;
pub type Binding = Node<BindingKind>;
pub type Block = Node<BlockKind>;
pub type Stmt = Node<StmtKind>;
pub type Expr = Node<ExprKind>;
pub type Pattern = Node<PatternKind>;
pub type TypeExpr = Node<TypeKind>;

#[derive(Debug, Clone)]
pub struct Program {
    pub decls: Vec<Decl>,
}

#[derive(Debug, Clone)]
pub enum DeclKind {
    // name, type_params, param-groups, ret, body
    Function(Ident, Vec<GenericParam>, Vec<Vec<Param>>, Option<TypeExpr>, Block),
    AsyncFunction(Ident, Vec<GenericParam>, Vec<Vec<Param>>, Option<TypeExpr>, Block),
    Struct(Ident, Vec<GenericParam>, Vec<StructMember>), // name, type_params, members
    Enum(Ident, Vec<GenericParam>, Vec<(Ident, Option<Vec<TypeExpr>>)>), // name, type_params, variants
    Trait(Ident, Vec<TraitMethod>),
    Impl(Vec<GenericParam>, TypeExpr, Vec<Decl>), // type_params, target, methods
    ImplTrait(Vec<GenericParam>, TypeExpr, TypeExpr, Vec<Decl>), // type_params, trait, target, methods
    Let(Binding, Option<TypeExpr>, Expr),
    LetMut(Binding, Option<TypeExpr>, Expr),
    /// `use a::b;`, or `use a::{b, c};` with the names in braces.
    Import(Path, Option<Vec<Ident>>),
    Derived(Vec<Ident>, Box<Decl>),
    /// `mod name;`, whose declarations the driver loads from its file, or
    /// `mod name { ... }`.
    Module(Ident, Option<Vec<Decl>>),
    /// `pub` before a declaration: other modules can use it.
    Pub(Box<Decl>),
    /// `extern fn name(params) -> ret;`, a function of the C runtime.
    Extern(Ident, Vec<Param>, Option<TypeExpr>),
}

impl Decl {
    pub fn iter(&self) -> DeclIter<'_> {
        match &self.kind {
            DeclKind::Impl(_, _, decls) | DeclKind::ImplTrait(_, _, _, decls) => DeclIter {
                inner: decls.iter(),
            },
            _ => DeclIter { inner: [].iter() },
        }
    }
}

pub struct DeclIter<'a> {
    inner: std::slice::Iter<'a, Decl>,
}

impl<'a> Iterator for DeclIter<'a> {
    type Item = &'a Decl;

    fn next(&mut self) -> Option<Self::Item> {
        self.inner.next()
    }
}

#[derive(Debug, Clone)]
pub struct Param {
    pub name: Ident,
    pub ty: Option<TypeExpr>,
    pub mode: ParamMode,
}

/// How a parameter is passed: `x`, `&x` or `&mut x`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParamMode {
    Value,
    Ref,
    MutRef,
}

/// The target of a `let` or `for`, which always matches.
#[derive(Debug, Clone)]
pub enum BindingKind {
    Name(String),
    /// `mut name`, inside a tuple binding.
    MutName(String),
    Wildcard,
    Tuple(Vec<Binding>),
}

#[derive(Debug, Clone)]
pub struct StructMember {
    pub name: Ident,
    pub ty: TypeExpr,
    pub init: Option<Expr>,
    /// Whether it is `pub`: other modules can use it.
    pub public: bool,
}

impl StructMember {
    pub fn field(name: Ident, ty: TypeExpr) -> Self {
        StructMember {
            name,
            ty,
            init: None,
            public: false,
        }
    }
    pub fn public(self, public: bool) -> Self {
        StructMember { public, ..self }
    }
    pub fn field_init(name: Ident, ty: TypeExpr, init: Expr) -> Self {
        StructMember {
            name,
            ty,
            init: Some(init),
            public: false,
        }
    }
}

/// A type parameter and the traits it must implement: `T: Describe + Copy`.
#[derive(Debug, Clone)]
pub struct GenericParam {
    pub name: Ident,
    pub bounds: Vec<Ident>,
}

#[derive(Debug, Clone)]
pub struct TraitMethod {
    pub name: Ident,
    pub params: Vec<Param>,
    pub ret: Option<TypeExpr>,
}

impl TraitMethod {
    pub fn sig(name: Ident, params: Vec<Param>, ret: Option<TypeExpr>) -> Self {
        TraitMethod { name, params, ret }
    }
}

#[derive(Clone)]
pub struct BlockKind {
    pub statements: Vec<Stmt>,
    pub implicit_return: Option<Expr>,
}

impl fmt::Debug for BlockKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.debug_struct("Block")
            .field("statements", &self.statements)
            .field("implicit_return", &self.implicit_return)
            .finish()
    }
}

impl BlockKind {
    /// A trailing `match`, or `if` with an `else`, parses as a statement but is
    /// the block's value, so it becomes the implicit return.
    pub fn new(mut statements: Vec<Stmt>, mut implicit_return: Option<Expr>) -> Self {
        if implicit_return.is_none() {
            implicit_return = match statements.pop() {
                Some(Node {
                    kind: StmtKind::Match(e),
                    ..
                }) => Some(e),
                Some(Node {
                    kind: StmtKind::If(s),
                    span,
                }) if s.else_branch.is_some() => Some(Node::new(ExprKind::If(Box::new(s)), span)),
                other => {
                    statements.extend(other);
                    None
                }
            };
        }
        BlockKind {
            statements,
            implicit_return,
        }
    }
}

#[derive(Debug, Clone)]
pub enum StmtKind {
    LetDecl(Decl),
    ExprStmt(Expr),
    Assign {
        target: Expr,
        op: AssignOp,
        value: Expr,
    },
    Return(Option<Expr>),
    If(IfStmt),
    While(Expr, Block),
    Loop(Block),
    Break,
    Continue,
    For(Binding, Expr, Block),
    Match(Expr),
    /// `{ ... }` as a statement.
    Block(Block),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AssignOp {
    Assign,
    Add,
    Sub,
    Mul,
    Div,
    Mod,
}

#[derive(Debug, Clone)]
pub struct IfStmt {
    pub cond: Box<Expr>,
    pub then_branch: Block,
    pub else_branch: Option<Block>,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    Identifier(String),
    Number(Number),
    Bool(bool),
    String(String),
    Char(char),
    // Unary operators
    Neg(Box<Expr>),
    Not(Box<Expr>),
    Deref(Box<Expr>),
    Await(Box<Expr>),
    Cast(Box<Expr>, TypeExpr), // expr as type
    Try(Box<Expr>),            // expr?
    Reference(Box<Expr>),
    MutReference(Box<Expr>),
    Match {
        value: Box<Expr>,
        arms: Vec<MatchArm>,
    },
    If(Box<IfStmt>),
    Tuple(Vec<Expr>), // an empty tuple is the unit value
    Array(Vec<Expr>),
    // Half-open range: start..end
    Range(Box<Expr>, Box<Expr>),
    // Inclusive range: start..=end
    RangeInclusive(Box<Expr>, Box<Expr>),
    /// A range with its start or end left out, only for slicing: the start,
    /// the end, and whether the end is included.
    OpenRange(Option<Box<Expr>>, Option<Box<Expr>>, bool),
    // Function calls
    Call(Box<Expr>, Vec<Expr>),
    AssocCall(String, String, Vec<Expr>), // AssocCall(TypeName, MethodName, Args)
    MethodCall(Box<Expr>, String, Vec<Expr>), // MethodCall(receiver, method_name, args)
    // Struct literal: StructName { field: expr, ... }
    StructLit(Ident, Vec<(Ident, Expr)>),
    // Closures
    /// The parameters, the body, and whether it is a `move` closure.
    Closure(Vec<Param>, Box<Block>, bool),
    // Enum variants: Some(x) or None
    Variant(String, Option<Box<Expr>>),
    // Pipe operator: left |> right
    Pipe(Box<Expr>, Box<Expr>),
    // Postfix accessors
    Index(Box<Expr>, Box<Expr>),
    FieldAccess(Box<Expr>, Ident),
    DotAccess(Box<Expr>, Ident),
    TupleIndex(Box<Expr>, usize),
    // Binary arithmetic
    Add(Box<Expr>, Box<Expr>),
    Sub(Box<Expr>, Box<Expr>),
    Mul(Box<Expr>, Box<Expr>),
    Div(Box<Expr>, Box<Expr>),
    Mod(Box<Expr>, Box<Expr>),
    // String concat
    Concat(Box<Expr>, Box<Expr>),
    // Logical Operators
    LogicalOr(Box<Expr>, Box<Expr>),
    LogicalAnd(Box<Expr>, Box<Expr>),
    // Comparisons
    Equal(Box<Expr>, Box<Expr>),
    NotEqual(Box<Expr>, Box<Expr>),
    Less(Box<Expr>, Box<Expr>),
    LessEq(Box<Expr>, Box<Expr>),
    Greater(Box<Expr>, Box<Expr>),
    GreaterEq(Box<Expr>, Box<Expr>),
    // Bitwise
    Or(Box<Expr>, Box<Expr>),
    And(Box<Expr>, Box<Expr>),
    Xor(Box<Expr>, Box<Expr>),
    Shl(Box<Expr>, Box<Expr>),
    Shr(Box<Expr>, Box<Expr>),
    Nor(Box<Expr>, Box<Expr>),
    /// What a syntax error left out or made unreadable. It has every type,
    /// so it causes no errors of its own.
    Error,
}

impl Block {
    /// A block holding just an expression, which may not have had braces.
    pub fn of(e: Expr) -> Self {
        let span = e.span.clone();
        Node::new(BlockKind::new(vec![], Some(e)), span)
    }
}

impl Expr {
    /// Build a binary expression, e.g. `Expr::binary(ExprKind::Add, l, r)`.
    pub fn binary(kind: fn(Box<Expr>, Box<Expr>) -> ExprKind, l: Expr, r: Expr) -> Self {
        let span = l.span.start..r.span.end;
        Node::new(kind(Box::new(l), Box::new(r)), span)
    }

    /// Build an expression that extends `e` up to `end`.
    pub fn postfix(e: Expr, end: usize, kind: impl FnOnce(Box<Expr>) -> ExprKind) -> Self {
        let span = e.span.start..end;
        Node::new(kind(Box::new(e)), span)
    }

    /// Build a prefix expression whose operator starts at `start`.
    pub fn prefix(kind: fn(Box<Expr>) -> ExprKind, start: usize, e: Expr) -> Self {
        let span = start..e.span.end;
        Node::new(kind(Box::new(e)), span)
    }
}

#[derive(Debug, Clone)]
pub enum Number {
    Int64(i64),
    Int32(i32),
    Float64(f64),
}

impl Number {
    /// Negate a literal, for negative number patterns. Literals are never
    /// negative themselves, so this cannot overflow.
    pub fn negated(self) -> Self {
        match self {
            // i32::MIN's digits only fit in an i64, so narrow after negating.
            Number::Int64(n) => i32::try_from(-n).map_or(Number::Int64(-n), Number::Int32),
            Number::Int32(n) => Number::Int32(-n),
            Number::Float64(n) => Number::Float64(-n),
        }
    }
}

#[derive(Debug, Clone)]
pub struct MatchArm {
    pub pattern: Pattern,
    pub guard: Option<Expr>,
    pub body: Block,
}

#[derive(Debug, Clone)]
pub enum PatternKind {
    Number(Number),
    Bool(bool),
    Wildcard,
    Some(Box<Pattern>),
    Path(Path),
    Variant(Path, Vec<Pattern>),
    String(String),
    Char(char),
    Tuple(Vec<Pattern>),
    Or(Vec<Pattern>),
    // PartialOp(Box<Expr>, BinaryOp),
    Expr(Expr), // a closure the value is tested with
    None,
    /// What a syntax error left out. It matches anything and binds nothing.
    Error,
}

#[derive(Debug, Clone)]
pub enum TypeKind {
    Int64,
    Int32,
    Float64,
    Float32,
    Bool,
    Char,
    String, // owned
    BStr,   // borrowed string slice
    Custom(String),
    Generic(Ident, Vec<TypeExpr>),
    MutableReference(Box<TypeExpr>),
    Reference(Box<TypeExpr>),
    Tuple(Vec<TypeExpr>), // an empty tuple is the unit type
    Slice(Box<TypeExpr>), // `[T]`, written behind a reference: `&[T]`
    Function(Vec<TypeExpr>, Option<Box<TypeExpr>>),
    /// What a syntax error left out. It stands for any type.
    Error,
}

impl TypeExpr {
    /// Resolve a bare type name to a built-in, or else a user-defined type.
    pub fn named(name: Ident) -> Self {
        let kind = match name.kind.as_str() {
            "i32" => TypeKind::Int32,
            "int" | "i64" => TypeKind::Int64,
            "f32" => TypeKind::Float32,
            "f64" => TypeKind::Float64,
            "bool" => TypeKind::Bool,
            "String" => TypeKind::String,
            "char" => TypeKind::Char,
            "BStr" => TypeKind::BStr,
            _ => TypeKind::Custom(name.kind),
        };
        Node::new(kind, name.span)
    }
}

pub type Path = PathExpr;

#[derive(Debug, Clone)]
pub enum PathExpr {
    Single(Ident),
    Nested(Box<PathExpr>, Ident),
}

impl PathExpr {
    pub fn start(&self) -> usize {
        match self {
            PathExpr::Single(id) => id.span.start,
            PathExpr::Nested(parent, _) => parent.start(),
        }
    }

    pub fn end(&self) -> usize {
        match self {
            PathExpr::Single(id) | PathExpr::Nested(_, id) => id.span.end,
        }
    }
}
