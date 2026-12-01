#[derive(Debug, Clone)]
pub struct Program {
    pub decls: Vec<Decl>,
}

#[derive(Debug, Clone)]
pub enum Decl {
    // name, type_params, param-groups, ret, body
    Function(String, Vec<String>, Vec<Vec<Param>>, Option<TypeExpr>, Block),
    AsyncFunction(String, Vec<String>, Vec<Vec<Param>>, Option<TypeExpr>, Block),
    Struct(String, Vec<String>, Vec<StructMember>), // name, type_params, members
    Enum(String, Vec<(String, Option<Vec<TypeExpr>>)>),
    Trait(String, Vec<TraitMethod>),
    Impl(Vec<String>, TypeExpr, Vec<Decl>), // type_params, target, methods
    ImplTrait(Vec<String>, TypeExpr, TypeExpr, Vec<Decl>), // type_params, trait, target, methods
    Let(Binding, Option<TypeExpr>, Expr),
    LetMut(Binding, Option<TypeExpr>, Expr),
    Import(Path),
    DerivedStruct(Vec<String>, Box<Decl>),
}

impl Decl {
    pub fn iter(&self) -> DeclIter<'_> {
        match self {
            Decl::Impl(_, _, decls) | Decl::ImplTrait(_, _, _, decls) => DeclIter {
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
    pub name: String,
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
pub enum Binding {
    Name(String),
    Wildcard,
    Tuple(Vec<Binding>),
}

#[derive(Debug, Clone)]
pub struct StructMember {
    pub name: String,
    pub ty: TypeExpr,
    pub init: Option<Expr>,
}

impl StructMember {
    pub fn field(name: String, ty: TypeExpr) -> Self {
        StructMember {
            name,
            ty,
            init: None,
        }
    }
    pub fn field_init(name: String, ty: TypeExpr, init: Expr) -> Self {
        StructMember {
            name,
            ty,
            init: Some(init),
        }
    }
}

#[derive(Debug, Clone)]
pub struct TraitMethod {
    pub name: String,
    pub params: Vec<Param>,
    pub ret: Option<TypeExpr>,
}

impl TraitMethod {
    pub fn sig(name: String, params: Vec<Param>, ret: Option<TypeExpr>) -> Self {
        TraitMethod { name, params, ret }
    }
}

#[derive(Debug, Clone)]
pub struct Block {
    pub statements: Vec<Stmt>,
    pub implicit_return: Option<Expr>,
}

impl Block {
    /// A trailing `match`, or `if` with an `else`, parses as a statement but is
    /// the block's value, so it becomes the implicit return.
    pub fn new(mut statements: Vec<Stmt>, mut implicit_return: Option<Expr>) -> Self {
        if implicit_return.is_none() {
            implicit_return = match statements.pop() {
                Some(Stmt::Match(e)) => Some(e),
                Some(Stmt::If(s)) if s.else_branch.is_some() => Some(Expr::If(Box::new(s))),
                other => {
                    statements.extend(other);
                    None
                }
            };
        }
        Block {
            statements,
            implicit_return,
        }
    }
}

#[derive(Debug, Clone)]
pub enum Stmt {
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
pub enum Expr {
    Identifier(String),
    Number(Number),
    Bool(bool),
    String(String),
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
    // Function calls
    Call(Box<Expr>, Vec<Expr>),
    AssocCall(String, String, Vec<Expr>), // AssocCall(TypeName, MethodName, Args)
    MethodCall(Box<Expr>, String, Vec<Expr>), // MethodCall(receiver, method_name, args)
    // Struct literal: StructName { field: expr, ... }
    StructLit(String, Vec<(String, Expr)>),
    // Closures
    Closure(Vec<Param>, Box<Block>),
    // Enum variants: Some(x) or None
    Variant(String, Option<Box<Expr>>),
    // Pipe operator: left |> right
    Pipe(Box<Expr>, Box<Expr>),
    // Postfix accessors
    Index(Box<Expr>, Box<Expr>),
    FieldAccess(Box<Expr>, String),
    DotAccess(Box<Expr>, String),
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
}

#[derive(Debug, Clone)]
pub enum Number {
    Int64(i64),
    Int32(i32),
    Float64(f64),
    Float32(f32),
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
            Number::Float32(n) => Number::Float32(-n),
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
pub enum Pattern {
    Number(Number),
    Bool(bool),
    Wildcard,
    Some(Box<Pattern>),
    Path(Path),
    Variant(Path, Vec<Pattern>),
    String(String),
    Tuple(Vec<Pattern>),
    Or(Vec<Pattern>),
    // PartialOp(Box<Expr>, BinaryOp),
    Expr(Expr), // a closure the value is tested with
    None,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeExpr {
    Int64,
    Int32,
    Float64,
    Float32,
    Bool,
    String,
    Custom(String),
    Generic(String, Vec<TypeExpr>),
    MutableReference(Box<TypeExpr>),
    Reference(Box<TypeExpr>),
    Tuple(Vec<TypeExpr>), // an empty tuple is the unit type
    Function(Vec<TypeExpr>, Option<Box<TypeExpr>>),
}

impl TypeExpr {
    /// Resolve a bare type name to a built-in, or else a user-defined type.
    pub fn named(name: String) -> Self {
        match name.as_str() {
            "i32" => TypeExpr::Int32,
            "i64" => TypeExpr::Int64,
            "f32" => TypeExpr::Float32,
            "f64" => TypeExpr::Float64,
            "bool" => TypeExpr::Bool,
            "string" => TypeExpr::String,
            _ => TypeExpr::Custom(name),
        }
    }
}

pub type Path = PathExpr;

#[derive(Debug, Clone)]
pub enum PathExpr {
    Single(String),
    Nested(Box<PathExpr>, String),
}
