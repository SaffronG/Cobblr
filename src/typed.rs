//! The typed AST: what the type checker produces and codegen consumes.
//!
//! Names are resolved to ids, every expression has a type, and only supported
//! features can be represented, so codegen has no errors to report.

use std::fmt;
use std::ops::Range;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Type {
    Int32,
    Int64,
    Float64,
    Bool,
    Unit,
    /// The type of code that never finishes, such as a block ending in
    /// `return`. It is compatible with everything.
    Never,
    /// Stands in after an error, and is compatible with everything so that one
    /// mistake is not reported again by everything that uses it. Never reaches
    /// codegen.
    Error,
}

impl Type {
    pub fn is_int(self) -> bool {
        matches!(self, Type::Int32 | Type::Int64)
    }

    /// Whether arithmetic works on it.
    pub fn is_number(self) -> bool {
        self.is_int() || self == Type::Float64
    }

    /// Whether the type has values that exist at run time.
    pub fn is_value(self) -> bool {
        self.is_number() || self == Type::Bool
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(match self {
            Type::Int32 => "i32",
            Type::Int64 => "i64",
            Type::Float64 => "f64",
            Type::Bool => "bool",
            Type::Unit => "()",
            Type::Never => "!",
            Type::Error => "<error>",
        })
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
}

#[derive(Debug, Clone)]
pub struct Function {
    pub name: String,
    pub params: Vec<(LocalId, Type)>,
    pub ret: Type,
    pub body: Block,
}

#[derive(Debug, Clone)]
pub struct Block {
    pub stmts: Vec<Stmt>,
    /// The implicit return.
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
    Assign(LocalId, Expr),
    Expr(Expr),
    Return(Option<Expr>),
    While(Expr, Block),
    Loop(Block),
    For(Box<For>),
    Break,
    Continue,
}

/// A loop over a range of integers.
#[derive(Debug, Clone)]
pub struct For {
    pub local: LocalId,
    pub ty: Type,
    pub start: Expr,
    pub end: Expr,
    pub inclusive: bool,
    pub body: Block,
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
    Float(f64),
    Bool(bool),
    Local(LocalId),
    Neg(Box<Expr>),
    Not(Box<Expr>),
    Binary(BinaryOp, Box<Expr>, Box<Expr>),
    Compare(CompareOp, Box<Expr>, Box<Expr>),
    /// Short-circuiting `&&` and `||`.
    And(Box<Expr>, Box<Expr>),
    Or(Box<Expr>, Box<Expr>),
    If(Box<If>),
    /// Converts between number types.
    Cast(Box<Expr>),
    Call(FnId, Vec<Expr>),
    Print(Vec<PrintPart>),
    /// Paired with `Type::Error`.
    Error,
}

#[derive(Debug, Clone)]
pub struct If {
    pub cond: Expr,
    pub then_block: Block,
    pub else_block: Option<Block>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
}

impl fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(match self {
            BinaryOp::Add => "+",
            BinaryOp::Sub => "-",
            BinaryOp::Mul => "*",
            BinaryOp::Div => "/",
            BinaryOp::Mod => "%",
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
