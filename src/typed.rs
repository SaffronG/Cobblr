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
    Unit,
    /// Stands in after an error, and is compatible with everything so that one
    /// mistake is not reported again by everything that uses it. Never reaches
    /// codegen.
    Error,
}

impl Type {
    pub fn is_int(self) -> bool {
        matches!(self, Type::Int32 | Type::Int64)
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(match self {
            Type::Int32 => "i32",
            Type::Int64 => "i64",
            Type::Unit => "()",
            Type::Error => "<error>",
        })
    }
}

/// Index into `Program::functions`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FnId(pub usize);

/// A parameter or `let`, unique within its function.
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
}

#[derive(Debug, Clone)]
pub enum Stmt {
    Let(LocalId, Expr),
    Expr(Expr),
    Return(Option<Expr>),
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
    Local(LocalId),
    Neg(Box<Expr>),
    Binary(BinaryOp, Box<Expr>, Box<Expr>),
    /// Converts between integer types.
    Cast(Box<Expr>),
    Call(FnId, Vec<Expr>),
    Print(Vec<PrintPart>),
    /// Paired with `Type::Error`.
    Error,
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

#[derive(Debug, Clone)]
pub enum PrintPart {
    Text(String),
    Value(Expr),
}
