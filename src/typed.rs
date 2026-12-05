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
    Unit,
    Tuple(Vec<Type>),
    Struct(Named),
    /// An enum and its type arguments, which only `Option` and `Result` have.
    Enum(Named, Vec<Type>),
    /// A type parameter, by index, in the definition of a generic enum.
    Param(usize),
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

    /// Whether arithmetic works on it.
    pub fn is_number(&self) -> bool {
        self.is_int() || self.is_float()
    }

    /// Whether the type has values that exist at run time.
    pub fn is_value(&self) -> bool {
        match self {
            Type::Unit | Type::Never | Type::Error | Type::Param(_) => false,
            _ => true,
        }
    }

    /// Whether it is a tuple, struct or enum.
    pub fn is_aggregate(&self) -> bool {
        matches!(self, Type::Tuple(_) | Type::Struct(_) | Type::Enum(..))
    }

    /// `Never` or `Error`, which are compatible with every type.
    pub fn is_unknown(&self) -> bool {
        matches!(self, Type::Never | Type::Error)
    }

    pub fn option(of: Type) -> Type {
        Type::Enum(builtin(OPTION, "Option"), vec![of])
    }

    pub fn result(ok: Type, err: Type) -> Type {
        Type::Enum(builtin(RESULT, "Result"), vec![ok, err])
    }

    /// Replace type parameters with the arguments.
    pub fn substitute(&self, args: &[Type]) -> Type {
        match self {
            Type::Param(i) => args[*i].clone(),
            Type::Tuple(items) => Type::Tuple(items.iter().map(|t| t.substitute(args)).collect()),
            Type::Enum(named, inner) => Type::Enum(
                named.clone(),
                inner.iter().map(|t| t.substitute(args)).collect(),
            ),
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
            Type::Unit => f.write_str("()"),
            Type::Tuple(items) if items.len() == 1 => write!(f, "({},)", items[0]),
            Type::Tuple(items) => write!(f, "({})", join_types(items)),
            Type::Struct(named) => f.write_str(&named.name),
            Type::Enum(named, args) if args.is_empty() => f.write_str(&named.name),
            Type::Enum(named, args) => write!(f, "{}<{}>", named.name, join_types(args)),
            Type::Param(i) => write!(f, "{}", ["T", "E"].get(*i).unwrap_or(&"T")),
            Type::Never => f.write_str("!"),
            Type::Error => f.write_str("<error>"),
        }
    }
}

fn join_types(types: &[Type]) -> String {
    types.iter().map(|t| t.to_string()).collect::<Vec<_>>().join(", ")
}

/// Index of `Option` in `Types::enums`; `None` is variant 0 and `Some` 1.
pub const OPTION: usize = 0;
/// Index of `Result` in `Types::enums`; `Ok` is variant 0 and `Err` 1.
pub const RESULT: usize = 1;

/// The structs and enums of a program.
#[derive(Debug, Clone)]
pub struct Types {
    pub structs: Vec<StructDef>,
    pub enums: Vec<EnumDef>,
}

#[derive(Debug, Clone)]
pub struct StructDef {
    pub name: String,
    pub fields: Vec<FieldDef>,
    pub derives: Derives,
}

#[derive(Debug, Clone)]
pub struct FieldDef {
    pub name: String,
    pub ty: Type,
}

#[derive(Debug, Clone)]
pub struct EnumDef {
    pub name: String,
    /// How many type parameters it has.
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
}

impl Default for Types {
    fn default() -> Self {
        let both = Derives {
            copy: true,
            eq: true,
        };
        let variant = |name: &str, fields: Vec<Type>| VariantDef {
            name: name.to_string(),
            fields,
        };
        Types {
            structs: Vec::new(),
            enums: vec![
                EnumDef {
                    name: "Option".to_string(),
                    params: 1,
                    variants: vec![variant("None", vec![]), variant("Some", vec![Type::Param(0)])],
                    derives: both,
                },
                EnumDef {
                    name: "Result".to_string(),
                    params: 2,
                    variants: vec![
                        variant("Ok", vec![Type::Param(0)]),
                        variant("Err", vec![Type::Param(1)]),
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
            Type::Struct(named) => self.structs[named.id]
                .fields
                .iter()
                .map(|f| f.ty.clone())
                .collect(),
            _ => Vec::new(),
        }
    }

    /// Whether a value of the type is copied, rather than moved.
    pub fn is_copy(&self, ty: &Type) -> bool {
        match ty {
            Type::Tuple(items) => items.iter().all(|t| self.is_copy(t)),
            Type::Struct(named) => self.structs[named.id].derives.copy,
            Type::Enum(named, args) => {
                self.enums[named.id].derives.copy && args.iter().all(|t| self.is_copy(t))
            }
            _ => true,
        }
    }

    /// Whether `==` works on it.
    pub fn is_eq(&self, ty: &Type) -> bool {
        match ty {
            Type::Tuple(items) => items.iter().all(|t| self.is_eq(t)),
            Type::Struct(named) => self.structs[named.id].derives.eq,
            Type::Enum(named, args) => {
                self.enums[named.id].derives.eq && args.iter().all(|t| self.is_eq(t))
            }
            _ => true,
        }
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
}

#[derive(Debug, Clone)]
pub struct Function {
    pub name: String,
    pub params: Vec<(LocalId, Type)>,
    pub ret: Type,
    /// The names of the locals that have one, for messages.
    pub names: std::collections::HashMap<LocalId, String>,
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
    /// `let (a, b) = value;`: a pattern that always matches, whose names are
    /// all mutable or all not.
    LetPattern {
        pattern: Pattern,
        mutable: bool,
        value: Expr,
    },
    Assign(Place, Expr),
    Expr(Expr),
    Return(Option<Expr>),
    While(Expr, Block),
    Loop(Block),
    For(Box<For>),
    Break,
    Continue,
}

/// A variable, or a field of one: `p.pos.x` is `p` with the path of `pos` and
/// `x`, as field indexes.
#[derive(Debug, Clone)]
pub struct Place {
    pub local: LocalId,
    pub path: Vec<usize>,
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
    /// Converts between number types.
    Cast(Box<Expr>),
    Call(FnId, Vec<Expr>),
    Tuple(Vec<Expr>),
    /// A struct's fields, in the order they are declared.
    Struct(Vec<Expr>),
    /// A variant, by index, of the enum that is the expression's type.
    Variant(usize, Vec<Expr>),
    /// A field of a tuple or struct, by index.
    Field(Box<Expr>, usize),
    /// Evaluates the value, names it, then evaluates the body.
    Let(LocalId, Box<Expr>, Box<Expr>),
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
    Or(Vec<Pattern>),
    /// A pattern for each field of a tuple.
    Tuple(Vec<Pattern>),
    /// A variant, by index, and a pattern for each of its fields.
    Variant(usize, Vec<Pattern>),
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
