use logos::Logos;
use std::ops::Range;

#[derive(Debug, Clone, PartialEq)]
pub enum LexicalErrorKind {
    IntegerOutOfRange,
    FloatOutOfRange,
    UnterminatedString,
    UnterminatedChar,
    /// A char literal with no character in it, or more than one.
    CharLength,
    UnexpectedChar(char),
    InvalidEscape(char),
}

#[derive(Debug, Clone, PartialEq)]
pub struct LexicalError {
    pub kind: LexicalErrorKind,
    pub span: Range<usize>,
}

/// Take the rest of the line, without its line ending.
fn line_comment(lex: &mut logos::Lexer<SyntaxKind>) {
    let rest = lex.remainder();
    let line = rest.split('\n').next().unwrap_or(rest);
    lex.bump(line.strip_suffix('\r').unwrap_or(line).len());
}

/// `#` starts a line comment, except for the `#derive` attribute. A word that
/// merely begins that way (`#derived`) is still a comment. `Lexer` tells the
/// two apart by their text.
fn derive_or_comment(lex: &mut logos::Lexer<SyntaxKind>) {
    let continues_word = lex
        .remainder()
        .starts_with(|c: char| c.is_ascii_alphanumeric() || c == '_');
    if lex.slice() != "#derive" || continues_word {
        line_comment(lex);
    }
}

/// The kind of every token and node in the syntax tree. Tokens carry no value:
/// it is decoded from their text when the tree is lowered, see `lexer`.
#[derive(Logos, Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(u16)]
pub enum SyntaxKind {
    // --- Trivia, which the parser skips but the tree keeps ---
    #[regex(r"[ \t\r\n\f]+")]
    Whitespace,
    #[token("//", line_comment)]
    Comment,
    /// A character that is in no token. Never matched: `Lexer` makes these.
    Unknown,

    // --- Tokens ---
    #[token("let")]
    Let,
    #[token("mut")]
    Mut,
    #[token("fn")]
    Fn,
    #[token("struct")]
    Struct,
    #[token("enum")]
    Enum,
    #[token("impl")]
    Impl,
    #[token("for")]
    For,
    #[token("async")]
    Async,
    #[token("await")]
    Await,
    #[token("while")]
    While,
    #[token("loop")]
    Loop,
    #[token("if")]
    If,
    #[token("else")]
    Else,
    #[token("break")]
    Break,
    #[token("end")]
    End,
    #[token("move")]
    Move,
    #[token("mod")]
    Mod,
    #[token("pub")]
    Pub,
    #[token("extern")]
    Extern,
    #[token("continue")]
    Continue,
    #[token("return")]
    Return,
    #[token("match")]
    Match,
    #[token("Some")]
    Some_,
    #[token("None")]
    None_,
    #[token("Ok")]
    Ok_,
    #[token("Err")]
    Err_,
    #[token("use")]
    Use,
    #[token("in")]
    In,
    #[token("import")]
    Import,
    #[token("#derive", derive_or_comment)]
    #[token("#", derive_or_comment)]
    Derive,
    #[token("trait")]
    Trait,
    #[token("as")]
    As,
    #[token("::")]
    DoubleColon,
    #[token(":")]
    Colon,
    #[token(".")]
    Dot,
    #[token("..")]
    DotDot,
    #[token("..=")]
    DotDotEquals,
    #[token("<<")]
    Shl,
    #[token("?")]
    Question,
    #[token(";")]
    Semi,
    #[token(",")]
    Comma,
    #[token("_")]
    Underscore,
    #[token("=")]
    Equals,
    #[token("+")]
    Plus,
    #[token("-")]
    Minus,
    #[token("*")]
    Star,
    #[token("/")]
    Slash,
    #[token("%")]
    Percent,
    #[token("!")]
    Bang,
    #[token("+=")]
    PlusEquals,
    #[token("-=")]
    MinusEquals,
    #[token("*=")]
    StarEquals,
    #[token("/=")]
    SlashEquals,
    #[token("%=")]
    PercentEquals,
    #[token("++")]
    PlusPlus,
    #[token("|")]
    Pipe,
    #[token("|>")]
    PipeForward,
    #[token("->")]
    Arrow,
    #[token("<-")]
    LArrow,
    #[token("=>")]
    FatArrow,
    #[token("&")]
    And,
    #[token("&&")]
    AndAnd,
    #[token("||")]
    OrOr,
    #[token("==")]
    EqualEqual,
    #[token("!=")]
    NotEqual,
    #[token("<=")]
    LessEqual,
    #[token(">=")]
    GreaterEqual,
    #[token("<")]
    Less,
    #[token(">")]
    Greater,
    /// A `>` directly followed by another. Produced by `Lexer`, never matched.
    GreaterJoint,
    #[token("^")]
    Carat,
    #[token("(")]
    LParen,
    #[token(")")]
    RParen,
    #[token("{")]
    LBrace,
    #[token("}")]
    RBrace,
    #[token("[")]
    LBrack,
    #[token("]")]
    RBrack,

    #[regex(r"[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?|[0-9]+[eE][+-]?[0-9]+")]
    Float,
    #[regex(r"[0-9]+")]
    Int,
    #[regex(r#""([^"\\\r\n]|\\[^\r\n])*""#)]
    Str,
    #[regex(r"'([^'\\\r\n]|\\[^\r\n])*'")]
    Char,
    #[regex(r"[a-zA-Z_][a-zA-Z0-9_]*")]
    Identifier,
    #[token("true")]
    True,
    #[token("false")]
    False,
    /// The end of the file. Only the parser uses it; it is never in a tree.
    Eof,

    // --- Nodes ---
    SourceFile,
    /// Tokens that were skipped to recover from a syntax error.
    Error,

    // Declarations
    FnDecl,
    ExternDecl,
    StructDecl,
    EnumDecl,
    TraitDecl,
    ImplDecl,
    LetDecl,
    UseDecl,
    ModDecl,
    DeriveDecl,
    PubDecl,

    // Parts of declarations
    GenericParams,
    GenericParam,
    ParamList,
    Param,
    RetType,
    StructMember,
    EnumVariant,
    TraitMethod,
    UseNames,
    Path,

    // Types
    NamedType,
    TypeArgs,
    RefType,
    FnType,
    SliceType,
    ParenType,
    TupleType,

    // What `let` and `for` bind
    NameBinding,
    WildcardBinding,
    TupleBinding,

    // Statements. `let`, and `if` and `match` without a `;`, are their own.
    Block,
    ExprStmt,
    AssignStmt,
    ReturnStmt,
    WhileStmt,
    LoopStmt,
    BreakStmt,
    ContinueStmt,
    ForStmt,
    BlockStmt,

    // Expressions
    Literal,
    NameExpr,
    ParenExpr,
    TupleExpr,
    ArrayExpr,
    VariantExpr,
    StructExpr,
    ClosureExpr,
    IfExpr,
    MatchExpr,
    BinaryExpr,
    CastExpr,
    NegExpr,
    NotExpr,
    DerefExpr,
    AwaitExpr,
    RefExpr,
    /// `a::b`
    ScopeExpr,
    /// `a.b`
    FieldExpr,
    /// `a.0`
    TupleIndexExpr,
    IndexExpr,
    /// `a[b..]`, with an `OpenRange`.
    SliceExpr,
    CallExpr,
    TryExpr,

    // Parts of expressions
    ArgList,
    OpenRange,
    FieldInit,
    MatchArm,
    Guard,

    // Patterns
    LiteralPattern,
    WildcardPattern,
    PathPattern,
    VariantPattern,
    /// `Some(p)`, `Ok(p)`, `Err(p)` or `None`.
    BuiltinPattern,
    ParenPattern,
    TuplePattern,
    ClosurePattern,
    /// Must stay last: `from_raw` relies on it.
    OrPattern,
}

use SyntaxKind::*;

impl SyntaxKind {
    /// The kind a number stored in a tree stands for.
    pub fn from_raw(raw: u16) -> Self {
        assert!(raw <= OrPattern as u16);
        // SAFETY: the enum is `repr(u16)` with no gaps, and `raw` is in range.
        unsafe { std::mem::transmute::<u16, SyntaxKind>(raw) }
    }

    pub fn is_trivia(self) -> bool {
        self <= Unknown
    }

    pub fn is_decl(self) -> bool {
        (FnDecl..=PubDecl).contains(&self)
    }

    pub fn is_type(self) -> bool {
        matches!(self, NamedType | RefType | FnType | SliceType | ParenType | TupleType)
    }

    /// `Some`, `None`, `Ok` or `Err`: keywords, so that alone they mean
    /// `Option`'s and `Result`'s, but also names of an enum's own variants.
    pub fn is_variant_keyword(self) -> bool {
        matches!(self, Some_ | None_ | Ok_ | Err_)
    }

    /// A token that names something where a variant may be named.
    pub fn is_variant_name(self) -> bool {
        self == Identifier || self.is_variant_keyword()
    }

    pub fn is_binding(self) -> bool {
        (NameBinding..=TupleBinding).contains(&self)
    }

    pub fn is_expr(self) -> bool {
        (Literal..=TryExpr).contains(&self)
    }

    pub fn is_pattern(self) -> bool {
        (LiteralPattern..=OrPattern).contains(&self)
    }
}
