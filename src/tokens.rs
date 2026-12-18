use logos::{Filter, Logos};
use std::fmt;
use std::ops::Range;

/// What went wrong while lexing. This is the error type Logos itself produces,
/// so it carries no position; `Lexer` attaches one to make a `LexicalError`.
#[derive(Default, Debug, Clone, PartialEq)]
pub enum LexicalErrorKind {
    IntegerOutOfRange,
    FloatOutOfRange,
    UnterminatedString,
    UnterminatedChar,
    /// A char literal with no character in it, or more than one.
    CharLength,
    UnexpectedChar(char),
    InvalidEscape(char),
    /// Logos' "nothing matched" default. `Lexer` refines this into one of the
    /// more specific kinds above.
    #[default]
    InvalidToken,
}

/// A lexical error and the byte range of source it applies to.
#[derive(Debug, Clone, PartialEq)]
pub struct LexicalError {
    pub kind: LexicalErrorKind,
    pub span: Range<usize>,
}

/// `#` starts a line comment, except for the `#derive` attribute. A word that
/// merely begins that way (`#derived`) is still a comment.
fn derive_or_comment(lex: &mut logos::Lexer<Token>) -> Filter<()> {
    let rest = lex.remainder();
    let continues_word = rest.starts_with(|c: char| c.is_ascii_alphanumeric() || c == '_');
    if lex.slice() == "#derive" && !continues_word {
        return Filter::Emit(());
    }
    lex.bump(rest.find('\n').unwrap_or(rest.len()));
    Filter::Skip
}

fn parse_int(lex: &mut logos::Lexer<Token>) -> Result<i64, LexicalErrorKind> {
    lex.slice()
        .parse()
        .map_err(|_| LexicalErrorKind::IntegerOutOfRange)
}

// Parsing a float that is too large succeeds and returns infinity.
fn parse_f64(lex: &mut logos::Lexer<Token>) -> Result<f64, LexicalErrorKind> {
    match lex.slice().parse::<f64>() {
        Ok(n) if n.is_finite() => Ok(n),
        _ => Err(LexicalErrorKind::FloatOutOfRange),
    }
}

#[derive(Logos, Debug, PartialEq, Clone)]
#[logos(skip r"[ \t\r\n\f]+", skip r"//.*", error = LexicalErrorKind)]
pub enum Token {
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
    Some,
    #[token("None")]
    None,
    #[token("Ok")]
    Ok,
    #[token("Err")]
    Err,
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
    // A `>` directly followed by another. Produced by `Lexer`, never matched.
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

    #[regex(r"[0-9]+\.[0-9]+([eE][+-]?[0-9]+)?|[0-9]+[eE][+-]?[0-9]+", parse_f64)]
    Float64(f64),

    #[regex(r"[0-9]+", parse_int)]
    Int64(i64),

    // Never matched directly: `Lexer` narrows an `Int64` that fits in an i32.
    Int32(i32),

    #[regex(r#""([^"\\\r\n]|\\[^\r\n])*""#, |lex| lex.slice().to_string(), priority = 1)]
    Str(String), // `Lexer` strips the quotes and decodes escapes
    #[regex(r"'([^'\\\r\n]|\\[^\r\n])*'", |_| '\0', priority = 1)]
    Char(char), // `Lexer` decodes it, and checks that it is one character
    #[regex(r"[a-zA-Z_][a-zA-Z0-9_]*", |lex| lex.slice().to_string())]
    Identifier(String),
    #[token("true")]
    True,
    #[token("false")]
    False,
}

impl fmt::Display for Token {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{:?}", self)
    }
}
