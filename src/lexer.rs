use crate::tokens::{LexicalError, LexicalErrorKind, SyntaxKind};
use logos::Logos;
use std::collections::VecDeque;
use std::ops::Range;

/// A token. One with an error still has a kind, so that parsing can go on.
#[derive(Debug, Clone)]
pub struct Lexed {
    pub kind: SyntaxKind,
    pub span: Range<usize>,
    pub error: Option<LexicalError>,
}

impl Lexed {
    /// Whether the token may have swallowed others, or is one that does not
    /// exist. Syntax errors just after it would only repeat its own error.
    pub fn misleads_parser(&self) -> bool {
        self.error.as_ref().is_some_and(|e| {
            matches!(
                e.kind,
                LexicalErrorKind::UnexpectedChar(_)
                    | LexicalErrorKind::UnterminatedString
                    | LexicalErrorKind::UnterminatedChar
            )
        })
    }
}

/// Splits source into tokens that together cover every byte of it, spaces and
/// comments included. Wraps the Logos lexer to handle errors, and what depends
/// on a token's surroundings.
pub struct Lexer<'input> {
    source: &'input str,
    inner: logos::Lexer<'input, SyntaxKind>,
    /// Remaining pieces of a token that was split up.
    pending: VecDeque<Lexed>,
    after_dot: bool,
}

impl<'input> Lexer<'input> {
    pub fn new(source: &'input str) -> Self {
        Self {
            source,
            inner: SyntaxKind::lexer(source),
            pending: VecDeque::new(),
            after_dot: false,
        }
    }

    /// Nothing matched at `start`. Logos does not say how much text to blame,
    /// so decide that here and carry on after it.
    fn unmatched(&mut self, start: usize) -> Lexed {
        let rest = &self.source[start..];
        let first = rest.chars().next().expect("there is text to lex");
        let line = rest.lines().next().unwrap_or(rest);
        let (kind, error, len, marked) = match first {
            // Strings end at the line's end.
            '"' => (SyntaxKind::Str, LexicalErrorKind::UnterminatedString, line.len(), line.len()),
            // Most likely one character and no quote after it.
            '\'' => {
                let mut chars = line[1..].chars();
                let mut len = 1;
                if let Some(c) = chars.next() {
                    len += c.len_utf8();
                    if c == '\\' {
                        len += chars.next().map_or(0, char::len_utf8);
                    }
                }
                (SyntaxKind::Char, LexicalErrorKind::UnterminatedChar, len, 1)
            }
            c => {
                let len = c.len_utf8();
                (SyntaxKind::Unknown, LexicalErrorKind::UnexpectedChar(c), len, len)
            }
        };
        self.inner = SyntaxKind::lexer(self.source);
        self.inner.bump(start + len);
        Lexed {
            kind,
            span: start..start + len,
            error: Some(LexicalError { kind: error, span: start..start + marked }),
        }
    }

    /// A token, with an error if it is a literal that has no value.
    fn token(&self, kind: SyntaxKind, span: Range<usize>) -> Lexed {
        let text = &self.source[span.clone()];
        let whole = |kind| Some(LexicalError { kind, span: span.clone() });
        let error = match kind {
            SyntaxKind::Int if integer(text).is_none() => whole(LexicalErrorKind::IntegerOutOfRange),
            SyntaxKind::Float if float(text).is_none() => whole(LexicalErrorKind::FloatOutOfRange),
            SyntaxKind::Str | SyntaxKind::Char => match unescape(text) {
                Err((c, at)) => Some(LexicalError {
                    kind: LexicalErrorKind::InvalidEscape(c),
                    span: span.start + at.start..span.start + at.end,
                }),
                Ok(value) if kind == SyntaxKind::Char && value.chars().count() != 1 => {
                    whole(LexicalErrorKind::CharLength)
                }
                Ok(_) => None,
            },
            _ => None,
        };
        Lexed { kind, span, error }
    }
}

impl Iterator for Lexer<'_> {
    type Item = Lexed;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(token) = self.pending.pop_front() {
            return Some(token);
        }

        let result = self.inner.next()?;
        let span = self.inner.span();
        let Ok(kind) = result else {
            return Some(self.unmatched(span.start));
        };
        if kind.is_trivia() {
            return Some(self.token(kind, span));
        }
        let after_dot = std::mem::replace(&mut self.after_dot, kind == SyntaxKind::Dot);
        let text = &self.source[span.clone()];
        let rest = &self.source[span.end..];

        Some(match kind {
            SyntaxKind::Derive if text != "#derive" => self.token(SyntaxKind::Comment, span),
            // `t.0.1` is two tuple indexes, not an index of 0.1. With an
            // exponent it is no index at all, and the parser reports it.
            SyntaxKind::Float if after_dot && !text.contains(['e', 'E']) => {
                let dot = span.start + text.find('.').unwrap_or(text.len());
                let second = self.token(SyntaxKind::Int, dot + 1..span.end);
                self.pending.push_back(self.token(SyntaxKind::Dot, dot..dot + 1));
                self.pending.push_back(second);
                self.token(SyntaxKind::Int, span.start..dot)
            }
            // `<-` only builds a struct when `(` follows; `a<-1` is `a < -1`.
            SyntaxKind::LArrow if !rest.trim_start().starts_with('(') => {
                let middle = span.start + 1;
                self.pending.push_back(self.token(SyntaxKind::Minus, middle..span.end));
                self.token(SyntaxKind::Less, span.start..middle)
            }
            // `>>` is either a shift or the end of nested generics. Only the
            // parser can tell, so mark the first half instead of joining them.
            SyntaxKind::Greater if rest.starts_with('>') => self.token(SyntaxKind::GreaterJoint, span),
            _ => self.token(kind, span),
        })
    }
}

/// The value of an integer literal, if it fits in 64 bits.
pub fn integer(text: &str) -> Option<i64> {
    text.parse().ok()
}

/// The value of a float literal. Parsing one that is too large succeeds and
/// returns infinity.
pub fn float(text: &str) -> Option<f64> {
    text.parse().ok().filter(|n: &f64| n.is_finite())
}

/// The text between a literal's quotes, with its escapes decoded, or else the
/// first bad escape and where it is in `literal`.
pub fn unescape(literal: &str) -> Result<String, (char, Range<usize>)> {
    let mut text = String::new();
    let mut chars = literal[1..literal.len() - 1].char_indices();
    while let Some((at, c)) = chars.next() {
        if c != '\\' {
            text.push(c);
            continue;
        }
        // The token's regex guarantees a character after each backslash.
        let Some((_, escaped)) = chars.next() else {
            break;
        };
        text.push(match escaped {
            'n' => '\n',
            't' => '\t',
            'r' => '\r',
            '0' => '\0',
            '\\' => '\\',
            '"' => '"',
            '\'' => '\'',
            _ => return Err((escaped, at + 1..at + 2 + escaped.len_utf8())),
        });
    }
    Ok(text)
}
