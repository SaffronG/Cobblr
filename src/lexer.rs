use crate::tokens::{LexicalError, LexicalErrorKind, Token};
use logos::Logos;
use std::collections::VecDeque;

/// A (start, token, end) triple, or an error that carries its own span.
pub type SpannedToken = Result<(usize, Token, usize), LexicalError>;

/// Wraps the Logos lexer to handle what depends on a token's surroundings.
pub struct Lexer<'input> {
    source: &'input str,
    inner: logos::SpannedIter<'input, Token>,
    /// Remaining pieces of a token that was split up.
    pending: VecDeque<SpannedToken>,
    after_dot: bool,
}

impl<'input> Lexer<'input> {
    pub fn new(source: &'input str) -> Self {
        Self {
            source,
            inner: Token::lexer(source).spanned(),
            pending: VecDeque::new(),
            after_dot: false,
        }
    }

    /// Turn Logos' catch-all error into a specific one, with a span that covers
    /// only the text worth pointing at.
    fn refine(&self, kind: LexicalErrorKind, span: logos::Span) -> LexicalError {
        if kind != LexicalErrorKind::InvalidToken {
            return LexicalError { kind, span };
        }

        let rest = &self.source[span.start..];
        match rest.chars().next() {
            // Strings end at the line's end, so point no further than that.
            Some('"') => LexicalError {
                kind: LexicalErrorKind::UnterminatedString,
                span: span.start..span.start + rest.lines().next().unwrap_or(rest).len(),
            },
            Some('\'') => LexicalError {
                kind: LexicalErrorKind::UnterminatedChar,
                span: span.start..span.start + 1,
            },
            Some(c) => LexicalError {
                kind: LexicalErrorKind::UnexpectedChar(c),
                span: span.start..span.start + c.len_utf8(),
            },
            None => LexicalError { kind, span },
        }
    }

    /// Integers are lexed as i64, then narrowed when they fit in an i32.
    fn integer(&self, span: logos::Span) -> SpannedToken {
        match self.source[span.clone()].parse::<i64>() {
            Ok(n) => {
                let token = i32::try_from(n).map_or(Token::Int64(n), Token::Int32);
                Ok((span.start, token, span.end))
            }
            Err(_) => Err(LexicalError {
                kind: LexicalErrorKind::IntegerOutOfRange,
                span,
            }),
        }
    }

    /// Strip the quotes from a string literal and decode its escapes.
    fn string(&self, span: logos::Span) -> SpannedToken {
        let text = self.unescape(&span)?;
        Ok((span.start, Token::Str(text), span.end))
    }

    /// A char literal must hold exactly one character, once decoded.
    fn char(&self, span: logos::Span) -> SpannedToken {
        let text = self.unescape(&span)?;
        let mut chars = text.chars();
        match (chars.next(), chars.next()) {
            (Some(c), None) => Ok((span.start, Token::Char(c), span.end)),
            _ => Err(LexicalError {
                kind: LexicalErrorKind::CharLength,
                span,
            }),
        }
    }

    /// The text between a literal's quotes, with its escapes decoded.
    fn unescape(&self, span: &logos::Span) -> Result<String, LexicalError> {
        let start = span.start + 1;
        let mut text = String::new();
        let mut chars = self.source[start..span.end - 1].char_indices();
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
                _ => {
                    let at = start + at;
                    return Err(LexicalError {
                        kind: LexicalErrorKind::InvalidEscape(escaped),
                        span: at..at + 1 + escaped.len_utf8(),
                    });
                }
            });
        }
        Ok(text)
    }
}

impl<'input> Iterator for Lexer<'input> {
    type Item = SpannedToken;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(token) = self.pending.pop_front() {
            return Some(token);
        }

        let (result, span) = self.inner.next()?;
        let token = match result {
            Ok(token) => token,
            Err(kind) => return Some(Err(self.refine(kind, span))),
        };
        let after_dot = std::mem::replace(&mut self.after_dot, token == Token::Dot);
        let rest = &self.source[span.end..];

        Some(match token {
            Token::Int64(_) => self.integer(span),
            Token::Str(_) => self.string(span),
            Token::Char(_) => self.char(span),
            // `t.0.1` is two tuple indexes, not an index of 0.1. With an
            // exponent it is no index at all, and the parser reports it.
            Token::Float64(_) if after_dot && !self.source[span.clone()].contains(['e', 'E']) => {
                let text = &self.source[span.clone()];
                let dot = span.start + text.find('.').unwrap_or(text.len());
                self.pending.push_back(Ok((dot, Token::Dot, dot + 1)));
                self.pending.push_back(self.integer(dot + 1..span.end));
                self.integer(span.start..dot)
            }
            // `<-` only builds a struct when `(` follows; `a<-1` is `a < -1`.
            Token::LArrow if !rest.trim_start().starts_with('(') => {
                let middle = span.start + 1;
                self.pending.push_back(Ok((middle, Token::Minus, span.end)));
                Ok((span.start, Token::Less, middle))
            }
            // `>>` is either a shift or the end of nested generics. Only the
            // parser can tell, so mark the first half instead of joining them.
            Token::Greater if rest.starts_with('>') => {
                Ok((span.start, Token::GreaterJoint, span.end))
            }
            token => Ok((span.start, token, span.end)),
        })
    }
}
