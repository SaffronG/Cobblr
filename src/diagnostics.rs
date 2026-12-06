//! Compiler diagnostics, independent of the stage that produced them.
//!
//! A stage builds a `Diagnostic`; `render` draws it against the source.

use crate::tokens::{LexicalError, LexicalErrorKind, Token};
use lalrpop_util::ParseError;
use std::fmt;
use std::ops::Range;

/// Byte offsets into the source, as produced by the lexer.
pub type Span = Range<usize>;

const TAB_WIDTH: usize = 4;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
}

impl fmt::Display for Severity {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str(match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
        })
    }
}

#[derive(Debug, Clone)]
pub struct Label {
    pub span: Span,
    pub message: String,
    /// The primary label marks the error itself; others add context.
    pub primary: bool,
}

#[derive(Debug, Clone)]
pub struct Diagnostic {
    pub severity: Severity,
    pub code: &'static str,
    pub message: String,
    pub labels: Vec<Label>,
    pub notes: Vec<String>,
    pub help: Option<String>,
}

impl Diagnostic {
    pub fn new(severity: Severity, code: &'static str, message: impl Into<String>) -> Self {
        Self {
            severity,
            code,
            message: message.into(),
            labels: Vec::new(),
            notes: Vec::new(),
            help: None,
        }
    }

    pub fn error(code: &'static str, message: impl Into<String>) -> Self {
        Self::new(Severity::Error, code, message)
    }

    pub fn warning(code: &'static str, message: impl Into<String>) -> Self {
        Self::new(Severity::Warning, code, message)
    }

    pub fn primary(self, span: Span, message: impl Into<String>) -> Self {
        self.label(span, message, true)
    }

    pub fn secondary(self, span: Span, message: impl Into<String>) -> Self {
        self.label(span, message, false)
    }

    fn label(mut self, span: Span, message: impl Into<String>, primary: bool) -> Self {
        self.labels.push(Label {
            span,
            message: message.into(),
            primary,
        });
        self
    }

    pub fn note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }

    pub fn help(mut self, help: impl Into<String>) -> Self {
        self.help = Some(help.into());
        self
    }

    pub fn emit(&self, file_name: &str, source: &str) {
        eprint!("{}", self.render(file_name, source));
    }

    pub fn render(&self, file_name: &str, source: &str) -> String {
        let mut out = format!("{}[{}]: {}\n", self.severity, self.code, self.message);

        let mut labels: Vec<(&Label, SourceLine)> = self
            .labels
            .iter()
            .map(|label| (label, SourceLine::at(source, label.span.start)))
            .collect();
        labels.sort_by_key(|(label, _)| label.span.start);

        // The gutter is as wide as the largest line number, so `|` lines up.
        let gutter = labels
            .iter()
            .map(|(_, line)| line.number.to_string().len())
            .max()
            .unwrap_or(1);
        let blank = " ".repeat(gutter);

        let heading = labels.iter().find(|(l, _)| l.primary).or(labels.first());
        if let Some((label, line)) = heading {
            let column = line.column(label.span.start);
            out += &format!("{}--> {}:{}:{}\n", blank, file_name, line.number, column);
            out += &format!("{} |\n", blank);
        }

        let mut previous = None;
        for (label, line) in &labels {
            if previous != Some(line.number) {
                let text = expand_tabs(line.text);
                let row = format!("{:>gutter$} | {}", line.number, text);
                out += row.trim_end();
                out.push('\n');
                previous = Some(line.number);
            }
            let row = format!("{} | {}", blank, line.underline(label));
            out += row.trim_end();
            out.push('\n');
        }

        if !labels.is_empty() && (!self.notes.is_empty() || self.help.is_some()) {
            out += &format!("{} |\n", blank);
        }
        for note in &self.notes {
            out += &format!("{} = note: {}\n", blank, note);
        }
        if let Some(help) = &self.help {
            out += &format!("{} = help: {}\n", blank, help);
        }
        out
    }
}

/// The 1-based line and column of a byte offset.
pub fn line_column(source: &str, offset: usize) -> (usize, usize) {
    let line = SourceLine::at(source, offset);
    (line.number, line.column(offset))
}

/// One line of source and where it starts, without its line ending.
struct SourceLine<'a> {
    number: usize,
    start: usize,
    text: &'a str,
}

impl<'a> SourceLine<'a> {
    fn at(source: &'a str, offset: usize) -> Self {
        let start = source[..offset].rfind('\n').map_or(0, |i| i + 1);
        let end = source[offset..]
            .find('\n')
            .map_or(source.len(), |i| offset + i);
        let text = &source[start..end];
        SourceLine {
            number: source[..start].matches('\n').count() + 1,
            start,
            text: text.strip_suffix('\r').unwrap_or(text),
        }
    }

    /// The part of this line before `offset`, clamped to the line's end.
    fn before(&self, offset: usize) -> &'a str {
        &self.text[..(offset - self.start).min(self.text.len())]
    }

    fn column(&self, offset: usize) -> usize {
        self.before(offset).chars().count() + 1
    }

    /// Carets under a label. A label spanning several lines is cut off at the
    /// end of its first, and an empty one still gets a single caret.
    fn underline(&self, label: &Label) -> String {
        let from = expand_tabs(self.before(label.span.start)).chars().count();
        let to = expand_tabs(self.before(label.span.end)).chars().count();
        let mark = if label.primary { "^" } else { "-" };
        let marks = mark.repeat(to.saturating_sub(from).max(1));
        format!("{}{} {}", " ".repeat(from), marks, label.message)
    }
}

// A terminal's tab stops would put the carets out of line with the source.
fn expand_tabs(text: &str) -> String {
    text.replace('\t', &" ".repeat(TAB_WIDTH))
}

// Error codes: E00xx lexer, E01xx parser. The type checker's are in its file.

impl From<LexicalError> for Diagnostic {
    fn from(err: LexicalError) -> Self {
        let span = err.span;
        match err.kind {
            LexicalErrorKind::UnexpectedChar(c) => {
                // Show the code point too, since some characters are invisible
                // or look like ASCII ones.
                let shown = if c.is_ascii_graphic() {
                    format!("`{}`", c)
                } else {
                    format!("`{}` (U+{:04X})", c.escape_debug(), c as u32)
                };
                Diagnostic::error("E0001", format!("unexpected character {}", shown))
                    .primary(span, "not valid here")
            }
            LexicalErrorKind::UnterminatedString => {
                Diagnostic::error("E0002", "unterminated string")
                    .primary(span, "this string is never closed")
                    .help("add a closing `\"`")
            }
            LexicalErrorKind::UnterminatedChar => {
                Diagnostic::error("E0007", "unterminated character literal")
                    .primary(span, "this `'` is never closed")
                    .help("a character is written `'a'`; text is written in double quotes")
            }
            LexicalErrorKind::CharLength => {
                Diagnostic::error("E0008", "a character literal must hold one character")
                    .primary(span, "not one character")
                    .help("text of any length is written in double quotes: \"abc\"")
            }
            LexicalErrorKind::IntegerOutOfRange => {
                Diagnostic::error("E0003", "integer literal is too large")
                    .primary(span, "does not fit in 64 bits")
                    .note(format!("the largest integer literal is {}", i64::MAX))
            }
            LexicalErrorKind::FloatOutOfRange => {
                Diagnostic::error("E0004", "float literal is too large")
                    .primary(span, "out of range for its type")
            }
            LexicalErrorKind::InvalidEscape(c) => {
                Diagnostic::error("E0006", format!("unknown escape `\\{}`", c.escape_debug()))
                    .primary(span, "not a valid escape")
                    .help("valid escapes are \\n, \\t, \\r, \\0, \\\\, \\\" and \\'")
            }
            LexicalErrorKind::InvalidToken => {
                Diagnostic::error("E0005", "invalid token").primary(span, "not recognized")
            }
        }
    }
}

/// Convert a parser error. `source` is used to quote tokens as they were written.
pub fn from_parse_error(err: ParseError<usize, Token, LexicalError>, source: &str) -> Diagnostic {
    match err {
        ParseError::User { error } => error.into(),
        ParseError::UnrecognizedToken {
            token: (start, _, end),
            expected,
        } => with_expected(
            Diagnostic::error("E0101", format!("unexpected {}", quote(source, start..end)))
                .primary(start..end, "unexpected here"),
            &expected,
        ),
        ParseError::UnrecognizedEof { location, expected } => with_expected(
            Diagnostic::error("E0102", "unexpected end of file")
                .primary(location..location, "the file ends after this"),
            &expected,
        ),
        ParseError::ExtraToken {
            token: (start, _, end),
        } => Diagnostic::error(
            "E0103",
            format!("unexpected extra {}", quote(source, start..end)),
        )
        .primary(start..end, "unexpected here"),
        ParseError::InvalidToken { location } => Diagnostic::error("E0104", "invalid token")
            .primary(location..location, "not recognized"),
    }
}

/// Quote source text in a message, keeping only the first line of a long token.
fn quote(source: &str, span: Span) -> String {
    let text = &source[span];
    match text.split_once('\n') {
        Some((first, _)) => format!("`{}...`", first.trim_end()),
        None => format!("`{}`", text),
    }
}

/// LALRPOP's expected set can be incomplete, so it is worded as a hint and
/// capped rather than presented as the full list of valid tokens.
fn with_expected(diagnostic: Diagnostic, expected: &[String]) -> Diagnostic {
    const MAX_SHOWN: usize = 8;

    let mut names: Vec<String> = Vec::new();
    for terminal in expected {
        let name = terminal_name(terminal);
        if !names.contains(&name) {
            names.push(name);
        }
    }
    if names.is_empty() {
        return diagnostic;
    }

    let mut list = names[..names.len().min(MAX_SHOWN)].join(", ");
    if names.len() > MAX_SHOWN {
        list += &format!(", and {} more", names.len() - MAX_SHOWN);
    }
    diagnostic.note(format!("possible continuations include {}", list))
}

/// LALRPOP reports terminals in quotes, e.g. `"fn"`. The literal terminals are
/// named after types in the grammar, so spell out what they really match.
fn terminal_name(terminal: &str) -> String {
    match terminal.trim_matches('"') {
        "i32" | "i64" => "an integer".to_string(),
        "f64" => "a float".to_string(),
        "string" => "a string".to_string(),
        "identifier" => "an identifier".to_string(),
        ">joint" => "`>`".to_string(),
        other => format!("`{}`", other),
    }
}
