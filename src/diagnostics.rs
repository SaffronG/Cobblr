//! Compiler diagnostics, independent of the stage that produced them.
//!
//! A stage builds a `Diagnostic`; `render` draws it against the source.

use crate::tokens::{LexicalError, LexicalErrorKind};
use std::fmt;
use std::io::IsTerminal;
use std::ops::Range;
use std::sync::OnceLock;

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

    /// Where the error itself is, if it is anywhere.
    pub fn primary_span(&self) -> Option<Span> {
        self.labels.iter().find(|l| l.primary).map(|l| l.span.clone())
    }

    /// The same, with every span moved `by` bytes on.
    pub fn shifted(mut self, by: usize) -> Self {
        for label in &mut self.labels {
            label.span = label.span.start + by..label.span.end + by;
        }
        self
    }

    /// Print it to stderr, in color if that is a terminal.
    pub fn emit(&self, sources: &SourceMap) {
        eprint!("{}", self.draw(sources, Palette::for_stderr()));
    }

    /// Draw it against the files its spans are in. Labels in another file
    /// than the primary one get a heading of their own.
    pub fn render(&self, sources: &SourceMap) -> String {
        self.draw(sources, Palette::PLAIN)
    }

    fn draw(&self, sources: &SourceMap, palette: Palette) -> String {
        let severity = palette.severity(self.severity);
        let mut out = format!(
            "{}[{}]: {}\n",
            palette.paint(severity, &self.severity.to_string()),
            palette.paint(palette.code, self.code),
            self.message
        );

        // Each label, made relative to its file.
        let located: Vec<(Label, &SourceFile)> = self
            .labels
            .iter()
            .map(|label| {
                let file = sources.file(label.span.start);
                let local = Label {
                    span: label.span.start - file.base..label.span.end.max(label.span.start) - file.base,
                    ..label.clone()
                };
                (local, file)
            })
            .collect();
        let main_file = located
            .iter()
            .find(|(l, _)| l.primary)
            .or(located.first())
            .map(|(_, f)| f.base);
        let (here, elsewhere): (Vec<_>, Vec<_>) =
            located.iter().partition(|(_, f)| Some(f.base) == main_file);
        let file_name = here.first().map_or("", |(_, f)| f.name.as_str());

        let mut labels: Vec<(&Label, SourceLine)> = here
            .iter()
            .map(|(label, file)| (label, SourceLine::at(&file.text, label.span.start)))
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
            out += &format!("{} | {}\n", blank, line.underline(label, palette.label(label, severity)));
        }

        for (label, file) in &elsewhere {
            let line = SourceLine::at(&file.text, label.span.start);
            out += &format!("{}::: {}:{}:{}\n", blank, file.name, line.number, line.column(label.span.start));
            out += &format!("{} |\n", blank);
            let row = format!("{:>gutter$} | {}", line.number, expand_tabs(line.text));
            out += row.trim_end();
            out.push('\n');
            out += &format!("{} | {}\n", blank, line.underline(label, palette.label(label, severity)));
        }

        if !labels.is_empty() && (!self.notes.is_empty() || self.help.is_some()) {
            out += &format!("{} |\n", blank);
        }
        for note in &self.notes {
            out += &format!("{} = note: {}\n", blank, note);
        }
        if let Some(help) = &self.help {
            out += &format!("{} = {}\n", blank, palette.paint(palette.help, &format!("help: {}", help)));
        }
        out
    }
}

/// The word `error`, for a message of the driver's own, in red on a terminal.
pub fn error_word() -> String {
    let palette = Palette::for_stderr();
    palette.paint(palette.error, "error")
}

/// The colors of a diagnostic's parts, as ANSI escape codes. Each is empty
/// when not writing to a terminal.
#[derive(Clone, Copy)]
struct Palette {
    error: &'static str,
    warning: &'static str,
    code: &'static str,
    help: &'static str,
    reset: &'static str,
}

impl Palette {
    const PLAIN: Palette = Palette { error: "", warning: "", code: "", help: "", reset: "" };

    const COLOR: Palette = Palette {
        error: "\x1b[1;31m",          // bold red
        warning: "\x1b[1;38;5;208m",  // bold orange, from the 256 colors
        code: "\x1b[33m",             // yellow
        help: "\x1b[94m",             // light blue
        reset: "\x1b[0m",
    };

    /// In color if stderr is a terminal. `NO_COLOR` turns colors off and
    /// `CLICOLOR_FORCE` on, as is usual: https://no-color.org.
    fn for_stderr() -> Palette {
        static COLORED: OnceLock<bool> = OnceLock::new();
        let colored = *COLORED.get_or_init(|| {
            let set = |name: &str| std::env::var_os(name).is_some_and(|v| !v.is_empty() && v != "0");
            if set("NO_COLOR") {
                return false;
            }
            (set("CLICOLOR_FORCE") || std::io::stderr().is_terminal()) && console::enable_colors()
        });
        if colored { Palette::COLOR } else { Palette::PLAIN }
    }

    fn severity(&self, severity: Severity) -> &'static str {
        match severity {
            Severity::Error => self.error,
            Severity::Warning => self.warning,
        }
    }

    /// A primary label has its diagnostic's color, and others none.
    fn label(&self, label: &Label, severity: &'static str) -> (&'static str, &'static str) {
        if label.primary { (severity, self.reset) } else { ("", "") }
    }

    fn paint(&self, color: &'static str, text: &str) -> String {
        if color.is_empty() {
            return text.to_string();
        }
        format!("{}{}{}", color, text, self.reset)
    }
}

/// Windows' console shows escape codes as text unless told otherwise. Newer
/// terminals are told already; telling them again does no harm.
#[cfg(windows)]
mod console {
    use std::ffi::c_void;

    const STD_ERROR_HANDLE: u32 = -12i32 as u32;
    const ENABLE_VIRTUAL_TERMINAL_PROCESSING: u32 = 0x0004;

    #[link(name = "kernel32")]
    extern "system" {
        fn GetStdHandle(which: u32) -> *mut c_void;
        fn GetConsoleMode(console: *mut c_void, mode: *mut u32) -> i32;
        fn SetConsoleMode(console: *mut c_void, mode: u32) -> i32;
    }

    /// Whether escape codes will show as colors.
    pub fn enable_colors() -> bool {
        // SAFETY: the handle comes from the system, and is checked before use;
        // `mode` is a valid place for the mode to be written.
        unsafe {
            let console = GetStdHandle(STD_ERROR_HANDLE);
            let mut mode = 0;
            if console.is_null() || console as isize == -1 || GetConsoleMode(console, &mut mode) == 0 {
                return false;
            }
            SetConsoleMode(console, mode | ENABLE_VIRTUAL_TERMINAL_PROCESSING) != 0
        }
    }
}

#[cfg(not(windows))]
mod console {
    pub fn enable_colors() -> bool {
        true
    }
}

/// A file of source, and where its offsets start among all the files'.
#[derive(Debug, Clone)]
pub struct SourceFile {
    pub name: String,
    pub text: String,
    pub base: usize,
}

/// Every file a program is made of. Each has its own range of offsets, so
/// that a span says which file it is in.
#[derive(Debug, Clone, Default)]
pub struct SourceMap {
    files: Vec<SourceFile>,
}

impl SourceMap {
    /// A map of one file, starting at offset 0.
    pub fn single(name: &str, text: &str) -> Self {
        let mut map = SourceMap::default();
        map.add(name, text);
        map
    }

    /// Add a file, returning the offset its spans start at. A gap after the
    /// last keeps a span at a file's very end in that file.
    pub fn add(&mut self, name: &str, text: &str) -> usize {
        let base = self.files.last().map_or(0, |f| f.base + f.text.len() + 1);
        self.files.push(SourceFile {
            name: name.to_string(),
            text: text.to_string(),
            base,
        });
        base
    }

    /// The file an offset is in.
    pub fn file(&self, offset: usize) -> &SourceFile {
        let index = self.files.partition_point(|f| f.base <= offset).saturating_sub(1);
        &self.files[index]
    }

    /// The file, line and column of an offset.
    pub fn locate(&self, offset: usize) -> (&str, usize, usize) {
        let file = self.file(offset);
        let (line, column) = line_column(&file.text, offset - file.base);
        (&file.name, line, column)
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

    /// Carets under a label, and its message, between `color`'s escape
    /// codes. A label spanning several lines is cut off at the end of its
    /// first, and an empty one still gets a single caret.
    fn underline(&self, label: &Label, (color, reset): (&str, &str)) -> String {
        let from = expand_tabs(self.before(label.span.start)).chars().count();
        let to = expand_tabs(self.before(label.span.end)).chars().count();
        let mark = if label.primary { "^" } else { "-" };
        let marks = mark.repeat(to.saturating_sub(from).max(1));
        let text = format!("{} {}", marks, label.message);
        format!("{}{}{}{}", " ".repeat(from), color, text.trim_end(), reset)
    }
}

// A terminal's tab stops would put the carets out of line with the source.
fn expand_tabs(text: &str) -> String {
    text.replace('\t', &" ".repeat(TAB_WIDTH))
}

// Error codes: E00xx lexer, E01xx parser (in its file). The type checker's are in its file.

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
        }
    }
}

/// Quote source text in a message, keeping only the first line of a long token.
pub fn quote(source: &str, span: Span) -> String {
    let text = &source[span];
    match text.split_once('\n') {
        Some((first, _)) => format!("`{}...`", first.trim_end()),
        None => format!("`{}`", text),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample(diagnostic: Diagnostic, palette: Palette) -> String {
        let sources = SourceMap::single("a.cblr", "fn main() {\n    let x: bool = 1;\n}\n");
        diagnostic.draw(&sources, palette)
    }

    fn mismatch() -> Diagnostic {
        Diagnostic::error("E0214", "expected `bool`, found `i64`")
            .primary(30..31, "this is `i64`")
            .secondary(19..23, "expected because of this")
            .help("write `true` or `false`")
    }

    #[test]
    fn plain_has_no_escape_codes() {
        let plain = sample(mismatch(), Palette::PLAIN);
        assert!(!plain.contains('\x1b'));
        assert_eq!(plain, mismatch().render(&SourceMap::single("a.cblr", "fn main() {\n    let x: bool = 1;\n}\n")));
    }

    #[test]
    fn each_part_has_its_color() {
        let colored = sample(mismatch(), Palette::COLOR);
        let (red, yellow, blue, reset) = ("\x1b[1;31m", "\x1b[33m", "\x1b[94m", "\x1b[0m");
        assert!(colored.starts_with(&format!("{red}error{reset}[{yellow}E0214{reset}]: expected")));
        assert!(colored.contains(&format!("{red}^ this is `i64`{reset}\n")));
        // A secondary label is not colored.
        assert!(colored.contains("---- expected because of this\n"));
        assert!(colored.contains(&format!("= {blue}help: write `true` or `false`{reset}\n")));
        // Without the codes, it is the plain text.
        let stripped = colored.replace(red, "").replace(yellow, "").replace(blue, "").replace(reset, "");
        assert_eq!(stripped, sample(mismatch(), Palette::PLAIN));
    }

    #[test]
    fn warnings_are_orange() {
        let warning = Diagnostic::warning("W0001", "unused").primary(20..21, "never read");
        let colored = sample(warning, Palette::COLOR);
        assert!(colored.starts_with("\x1b[1;38;5;208mwarning\x1b[0m["));
        assert!(colored.contains("\x1b[1;38;5;208m^ never read\x1b[0m"));
    }
}
