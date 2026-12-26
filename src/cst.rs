//! The concrete syntax tree: every byte of a file, spaces and comments
//! included, in a tree of the grammar's rules.
//!
//! `parser` builds it for any text at all. Where there are syntax errors, parts
//! are missing from their nodes or skipped tokens are in `Error` nodes, so code
//! that reads a tree must expect both. `lower` turns a tree into the AST that
//! the type checker uses, with `Error` where parts are missing.
//!
//! The space and comments before a node are outside it, in its parent, so a
//! node's range starts at its first token and ends at its last.

use crate::ast;
use crate::diagnostics::{Diagnostic, Span};
use crate::lower;
use crate::tokens::SyntaxKind;
use rowan::GreenNode;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Cobblr {}

impl rowan::Language for Cobblr {
    type Kind = SyntaxKind;

    fn kind_from_raw(raw: rowan::SyntaxKind) -> SyntaxKind {
        SyntaxKind::from_raw(raw.0)
    }

    fn kind_to_raw(kind: SyntaxKind) -> rowan::SyntaxKind {
        rowan::SyntaxKind(kind as u16)
    }
}

pub type SyntaxNode = rowan::SyntaxNode<Cobblr>;
pub type SyntaxToken = rowan::SyntaxToken<Cobblr>;

/// The result of parsing a file: always a tree, and what is wrong with it.
pub struct Parse {
    pub green: GreenNode,
    /// In the order of the source, with spans from the file's start.
    pub errors: Vec<Diagnostic>,
    /// Where type errors are not worth reporting, since they may only follow
    /// from syntax errors: at each error, and on the rest of the line after a
    /// token that misleads the parser.
    pub quiet: Vec<Span>,
    /// Whether every `{` has its `}`. If not, the parser guessed where blocks
    /// end, and what is in which scope cannot be trusted.
    pub balanced: bool,
}

impl Parse {
    pub fn syntax(&self) -> SyntaxNode {
        SyntaxNode::new_root(self.green.clone())
    }

    /// The AST, with spans starting at `base`, or the syntax errors.
    pub fn into_ast(self, base: usize) -> Result<ast::Program, Vec<Diagnostic>> {
        let lowered = self.lower(base);
        if lowered.errors.is_empty() {
            Ok(lowered.program)
        } else {
            Err(lowered.errors)
        }
    }

    /// The AST, the syntax errors and the quiet spans, all with spans starting
    /// at `base`. Where there are errors the AST has `Error` in place of what
    /// is missing.
    pub fn lower(self, base: usize) -> Lowered {
        Lowered {
            program: lower::program(&self.syntax(), base),
            errors: self.errors.into_iter().map(|e| e.shifted(base)).collect(),
            quiet: self.quiet.into_iter().map(|s| s.start + base..s.end + base).collect(),
        }
    }
}

/// A file's AST, and what is wrong with it.
pub struct Lowered {
    pub program: ast::Program,
    pub errors: Vec<Diagnostic>,
    /// As in `Parse`.
    pub quiet: Vec<Span>,
}
