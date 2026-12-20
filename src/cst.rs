//! The concrete syntax tree: every byte of a file, spaces and comments
//! included, in a tree of the grammar's rules.
//!
//! `parser` builds it for any text at all. Where there are syntax errors, parts
//! are missing from their nodes or skipped tokens are in `Error` nodes, so code
//! that reads a tree must expect both. `lower` turns a tree without errors into
//! the AST that the type checker uses.
//!
//! The space and comments before a node are outside it, in its parent, so a
//! node's range starts at its first token and ends at its last.

use crate::ast;
use crate::diagnostics::Diagnostic;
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
}

impl Parse {
    pub fn syntax(&self) -> SyntaxNode {
        SyntaxNode::new_root(self.green.clone())
    }

    /// The AST, with spans starting at `base`, or the syntax errors.
    pub fn into_ast(self, base: usize) -> Result<ast::Program, Vec<Diagnostic>> {
        if self.errors.is_empty() {
            Ok(lower::program(&self.syntax(), base))
        } else {
            Err(self.errors.into_iter().map(|e| e.shifted(base)).collect())
        }
    }
}
