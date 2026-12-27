//! Lowers a concrete syntax tree into the AST, with or without syntax errors.
//!
//! The parser reports an error whenever it leaves out part of a node. Here a
//! missing expression, type or pattern becomes its kind's `Error`, which the
//! type checker accepts anywhere, so the rest of the file is still checked.
//! A declaration without a name is left out, since nothing can refer to it.
//! Tokens the parser skipped, in `Error` nodes, are left out too, except in
//! a list, where an `Error` expression keeps the place of the skipped item.
//! A declaration inside a function, which is an error, is moved out to its
//! module, as the error says to do, so that it and its uses are checked.

use crate::ast::{
    self, AssignOp, BindingKind, BlockKind, DeclKind, ExprKind, Node, Number, ParamMode, PatternKind,
    StmtKind, TypeKind,
};
use crate::cst::{SyntaxNode, SyntaxToken};
use crate::cst::lexer;
use crate::cst::tokens::SyntaxKind::{self, *};
use std::cell::RefCell;
use std::ops::Range;

pub fn program(file: &SyntaxNode, base: usize) -> ast::Program {
    let lower = Lower { base, hoisted: RefCell::new(Vec::new()) };
    ast::Program { decls: lower.module(file) }
}

struct Lower {
    base: usize,
    /// For each module being lowered, the declarations found inside its
    /// functions, to be moved out to it.
    hoisted: RefCell<Vec<Vec<ast::Decl>>>,
}

// --- Finding the parts of a node ---

fn tokens(node: &SyntaxNode) -> impl Iterator<Item = SyntaxToken> {
    node.children_with_tokens()
        .filter_map(|child| child.into_token())
        .filter(|token| !token.kind().is_trivia())
}

fn has(node: &SyntaxNode, kind: SyntaxKind) -> bool {
    tokens(node).any(|t| t.kind() == kind)
}

fn first_token(node: &SyntaxNode) -> SyntaxToken {
    tokens(node).next().expect("the node has a token")
}

fn nodes(node: &SyntaxNode, is: fn(SyntaxKind) -> bool) -> impl Iterator<Item = SyntaxNode> {
    node.children().filter(move |n| is(n.kind()))
}

fn find(node: &SyntaxNode, is: fn(SyntaxKind) -> bool) -> Option<SyntaxNode> {
    nodes(node, is).next()
}

impl Lower {
    fn span(&self, node: &SyntaxNode) -> Range<usize> {
        self.range(node.text_range())
    }

    fn range(&self, range: rowan::TextRange) -> Range<usize> {
        usize::from(range.start()) + self.base..usize::from(range.end()) + self.base
    }

    fn ident(&self, token: &SyntaxToken) -> ast::Ident {
        Node::new(token.text().to_string(), self.range(token.text_range()))
    }

    fn idents(&self, node: &SyntaxNode) -> Vec<ast::Ident> {
        tokens(node).filter(|t| t.kind() == Identifier).map(|t| self.ident(&t)).collect()
    }

    fn name(&self, node: &SyntaxNode) -> Option<ast::Ident> {
        self.idents(node).into_iter().next()
    }

    /// The names in a node where `Some`, `None`, `Ok` and `Err` may name a
    /// variant: an enum's variant, a path, and what follows `::`.
    fn variant_names(&self, node: &SyntaxNode) -> Vec<ast::Ident> {
        tokens(node).filter(|t| t.kind().is_variant_name()).map(|t| self.ident(&t)).collect()
    }

    fn variant_name(&self, node: &SyntaxNode) -> Option<ast::Ident> {
        self.variant_names(node).into_iter().next()
    }

    /// An empty span at the end of `node`, for a part missing from it.
    fn end(&self, node: &SyntaxNode) -> Range<usize> {
        let end = self.span(node).end;
        end..end
    }

    fn error_expr(&self, node: &SyntaxNode) -> ast::Expr {
        Node::new(ExprKind::Error, self.end(node))
    }

    fn error_block(&self, node: &SyntaxNode) -> ast::Block {
        ast::Block::of(self.error_expr(node))
    }
}

// --- Declarations ---

impl Lower {
    fn decls(&self, node: &SyntaxNode) -> Vec<ast::Decl> {
        nodes(node, SyntaxKind::is_decl).filter_map(|d| self.decl(&d)).collect()
    }

    /// The declarations of a file or `mod`, then those moved out of its
    /// functions.
    fn module(&self, node: &SyntaxNode) -> Vec<ast::Decl> {
        self.hoisted.borrow_mut().push(Vec::new());
        let mut decls = self.decls(node);
        decls.extend(self.hoisted.borrow_mut().pop().unwrap_or_default());
        decls
    }

    /// A declaration in a function, which the parser reported.
    fn hoist(&self, node: &SyntaxNode) {
        if let Some(decl) = self.decl(node) {
            if let Some(module) = self.hoisted.borrow_mut().last_mut() {
                module.push(decl);
            }
        }
    }

    /// `None` if a syntax error left out its name, or all that follows `pub`.
    fn decl(&self, node: &SyntaxNode) -> Option<ast::Decl> {
        let span = self.span(node);
        let kind = match node.kind() {
            FnDecl => {
                let name = self.name(node)?;
                let generics = self.generics(node);
                let params = nodes(node, |k| k == ParamList).map(|p| self.params(&p)).collect();
                let ret = self.return_type(node);
                let body = match find(node, |k| k == Block) {
                    Some(block) => self.block(&block),
                    None => self.error_block(node),
                };
                if has(node, Async) {
                    DeclKind::AsyncFunction(name, generics, params, ret, body)
                } else {
                    DeclKind::Function(name, generics, params, ret, body)
                }
            }
            ExternDecl => {
                let params = self.param_list(node);
                DeclKind::Extern(self.name(node)?, params, self.return_type(node))
            }
            StructDecl => {
                let members = nodes(node, |k| k == StructMember).filter_map(|m| self.member(&m)).collect();
                DeclKind::Struct(self.name(node)?, self.generics(node), members)
            }
            EnumDecl => {
                let variants = nodes(node, |k| k == EnumVariant)
                    .filter_map(|v| Some((self.variant_name(&v)?, has(&v, LParen).then(|| self.types(&v)))))
                    .collect();
                DeclKind::Enum(self.name(node)?, self.generics(node), variants)
            }
            TraitDecl => {
                let methods = nodes(node, |k| k == TraitMethod)
                    .filter_map(|m| {
                        let params = self.param_list(&m);
                        Some(ast::TraitMethod::sig(self.name(&m)?, params, self.return_type(&m)))
                    })
                    .collect();
                DeclKind::Trait(self.name(node)?, methods)
            }
            ImplDecl => {
                // Its methods would have no `Self` to be checked against.
                let types = self.types(node);
                let wanted = if has(node, For) { 2 } else { 1 };
                if types.len() != wanted || types.iter().any(|t| matches!(t.kind, TypeKind::Error)) {
                    return None;
                }
                let mut types = types.into_iter();
                let first = types.next()?;
                let generics = self.generics(node);
                let body = self.decls(node);
                match types.next() {
                    Some(target) => DeclKind::ImplTrait(generics, first, target, body),
                    None => DeclKind::Impl(generics, first, body),
                }
            }
            LetDecl => {
                let binding = match find(node, SyntaxKind::is_binding) {
                    Some(binding) => self.binding(&binding),
                    None => Node::new(BindingKind::Wildcard, self.end(node)),
                };
                let ty = find(node, SyntaxKind::is_type).map(|t| self.type_expr(&t));
                let value = self.child_expr(node);
                if has(node, Mut) {
                    DeclKind::LetMut(binding, ty, value)
                } else {
                    DeclKind::Let(binding, ty, value)
                }
            }
            UseDecl => {
                let names = find(node, |k| k == UseNames).map(|n| self.idents(&n));
                DeclKind::Import(self.path(node)?, names)
            }
            ModDecl => DeclKind::Module(self.name(node)?, has(node, LBrace).then(|| self.module(node))),
            PubDecl => DeclKind::Pub(Box::new(self.child_decl(node)?)),
            DeriveDecl => {
                let derived = DeclKind::Derived(self.idents(node), Box::new(self.child_decl(node)?));
                // `#derive(...)` may come before `pub`, which is then outside.
                if has(node, Pub) {
                    DeclKind::Pub(Box::new(Node::new(derived, span.clone())))
                } else {
                    derived
                }
            }
            kind => unreachable!("{:?} is not a declaration", kind),
        };
        Some(Node::new(kind, span))
    }

    fn child_decl(&self, node: &SyntaxNode) -> Option<ast::Decl> {
        self.decl(&find(node, SyntaxKind::is_decl)?)
    }

    fn generics(&self, node: &SyntaxNode) -> Vec<ast::GenericParam> {
        let Some(list) = find(node, |k| k == GenericParams) else {
            return Vec::new();
        };
        nodes(&list, |k| k == GenericParam)
            .filter_map(|p| {
                let mut names = self.idents(&p).into_iter();
                let name = names.next()?;
                Some(ast::GenericParam { name, bounds: names.collect() })
            })
            .collect()
    }

    fn param_list(&self, node: &SyntaxNode) -> Vec<ast::Param> {
        find(node, |k| k == ParamList).map_or_else(Vec::new, |list| self.params(&list))
    }

    /// A parameter whose name is missing is still counted, with an empty
    /// name, so that calls are checked against the right number.
    fn params(&self, list: &SyntaxNode) -> Vec<ast::Param> {
        nodes(list, |k| k == Param)
            .map(|p| ast::Param {
                name: self.name(&p).unwrap_or_else(|| Node::new(String::new(), self.end(&p))),
                ty: find(&p, SyntaxKind::is_type).map(|t| self.type_expr(&t)),
                mode: match (has(&p, And), has(&p, Mut)) {
                    (false, _) => ParamMode::Value,
                    (true, false) => ParamMode::Ref,
                    (true, true) => ParamMode::MutRef,
                },
            })
            .collect()
    }

    fn return_type(&self, node: &SyntaxNode) -> Option<ast::TypeExpr> {
        find(node, |k| k == RetType).map(|r| self.child_type(&r))
    }

    fn member(&self, node: &SyntaxNode) -> Option<ast::StructMember> {
        Some(ast::StructMember {
            name: self.name(node)?,
            ty: self.child_type(node),
            init: find(node, SyntaxKind::is_expr).map(|e| self.expr(&e)),
            public: has(node, Pub),
        })
    }

    /// The `Path` in a node, or `None` if it is missing or ends in `::`.
    fn path(&self, node: &SyntaxNode) -> Option<ast::Path> {
        let path = find(node, |k| k == Path)?;
        if tokens(&path).last().is_none_or(|t| !t.kind().is_variant_name()) {
            return None;
        }
        let mut names = self.variant_names(&path).into_iter();
        let first = ast::Path::Single(names.next()?);
        Some(names.fold(first, |path, name| ast::Path::Nested(Box::new(path), name)))
    }

    /// A name that a syntax error left out binds nothing.
    fn binding(&self, node: &SyntaxNode) -> ast::Binding {
        let name = || self.name(node).map(|n| n.kind);
        let kind = match node.kind() {
            NameBinding => match name() {
                Some(name) if has(node, Mut) => BindingKind::MutName(name),
                Some(name) => BindingKind::Name(name),
                None => BindingKind::Wildcard,
            },
            WildcardBinding => BindingKind::Wildcard,
            TupleBinding => {
                BindingKind::Tuple(nodes(node, SyntaxKind::is_binding).map(|b| self.binding(&b)).collect())
            }
            kind => unreachable!("{:?} is not a binding", kind),
        };
        Node::new(kind, self.span(node))
    }
}

// --- Types ---

impl Lower {
    fn types(&self, node: &SyntaxNode) -> Vec<ast::TypeExpr> {
        nodes(node, SyntaxKind::is_type).map(|t| self.type_expr(&t)).collect()
    }

    fn child_type(&self, node: &SyntaxNode) -> ast::TypeExpr {
        match find(node, SyntaxKind::is_type) {
            Some(ty) => self.type_expr(&ty),
            None => Node::new(TypeKind::Error, self.end(node)),
        }
    }

    fn type_expr(&self, node: &SyntaxNode) -> ast::TypeExpr {
        let kind = match node.kind() {
            NamedType => {
                // A name with the modules it is in is kept as one name.
                let Some(path) = find(node, |k| k == Path).filter(|_| self.path(node).is_some()) else {
                    return Node::new(TypeKind::Error, self.span(node));
                };
                let names: Vec<String> = self.idents(&path).into_iter().map(|id| id.kind).collect();
                let name = Node::new(names.join("::"), self.span(&path));
                match find(node, |k| k == TypeArgs) {
                    Some(args) => TypeKind::Generic(name, self.types(&args)),
                    None => return ast::TypeExpr::named(name),
                }
            }
            RefType if has(node, Mut) => TypeKind::MutableReference(Box::new(self.child_type(node))),
            RefType => TypeKind::Reference(Box::new(self.child_type(node))),
            FnType => TypeKind::Function(self.types(node), self.return_type(node).map(Box::new)),
            SliceType => TypeKind::Slice(Box::new(self.child_type(node))),
            ParenType => self.child_type(node).kind,
            TupleType => TypeKind::Tuple(self.types(node)),
            kind => unreachable!("{:?} is not a type", kind),
        };
        Node::new(kind, self.span(node))
    }
}

// --- Statements ---

impl Lower {
    fn block(&self, node: &SyntaxNode) -> ast::Block {
        let mut statements = Vec::new();
        let mut value = None;
        for child in node.children() {
            match child.kind() {
                // `BlockKind::new` makes the last of these the value.
                IfExpr => {
                    let statement = StmtKind::If(self.if_stmt(&child));
                    statements.push(Node::new(statement, self.span(&child)));
                }
                MatchExpr => {
                    let statement = StmtKind::Match(self.expr(&child));
                    statements.push(Node::new(statement, self.span(&child)));
                }
                kind if kind.is_expr() => value = Some(self.expr(&child)),
                kind if kind.is_decl() && kind != LetDecl => self.hoist(&child),
                _ => statements.extend(self.statement(&child)),
            }
        }
        Node::new(BlockKind::new(statements, value), self.span(node))
    }

    fn child_block(&self, node: &SyntaxNode) -> ast::Block {
        match find(node, |k| k == Block) {
            Some(block) => self.block(&block),
            None => self.error_block(node),
        }
    }

    fn statement(&self, node: &SyntaxNode) -> Option<ast::Stmt> {
        let kind = match node.kind() {
            LetDecl => StmtKind::LetDecl(self.decl(node)?),
            ExprStmt => StmtKind::ExprStmt(self.child_expr(node)),
            AssignStmt => {
                let [target, value] = self.two_exprs(node);
                let op = match first_token(node).kind() {
                    Equals => AssignOp::Assign,
                    PlusEquals => AssignOp::Add,
                    MinusEquals => AssignOp::Sub,
                    StarEquals => AssignOp::Mul,
                    SlashEquals => AssignOp::Div,
                    PercentEquals => AssignOp::Mod,
                    kind => unreachable!("{:?} does not assign", kind),
                };
                StmtKind::Assign { target, op, value }
            }
            ReturnStmt => StmtKind::Return(find(node, SyntaxKind::is_expr).map(|e| self.expr(&e))),
            WhileStmt => StmtKind::While(self.child_expr(node), self.child_block(node)),
            LoopStmt => StmtKind::Loop(self.child_block(node)),
            BreakStmt => StmtKind::Break,
            ContinueStmt => StmtKind::Continue,
            ForStmt => {
                let binding = match find(node, SyntaxKind::is_binding) {
                    Some(binding) => self.binding(&binding),
                    None => Node::new(BindingKind::Wildcard, self.end(node)),
                };
                StmtKind::For(binding, self.child_expr(node), self.child_block(node))
            }
            BlockStmt => StmtKind::Block(self.child_block(node)),
            _ => return None,
        };
        Some(Node::new(kind, self.span(node)))
    }

    fn if_stmt(&self, node: &SyntaxNode) -> ast::IfStmt {
        // The condition may itself be an `if`, so go by order: the condition,
        // the block, then whatever follows `else`. Any may be missing.
        let else_at = tokens(node).find(|t| t.kind() == Else).map(|t| t.text_range().start());
        let parts = node.children().filter(|c| c.kind() != Error);
        let (before, after): (Vec<_>, Vec<_>) =
            parts.partition(|c| else_at.is_none_or(|at| c.text_range().start() < at));
        let mut before = before.into_iter().peekable();
        let cond = before.next_if(|c| c.kind().is_expr());
        let then = before.next_if(|c| c.kind() == Block);
        ast::IfStmt {
            cond: Box::new(cond.map_or_else(|| self.error_expr(node), |c| self.expr(&c))),
            then_branch: then.map_or_else(|| self.error_block(node), |b| self.block(&b)),
            else_branch: else_at.map(|_| {
                let Some(body) = after.into_iter().next() else {
                    return self.error_block(node);
                };
                if body.kind() == Block {
                    return self.block(&body);
                }
                // `else if` is an `else` block holding only the nested `if`.
                let span = self.span(&body);
                let nested = Node::new(StmtKind::If(self.if_stmt(&body)), span.clone());
                Node::new(BlockKind::new(vec![nested], None), span)
            }),
        }
    }
}

// --- Expressions ---

impl Lower {
    /// The expressions in a node. Skipped tokens there were meant as one.
    fn exprs(&self, node: &SyntaxNode) -> Vec<ast::Expr> {
        nodes(node, |k| k.is_expr() || k == Error)
            .map(|e| match e.kind() {
                Error => Node::new(ExprKind::Error, self.span(&e)),
                _ => self.expr(&e),
            })
            .collect()
    }

    fn child_expr(&self, node: &SyntaxNode) -> ast::Expr {
        match find(node, SyntaxKind::is_expr) {
            Some(e) => self.expr(&e),
            None => self.error_expr(node),
        }
    }

    /// Both operands of a binary node, the second `Error` if it is missing.
    fn two_exprs(&self, node: &SyntaxNode) -> [ast::Expr; 2] {
        let mut exprs = nodes(node, SyntaxKind::is_expr).map(|e| self.expr(&e));
        let mut next = || exprs.next().unwrap_or_else(|| self.error_expr(node));
        [next(), next()]
    }

    fn expr(&self, node: &SyntaxNode) -> ast::Expr {
        let child = || Box::new(self.child_expr(node));
        let named = |make: fn(Box<ast::Expr>, ast::Ident) -> ExprKind| match self.name(node) {
            Some(name) => make(child(), name),
            None => ExprKind::Error,
        };
        let kind = match node.kind() {
            Literal => self.literal(&first_token(node)).unwrap_or(ExprKind::Error),
            NameExpr => self.name(node).map_or(ExprKind::Error, |n| ExprKind::Identifier(n.kind)),
            ParenExpr => self.child_expr(node).kind, // spanning its parentheses
            TupleExpr => ExprKind::Tuple(self.exprs(node)),
            ArrayExpr => ExprKind::Array(self.exprs(node)),
            VariantExpr => {
                let variant = first_token(node);
                let value = (variant.kind() != None_).then(child);
                ExprKind::Variant(variant.text().to_string(), value)
            }
            StructExpr => {
                let fields = nodes(node, |k| k == FieldInit)
                    .filter_map(|f| Some((self.name(&f)?, self.child_expr(&f))))
                    .collect();
                match self.name(node) {
                    Some(name) => ExprKind::StructLit(name, fields),
                    None => ExprKind::Error,
                }
            }
            ClosureExpr => {
                let params = self.param_list(node);
                ExprKind::Closure(params, Box::new(self.body(node)), has(node, Move))
            }
            IfExpr => ExprKind::If(Box::new(self.if_stmt(node))),
            MatchExpr => ExprKind::Match {
                value: child(),
                arms: nodes(node, |k| k == MatchArm).map(|arm| self.match_arm(&arm)).collect(),
            },
            BinaryExpr => {
                let [l, r] = self.two_exprs(node).map(Box::new);
                binary(first_token(node).kind())(l, r)
            }
            CastExpr => {
                let ty = match self.name(node) {
                    Some(name) => ast::TypeExpr::named(name),
                    None => Node::new(TypeKind::Error, self.end(node)),
                };
                ExprKind::Cast(child(), ty)
            }
            NegExpr => ExprKind::Neg(child()),
            NotExpr => ExprKind::Not(child()),
            DerefExpr => ExprKind::Deref(child()),
            AwaitExpr => ExprKind::Await(child()),
            RefExpr if has(node, Mut) => ExprKind::MutReference(child()),
            RefExpr => ExprKind::Reference(child()),
            ScopeExpr => match self.variant_name(node) {
                Some(name) => ExprKind::FieldAccess(child(), name),
                None => ExprKind::Error,
            },
            FieldExpr => named(ExprKind::DotAccess),
            TupleIndexExpr => {
                let index = tokens(node).find(|t| t.kind() == Int).and_then(|t| t.text().parse().ok());
                match index {
                    Some(index) => ExprKind::TupleIndex(child(), index),
                    None => ExprKind::Error,
                }
            }
            IndexExpr => {
                let [value, index] = self.two_exprs(node).map(Box::new);
                ExprKind::Index(value, index)
            }
            SliceExpr => match find(node, |k| k == OpenRange) {
                Some(range) => ExprKind::Index(child(), Box::new(self.open_range(&range))),
                None => ExprKind::Error,
            },
            CallExpr => {
                let args = find(node, |k| k == ArgList).map_or_else(Vec::new, |list| self.exprs(&list));
                ExprKind::Call(child(), args)
            }
            TryExpr => ExprKind::Try(child()),
            kind => unreachable!("{:?} is not an expression", kind),
        };
        Node::new(kind, self.span(node))
    }

    /// `None` if the lexer rejected it.
    fn literal(&self, token: &SyntaxToken) -> Option<ExprKind> {
        Some(match token.kind() {
            Str => ExprKind::String(text(token)?),
            Char => ExprKind::Char(character(token)?),
            True => ExprKind::Bool(true),
            False => ExprKind::Bool(false),
            _ => ExprKind::Number(number(token)?),
        })
    }

    fn open_range(&self, node: &SyntaxNode) -> ast::Expr {
        let end = find(node, SyntaxKind::is_expr);
        let dots = first_token(node);
        let (start, end) = match end {
            Some(e) if e.text_range().start() < dots.text_range().start() => (Some(e), None),
            end => (None, end),
        };
        let lower = |e: Option<SyntaxNode>| e.map(|e| Box::new(self.expr(&e)));
        let kind = ExprKind::OpenRange(lower(start), lower(end), dots.kind() == DotDotEquals);
        Node::new(kind, self.span(node))
    }

    /// The body of a closure or match arm: a block, or else an expression.
    fn body(&self, node: &SyntaxNode) -> ast::Block {
        match find(node, |k| k == Block) {
            Some(block) => self.block(&block),
            None => ast::Block::of(self.child_expr(node)),
        }
    }

    fn match_arm(&self, node: &SyntaxNode) -> ast::MatchArm {
        ast::MatchArm {
            pattern: self.child_pattern(node),
            guard: find(node, |k| k == Guard).map(|g| self.child_expr(&g)),
            body: self.body(node),
        }
    }
}

// --- Patterns ---

impl Lower {
    fn patterns(&self, node: &SyntaxNode) -> Vec<ast::Pattern> {
        nodes(node, SyntaxKind::is_pattern).map(|p| self.pattern(&p)).collect()
    }

    fn child_pattern(&self, node: &SyntaxNode) -> ast::Pattern {
        match find(node, SyntaxKind::is_pattern) {
            Some(pattern) => self.pattern(&pattern),
            None => Node::new(PatternKind::Error, self.end(node)),
        }
    }

    fn pattern(&self, node: &SyntaxNode) -> ast::Pattern {
        let kind = match node.kind() {
            WildcardPattern => PatternKind::Wildcard,
            LiteralPattern => self.literal_pattern(node).unwrap_or(PatternKind::Error),
            PathPattern => self.path(node).map_or(PatternKind::Error, PatternKind::Path),
            VariantPattern => match self.path(node) {
                Some(path) => PatternKind::Variant(path, self.patterns(node)),
                None => PatternKind::Error,
            },
            BuiltinPattern => {
                let name = first_token(node);
                if name.kind() == None_ {
                    PatternKind::None
                } else {
                    let mut patterns = self.patterns(node);
                    if patterns.is_empty() {
                        patterns.push(Node::new(PatternKind::Error, self.end(node)));
                    }
                    PatternKind::Variant(ast::Path::Single(self.ident(&name)), patterns)
                }
            }
            ParenPattern => self.child_pattern(node).kind,
            TuplePattern => PatternKind::Tuple(self.patterns(node)),
            ClosurePattern => PatternKind::Expr(self.child_expr(node)),
            OrPattern => PatternKind::Or(self.patterns(node)),
            kind => unreachable!("{:?} is not a pattern", kind),
        };
        Node::new(kind, self.span(node))
    }

    /// `None` if the lexer rejected it, or a number is missing after `-`.
    fn literal_pattern(&self, node: &SyntaxNode) -> Option<PatternKind> {
        let token = first_token(node);
        Some(match token.kind() {
            Minus => PatternKind::Number(number(&tokens(node).nth(1)?)?.negated()),
            Str => PatternKind::String(text(&token)?),
            Char => PatternKind::Char(character(&token)?),
            True => PatternKind::Bool(true),
            False => PatternKind::Bool(false),
            _ => PatternKind::Number(number(&token)?),
        })
    }
}

// --- Tokens ---

// Each is `None` where the lexer reported an error.

/// Integers are i32 when they fit, or else i64.
fn number(token: &SyntaxToken) -> Option<Number> {
    match token.kind() {
        Float => lexer::float(token.text()).map(Number::Float64),
        Int => {
            let n = lexer::integer(token.text())?;
            Some(i32::try_from(n).map_or(Number::Int64(n), Number::Int32))
        }
        _ => None,
    }
}

fn text(token: &SyntaxToken) -> Option<String> {
    lexer::unescape(token.text()).ok()
}

fn character(token: &SyntaxToken) -> Option<char> {
    text(token)?.chars().next()
}

fn binary(op: SyntaxKind) -> fn(Box<ast::Expr>, Box<ast::Expr>) -> ExprKind {
    match op {
        PipeForward => ExprKind::Pipe,
        DotDot => ExprKind::Range,
        DotDotEquals => ExprKind::RangeInclusive,
        OrOr => ExprKind::LogicalOr,
        AndAnd => ExprKind::LogicalAnd,
        EqualEqual => ExprKind::Equal,
        NotEqual => ExprKind::NotEqual,
        Less => ExprKind::Less,
        LessEqual => ExprKind::LessEq,
        Greater => ExprKind::Greater,
        GreaterEqual => ExprKind::GreaterEq,
        Pipe => ExprKind::Or,
        Carat => ExprKind::Xor,
        And => ExprKind::And,
        Shl => ExprKind::Shl,
        GreaterJoint => ExprKind::Shr,
        Plus => ExprKind::Add,
        Minus => ExprKind::Sub,
        PlusPlus => ExprKind::Concat,
        Star => ExprKind::Mul,
        Slash => ExprKind::Div,
        Percent => ExprKind::Mod,
        _ => unreachable!("{:?} is not a binary operator", op),
    }
}
