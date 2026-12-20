//! Lowers a concrete syntax tree without errors into the AST.
//!
//! The parser reports an error whenever it leaves out part of a node, so here
//! every part that the grammar requires is there.

use crate::ast::{
    self, AssignOp, BindingKind, BlockKind, DeclKind, ExprKind, Node, Number, ParamMode, PatternKind,
    StmtKind, TypeKind,
};
use crate::cst::{SyntaxNode, SyntaxToken};
use crate::lexer;
use crate::tokens::SyntaxKind::{self, *};
use std::ops::Range;

/// Lower a `SourceFile`, whose spans start at `base`.
pub fn program(file: &SyntaxNode, base: usize) -> ast::Program {
    ast::Program { decls: Lower { base }.decls(file) }
}

struct Lower {
    base: usize,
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

/// A part that the grammar requires.
fn need(node: &SyntaxNode, is: fn(SyntaxKind) -> bool) -> SyntaxNode {
    find(node, is).unwrap_or_else(|| panic!("a part is missing from {:?}", node))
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

    /// The names directly in a node.
    fn idents(&self, node: &SyntaxNode) -> Vec<ast::Ident> {
        tokens(node).filter(|t| t.kind() == Identifier).map(|t| self.ident(&t)).collect()
    }

    fn name(&self, node: &SyntaxNode) -> ast::Ident {
        self.idents(node).into_iter().next().expect("the node has a name")
    }
}

// --- Declarations ---

impl Lower {
    fn decls(&self, node: &SyntaxNode) -> Vec<ast::Decl> {
        nodes(node, SyntaxKind::is_decl).map(|d| self.decl(&d)).collect()
    }

    fn decl(&self, node: &SyntaxNode) -> ast::Decl {
        let span = self.span(node);
        let kind = match node.kind() {
            FnDecl => {
                let name = self.name(node);
                let generics = self.generics(node);
                let params = nodes(node, |k| k == ParamList).map(|p| self.params(&p)).collect();
                let ret = self.return_type(node);
                let body = self.block(&need(node, |k| k == Block));
                if has(node, Async) {
                    DeclKind::AsyncFunction(name, generics, params, ret, body)
                } else {
                    DeclKind::Function(name, generics, params, ret, body)
                }
            }
            ExternDecl => {
                let params = self.params(&need(node, |k| k == ParamList));
                DeclKind::Extern(self.name(node), params, self.return_type(node))
            }
            StructDecl => {
                let members = nodes(node, |k| k == StructMember).map(|m| self.member(&m)).collect();
                DeclKind::Struct(self.name(node), self.generics(node), members)
            }
            EnumDecl => {
                let variants = nodes(node, |k| k == EnumVariant)
                    .map(|v| (self.name(&v), has(&v, LParen).then(|| self.types(&v))))
                    .collect();
                DeclKind::Enum(self.name(node), self.generics(node), variants)
            }
            TraitDecl => {
                let methods = nodes(node, |k| k == TraitMethod)
                    .map(|m| {
                        let params = self.params(&need(&m, |k| k == ParamList));
                        ast::TraitMethod::sig(self.name(&m), params, self.return_type(&m))
                    })
                    .collect();
                DeclKind::Trait(self.name(node), methods)
            }
            ImplDecl => {
                let mut types = self.types(node).into_iter();
                let first = types.next().expect("an impl has a type");
                let generics = self.generics(node);
                let body = self.decls(node);
                match types.next() {
                    Some(target) => DeclKind::ImplTrait(generics, first, target, body),
                    None => DeclKind::Impl(generics, first, body),
                }
            }
            LetDecl => {
                let binding = self.binding(&need(node, SyntaxKind::is_binding));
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
                DeclKind::Import(self.path(node), names)
            }
            ModDecl => DeclKind::Module(self.name(node), has(node, LBrace).then(|| self.decls(node))),
            PubDecl => DeclKind::Pub(Box::new(self.child_decl(node))),
            DeriveDecl => {
                let derived = DeclKind::Derived(self.idents(node), Box::new(self.child_decl(node)));
                // `#derive(...)` may come before `pub`, which is then outside.
                if has(node, Pub) {
                    DeclKind::Pub(Box::new(Node::new(derived, span.clone())))
                } else {
                    derived
                }
            }
            kind => unreachable!("{:?} is not a declaration", kind),
        };
        Node::new(kind, span)
    }

    fn child_decl(&self, node: &SyntaxNode) -> ast::Decl {
        self.decl(&need(node, SyntaxKind::is_decl))
    }

    fn generics(&self, node: &SyntaxNode) -> Vec<ast::GenericParam> {
        let Some(list) = find(node, |k| k == GenericParams) else {
            return Vec::new();
        };
        nodes(&list, |k| k == GenericParam)
            .map(|p| {
                let mut names = self.idents(&p);
                let name = names.remove(0);
                ast::GenericParam { name, bounds: names }
            })
            .collect()
    }

    fn params(&self, list: &SyntaxNode) -> Vec<ast::Param> {
        nodes(list, |k| k == Param)
            .map(|p| ast::Param {
                name: self.name(&p),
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

    fn member(&self, node: &SyntaxNode) -> ast::StructMember {
        ast::StructMember {
            name: self.name(node),
            ty: self.child_type(node),
            init: find(node, SyntaxKind::is_expr).map(|e| self.expr(&e)),
            public: has(node, Pub),
        }
    }

    /// The `Path` in a node.
    fn path(&self, node: &SyntaxNode) -> ast::Path {
        let mut names = self.idents(&need(node, |k| k == Path)).into_iter();
        let first = ast::Path::Single(names.next().expect("a path has a name"));
        names.fold(first, |path, name| ast::Path::Nested(Box::new(path), name))
    }

    fn binding(&self, node: &SyntaxNode) -> ast::Binding {
        let kind = match node.kind() {
            NameBinding if has(node, Mut) => BindingKind::MutName(self.name(node).kind),
            NameBinding => BindingKind::Name(self.name(node).kind),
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
        self.type_expr(&need(node, SyntaxKind::is_type))
    }

    fn type_expr(&self, node: &SyntaxNode) -> ast::TypeExpr {
        let kind = match node.kind() {
            NamedType => {
                // A name with the modules it is in is kept as one name.
                let path = need(node, |k| k == Path);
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
                _ => statements.push(self.statement(&child)),
            }
        }
        Node::new(BlockKind::new(statements, value), self.span(node))
    }

    fn child_block(&self, node: &SyntaxNode) -> ast::Block {
        self.block(&need(node, |k| k == Block))
    }

    fn statement(&self, node: &SyntaxNode) -> ast::Stmt {
        let kind = match node.kind() {
            LetDecl => StmtKind::LetDecl(self.decl(node)),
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
                let binding = self.binding(&need(node, SyntaxKind::is_binding));
                StmtKind::For(binding, self.child_expr(node), self.child_block(node))
            }
            BlockStmt => StmtKind::Block(self.child_block(node)),
            kind => unreachable!("{:?} is not a statement", kind),
        };
        Node::new(kind, self.span(node))
    }

    fn if_stmt(&self, node: &SyntaxNode) -> ast::IfStmt {
        // The condition may itself be an `if`, so go by order.
        let mut parts = node.children();
        let mut next = || parts.next();
        let cond = next().expect("an if has a condition");
        let then = next().expect("an if has a block");
        ast::IfStmt {
            cond: Box::new(self.expr(&cond)),
            then_branch: self.block(&then),
            else_branch: next().map(|body| {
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
    fn exprs(&self, node: &SyntaxNode) -> Vec<ast::Expr> {
        nodes(node, SyntaxKind::is_expr).map(|e| self.expr(&e)).collect()
    }

    fn child_expr(&self, node: &SyntaxNode) -> ast::Expr {
        self.expr(&need(node, SyntaxKind::is_expr))
    }

    fn two_exprs(&self, node: &SyntaxNode) -> [ast::Expr; 2] {
        self.exprs(node).try_into().expect("the node has two expressions")
    }

    fn expr(&self, node: &SyntaxNode) -> ast::Expr {
        let child = || Box::new(self.child_expr(node));
        let kind = match node.kind() {
            Literal => self.literal(&first_token(node)),
            NameExpr => ExprKind::Identifier(self.name(node).kind),
            ParenExpr => self.child_expr(node).kind, // spanning its parentheses
            TupleExpr => ExprKind::Tuple(self.exprs(node)),
            ArrayExpr => ExprKind::Array(self.exprs(node)),
            VariantExpr => {
                let value = find(node, SyntaxKind::is_expr).map(|e| Box::new(self.expr(&e)));
                ExprKind::Variant(first_token(node).text().to_string(), value)
            }
            StructExpr => {
                let fields = nodes(node, |k| k == FieldInit)
                    .map(|f| (self.name(&f), self.child_expr(&f)))
                    .collect();
                ExprKind::StructLit(self.name(node), fields)
            }
            ClosureExpr => {
                let params = self.params(&need(node, |k| k == ParamList));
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
            CastExpr => ExprKind::Cast(child(), ast::TypeExpr::named(self.name(node))),
            NegExpr => ExprKind::Neg(child()),
            NotExpr => ExprKind::Not(child()),
            DerefExpr => ExprKind::Deref(child()),
            AwaitExpr => ExprKind::Await(child()),
            RefExpr if has(node, Mut) => ExprKind::MutReference(child()),
            RefExpr => ExprKind::Reference(child()),
            ScopeExpr => ExprKind::FieldAccess(child(), self.name(node)),
            FieldExpr => ExprKind::DotAccess(child(), self.name(node)),
            TupleIndexExpr => {
                let index = tokens(node).find(|t| t.kind() == Int).expect("a tuple index has a number");
                ExprKind::TupleIndex(child(), index.text().parse().expect("the parser checked it"))
            }
            IndexExpr => {
                let [value, index] = self.two_exprs(node).map(Box::new);
                ExprKind::Index(value, index)
            }
            SliceExpr => {
                let range = self.open_range(&need(node, |k| k == OpenRange));
                ExprKind::Index(child(), Box::new(range))
            }
            CallExpr => ExprKind::Call(child(), self.exprs(&need(node, |k| k == ArgList))),
            TryExpr => ExprKind::Try(child()),
            kind => unreachable!("{:?} is not an expression", kind),
        };
        Node::new(kind, self.span(node))
    }

    fn literal(&self, token: &SyntaxToken) -> ExprKind {
        match token.kind() {
            Str => ExprKind::String(text(token)),
            Char => ExprKind::Char(character(token)),
            True => ExprKind::Bool(true),
            False => ExprKind::Bool(false),
            _ => ExprKind::Number(number(token)),
        }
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
        self.pattern(&need(node, SyntaxKind::is_pattern))
    }

    fn pattern(&self, node: &SyntaxNode) -> ast::Pattern {
        let kind = match node.kind() {
            WildcardPattern => PatternKind::Wildcard,
            LiteralPattern => {
                let token = first_token(node);
                match token.kind() {
                    Minus => {
                        let digits = tokens(node).nth(1).expect("a number follows the minus");
                        PatternKind::Number(number(&digits).negated())
                    }
                    Str => PatternKind::String(text(&token)),
                    Char => PatternKind::Char(character(&token)),
                    True => PatternKind::Bool(true),
                    False => PatternKind::Bool(false),
                    _ => PatternKind::Number(number(&token)),
                }
            }
            PathPattern => PatternKind::Path(self.path(node)),
            VariantPattern => PatternKind::Variant(self.path(node), self.patterns(node)),
            BuiltinPattern => {
                let name = first_token(node);
                if name.kind() == None_ {
                    PatternKind::None
                } else {
                    PatternKind::Variant(ast::Path::Single(self.ident(&name)), self.patterns(node))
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
}

// --- Tokens ---

/// Integers are i32 when they fit, or else i64.
fn number(token: &SyntaxToken) -> Number {
    if token.kind() == Float {
        return Number::Float64(lexer::float(token.text()).expect("the lexer checked it"));
    }
    let n = lexer::integer(token.text()).expect("the lexer checked it");
    i32::try_from(n).map_or(Number::Int64(n), Number::Int32)
}

fn text(token: &SyntaxToken) -> String {
    lexer::unescape(token.text()).expect("the lexer checked it")
}

fn character(token: &SyntaxToken) -> char {
    text(token).chars().next().expect("the lexer checked it")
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
