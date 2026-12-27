//! A recursive descent parser that builds the concrete syntax tree.
//!
//! It never gives up. On a syntax error it reports what is missing, skips as
//! little as it can into an `Error` node, and carries on, so one mistake does
//! not hide the next. Two rules keep one mistake from being reported twice:
//! each token gets at most one error, and none is reported right after a token
//! the lexer already complained about.
//!
//! Each rule's comment gives its grammar: `?` is optional, `*` is repeated,
//! and `list(x)` is separated by commas, with an optional one at the end.

use crate::cst::{Cobblr, Parse};
use crate::diagnostics::{quote, Diagnostic, Span};
use crate::cst::lexer::{Lexed, Lexer};
use crate::cst::tokens::SyntaxKind::{self, *};
use rowan::{Checkpoint, GreenNodeBuilder, Language};

/// How deep syntax may nest before the parser stops, rather than run out of
/// stack.
const MAX_DEPTH: usize = 256;

pub fn parse(source: &str) -> Parse {
    let mut p = Parser::new(source);
    p.builder.start_node(Cobblr::kind_to_raw(SourceFile));
    p.declarations(None);
    while p.next_raw < p.tokens.len() {
        p.push_raw();
    }
    p.builder.finish_node();

    // What follows a token that misleads the parser on its line was likely
    // meant as part of it: a string, say. It is not worth checking.
    let mut quiet = Vec::new();
    for token in p.tokens.iter().filter(|t| t.misleads_parser()) {
        let start = token.span.start;
        let end = source[start..].find('\n').map_or(source.len(), |n| start + n);
        quiet.push(start..end);
    }

    let mut errors: Vec<Diagnostic> = p.errors;
    errors.extend(p.tokens.into_iter().filter_map(|t| t.error).map(Diagnostic::from));
    errors.sort_by_key(|e| e.primary_span().map_or(0, |s| s.start));
    quiet.extend(errors.iter().filter_map(Diagnostic::primary_span));
    Parse { green: p.builder.finish(), errors, quiet, balanced: p.braces_balance }
}

struct Parser<'s> {
    source: &'s str,
    tokens: Vec<Lexed>,
    /// The tokens that are not trivia, as indexes into `tokens`.
    significant: Vec<usize>,
    /// For each significant token that opens a bracket, the one closing it.
    closers: Vec<Option<usize>>,
    pos: usize,
    /// The first of `tokens` not in the tree yet.
    next_raw: usize,
    builder: GreenNodeBuilder<'static>,
    errors: Vec<Diagnostic>,
    /// Where the last error was reported, or would have been.
    last_error: Option<usize>,
    depth: usize,
    braces_balance: bool,
    /// Blocks ended early because a declaration came next. Their `}` may still
    /// turn up.
    ended_early: usize,
}

// --- Tokens, nodes and errors ---

impl<'s> Parser<'s> {
    fn new(source: &'s str) -> Self {
        let tokens: Vec<Lexed> = Lexer::new(source).collect();
        let significant: Vec<usize> = (0..tokens.len()).filter(|&i| !tokens[i].kind.is_trivia()).collect();
        let mut closers = vec![None; significant.len()];
        let mut unclosed = Vec::new();
        for (n, &i) in significant.iter().enumerate() {
            match tokens[i].kind {
                LParen | LBrace | LBrack => unclosed.push(n),
                RParen | RBrace | RBrack => {
                    if let Some(opener) = unclosed.pop() {
                        closers[opener] = Some(n);
                    }
                }
                _ => {}
            }
        }
        let mut open = Some(0usize);
        for token in &tokens {
            open = match token.kind {
                LBrace => open.map(|n| n + 1),
                RBrace => open.and_then(|n| n.checked_sub(1)),
                _ => open,
            };
        }
        Parser {
            source,
            tokens,
            significant,
            closers,
            pos: 0,
            next_raw: 0,
            builder: GreenNodeBuilder::new(),
            errors: Vec::new(),
            last_error: None,
            depth: 0,
            braces_balance: open == Some(0),
            ended_early: 0,
        }
    }

    fn nth(&self, n: usize) -> SyntaxKind {
        self.significant.get(self.pos + n).map_or(Eof, |&i| self.tokens[i].kind)
    }

    fn current(&self) -> SyntaxKind {
        self.nth(0)
    }

    fn at(&self, kind: SyntaxKind) -> bool {
        self.current() == kind
    }

    /// Whether `close` is next. Either half of a `>>` can close a `<`.
    fn at_close(&self, close: SyntaxKind) -> bool {
        self.at(close) || (close == Greater && self.at(GreaterJoint))
    }

    fn span(&self) -> Span {
        match self.significant.get(self.pos) {
            Some(&i) => self.tokens[i].span.clone(),
            None => self.source.len()..self.source.len(),
        }
    }

    fn previous_end(&self) -> usize {
        match self.pos.checked_sub(1) {
            Some(previous) => self.tokens[self.significant[previous]].span.end,
            None => 0,
        }
    }

    /// The raw tokens between the previous token and the current one.
    fn gap(&self) -> &[Lexed] {
        let from = self.pos.checked_sub(1).map_or(0, |p| self.significant[p] + 1);
        let to = self.significant.get(self.pos).copied().unwrap_or(self.tokens.len());
        &self.tokens[from..to]
    }

    fn after_newline(&self) -> bool {
        self.gap().iter().any(|t| self.source[t.span.clone()].contains('\n'))
    }

    fn push_raw(&mut self) {
        let token = &self.tokens[self.next_raw];
        let text = &self.source[token.span.clone()];
        self.builder.token(Cobblr::kind_to_raw(token.kind), text);
        self.next_raw += 1;
    }

    /// Put the trivia before the current token in the tree. At the end of the
    /// file it is left for the root.
    fn push_trivia(&mut self) {
        if let Some(&to) = self.significant.get(self.pos) {
            while self.next_raw < to {
                self.push_raw();
            }
        }
    }

    fn bump(&mut self) {
        if self.pos < self.significant.len() {
            self.push_trivia();
            self.push_raw();
            self.pos += 1;
        }
    }

    fn eat(&mut self, kind: SyntaxKind) -> bool {
        let found = self.at(kind);
        if found {
            self.bump();
        }
        found
    }

    fn start(&mut self, kind: SyntaxKind) {
        self.push_trivia();
        self.builder.start_node(Cobblr::kind_to_raw(kind));
    }

    fn finish(&mut self) {
        self.builder.finish_node();
    }

    fn checkpoint(&mut self) -> Checkpoint {
        self.push_trivia();
        self.builder.checkpoint()
    }

    /// Make a node of everything since `from`.
    fn wrap(&mut self, from: Checkpoint, kind: SyntaxKind) {
        self.builder.start_node_at(from, Cobblr::kind_to_raw(kind));
        self.builder.finish_node();
    }

    /// Report an error at the current token, unless it would be a repeat.
    fn report(&mut self, error: impl FnOnce(&Self) -> Diagnostic) {
        if self.last_error == Some(self.pos) {
            return;
        }
        self.last_error = Some(self.pos);
        let before = self.pos.checked_sub(1).map(|p| &self.tokens[self.significant[p]]);
        if before.into_iter().chain(self.gap()).any(Lexed::misleads_parser) {
            return;
        }
        let error = error(self);
        self.errors.push(error);
    }

    fn found(&self) -> String {
        match self.current() {
            Eof => "the end of the file".to_string(),
            _ => quote(self.source, self.span()),
        }
    }

    /// `what` should be next but is not. When the next token is on another
    /// line it is not at fault, so point after the previous one instead.
    fn expected(&self, what: &str) -> Diagnostic {
        let code = if self.at(Eof) { "E0102" } else { "E0101" };
        let error = Diagnostic::error(code, format!("expected {}, found {}", what, self.found()));
        if self.pos > 0 && (self.at(Eof) || self.after_newline()) {
            let end = self.previous_end();
            error.primary(end..end, format!("expected {} here", what))
        } else {
            error.primary(self.span(), "unexpected here")
        }
    }

    fn report_expected(&mut self, what: &str) {
        self.report(|p| p.expected(what));
    }

    /// `what` was left out, and what follows looks fine.
    fn missing(&self, what: &str) -> Diagnostic {
        let end = self.previous_end();
        Diagnostic::error("E0103", format!("missing {}", what)).primary(end..end, format!("add {} here", what))
    }

    fn expect(&mut self, kind: SyntaxKind) -> bool {
        let found = self.eat(kind);
        if !found {
            self.report_expected(symbol(kind));
        }
        found
    }

    /// The end of what `open`, a token's span, began.
    fn expect_close(&mut self, close: SyntaxKind, open: Span) {
        if self.at_close(close) {
            self.bump();
            return;
        }
        self.report(|p| {
            let what = symbol(close);
            let error = if p.at(Eof) || p.after_newline() || matches!(p.current(), Semi | RBrace) {
                p.missing(what)
            } else {
                p.expected(what)
            };
            error.secondary(open, "to close this")
        });
    }

    /// A name. A keyword in its place is skipped, since it was likely meant
    /// as one.
    fn name(&mut self, what: &str) -> bool {
        if self.eat(Identifier) {
            return true;
        }
        if is_keyword(self.current()) && !self.after_newline() {
            self.report(|p| {
                let word = p.found();
                Diagnostic::error("E0101", format!("expected {}, found the keyword {}", what, word))
                    .primary(p.span(), "a keyword cannot be a name")
            });
            self.skip();
        } else {
            self.report_expected(what);
        }
        false
    }

    /// A name, or one of `Some`, `None`, `Ok` and `Err`, which may name an
    /// enum's variant where it cannot mean `Option`'s or `Result`'s: in the
    /// enum, and after `::`.
    fn variant_name(&mut self, what: &str) -> bool {
        if self.current().is_variant_keyword() {
            self.bump();
            return true;
        }
        self.name(what)
    }

    /// Move the current token to an `Error` node, with all of the group it
    /// opens if that is closed.
    fn skip(&mut self) {
        let len = self.group_len();
        self.start(Error);
        for _ in 0..len {
            self.bump();
        }
        self.finish();
    }

    /// How many tokens there are up to the one closing the current one, or 1.
    fn group_len(&self) -> usize {
        self.closer(self.pos).map_or(1, |closer| closer - self.pos + 1)
    }

    /// The token closing the bracket that the token at `pos` opens.
    fn closer(&self, pos: usize) -> Option<usize> {
        self.closers.get(pos).copied().flatten()
    }

    /// Run a rule that can contain itself. Too deep, the rest of the file is
    /// skipped.
    fn nested<T>(&mut self, rule: impl FnOnce(&mut Self) -> T) -> Option<T> {
        if self.depth == MAX_DEPTH {
            self.report(|p| {
                Diagnostic::error("E0106", "this is nested too deeply")
                    .primary(p.span(), format!("more than {} levels deep", MAX_DEPTH))
            });
            self.start(Error);
            while !self.at(Eof) {
                self.bump();
            }
            self.finish();
            // What is left unclosed is not worth mentioning.
            self.last_error = Some(self.pos);
            return None;
        }
        self.depth += 1;
        let result = rule(self);
        self.depth -= 1;
        Some(result)
    }

    /// Items separated by commas, up to `close`, which is left for the caller.
    /// `starts` says whether a token can begin an item.
    fn list(&mut self, close: SyntaxKind, what: &str, starts: fn(SyntaxKind) -> bool, item: fn(&mut Self)) {
        while !self.at_close(close) && !self.at(Eof) {
            if starts(self.current()) {
                item(self);
                if self.eat(Comma) || self.at_close(close) {
                    continue;
                }
                if !self.closes_ahead(close) {
                    break;
                }
                let either = format!("`,` or {}", symbol(close));
                self.report(|p| {
                    if p.after_newline() {
                        p.missing("`,`")
                    } else {
                        p.expected(&either)
                    }
                });
            } else if self.closes_ahead(close) {
                self.report_expected(what);
                if self.eat(Comma) {
                    continue;
                }
            } else {
                break;
            }
            if !starts(self.current()) && !self.at_close(close) {
                self.skip();
                self.eat(Comma);
            }
        }
    }

    fn list1(&mut self, close: SyntaxKind, what: &str, starts: fn(SyntaxKind) -> bool, item: fn(&mut Self)) {
        if self.at_close(close) {
            self.report_expected(what);
        }
        self.list(close, what, starts, item);
    }

    /// Whether `close` comes up before what it would close has to have ended.
    /// If not, it is what is missing.
    fn closes_ahead(&self, close: SyntaxKind) -> bool {
        let mut n = 0;
        loop {
            let kind = self.nth(n);
            if kind == close || (close == Greater && kind == GreaterJoint) {
                return true;
            }
            match kind {
                LParen | LBrace | LBrack => match self.closer(self.pos + n) {
                    Some(closer) => n = closer - self.pos,
                    None => return false,
                },
                RParen | RBrace | RBrack | Eof => return false,
                Semi if close != RBrace => return false,
                _ => {}
            }
            n += 1;
        }
    }
}

// --- Declarations ---

impl Parser<'_> {
    /// `declaration*`, up to the end of the file or of the module `inside`.
    fn declarations(&mut self, inside: Option<&Span>) {
        while !self.at(Eof) && !(inside.is_some() && self.at(RBrace)) {
            if starts_decl(self.current()) {
                self.declaration();
                continue;
            }
            if self.at(RBrace) {
                if self.ended_early > 0 {
                    self.ended_early -= 1;
                } else {
                    self.report(|p| {
                        Diagnostic::error("E0104", "unmatched `}`").primary(p.span(), "this closes nothing")
                    });
                }
            } else {
                self.report(|p| {
                    let error = p.expected("a declaration");
                    if starts_stmt(p.current()) {
                        error.note("statements go inside a function")
                    } else {
                        error
                    }
                });
            }
            self.skip();
            while !self.at(Eof) && !self.at(RBrace) && !starts_decl(self.current()) {
                self.skip();
            }
        }
    }

    fn declaration(&mut self) {
        match self.current() {
            Fn | Async => self.function(),
            Struct => self.structure(),
            Enum => self.enumeration(),
            Trait => self.trait_decl(),
            Impl => self.implementation(),
            Let => self.let_decl(),
            Use | Import => self.use_decl(),
            Derive => self.derive(),
            Mod => self.module(),
            Extern => self.extern_decl(),
            Pub => self.public(),
            _ => unreachable!("checked by starts_decl"),
        }
    }

    /// `pub declaration`
    fn public(&mut self) {
        self.start(PubDecl);
        self.bump();
        match self.current() {
            Impl | Use | Import | Pub => {
                self.report(|p| {
                    let word = p.found();
                    Diagnostic::error("E0101", format!("`pub` cannot come before {}", word))
                        .primary(p.span(), "unexpected here")
                });
                // It stands on its own, without the `pub`.
            }
            kind if starts_decl(kind) => self.declaration(),
            _ => self.report_expected("a declaration"),
        }
        self.finish();
    }

    /// `#derive(name, ...) pub? (struct | enum)`
    fn derive(&mut self) {
        self.start(DeriveDecl);
        self.bump();
        let open = self.span();
        if self.expect(LParen) {
            self.name("a trait name");
            while self.eat(Comma) {
                self.name("a trait name");
            }
            self.expect_close(RParen, open);
        }
        self.eat(Pub);
        match self.current() {
            Struct => self.structure(),
            Enum => self.enumeration(),
            _ => self.report_expected("`struct` or `enum`"),
        }
        self.finish();
    }

    /// `async? fn name generics? params params? ret? block`
    fn function(&mut self) {
        self.start(FnDecl);
        self.eat(Async);
        if self.expect(Fn) {
            self.name("a function name");
            self.generics();
            self.params();
            if self.at(LParen) {
                self.params();
            }
            self.return_type();
            self.block();
        }
        self.finish();
    }

    /// `extern fn name params ret? ;`
    fn extern_decl(&mut self) {
        self.start(ExternDecl);
        self.bump();
        if self.expect(Fn) {
            self.name("a function name");
            self.params();
            self.return_type();
            self.semicolon();
        }
        self.finish();
    }

    /// `(list(param))`
    fn params(&mut self) {
        let open = self.span();
        if !self.at(LParen) {
            self.report_expected("`(`");
            return;
        }
        self.start(ParamList);
        self.bump();
        self.list(RParen, "a parameter", starts_param, Self::param);
        self.expect_close(RParen, open);
        self.finish();
    }

    /// `(& mut?)? name (: type)?`
    fn param(&mut self) {
        self.start(Param);
        if self.eat(And) {
            self.eat(Mut);
        }
        self.name("a parameter name");
        self.type_annotation();
        self.finish();
    }

    /// `-> type`
    fn return_type(&mut self) {
        if self.at(Arrow) {
            self.start(RetType);
            self.bump();
            self.type_expr();
            self.finish();
        }
    }

    /// `(: type)?`
    fn type_annotation(&mut self) {
        if self.eat(Colon) {
            self.type_expr();
        }
    }

    /// `<list(name (: name (+ name)*)?)>`
    fn generics(&mut self) {
        if !self.at(Less) {
            return;
        }
        let open = self.span();
        self.start(GenericParams);
        self.bump();
        self.list1(Greater, "a type parameter", |k| k == Identifier, |p| {
            p.start(GenericParam);
            p.bump();
            if p.eat(Colon) {
                p.name("a trait name");
                while p.eat(Plus) {
                    p.name("a trait name");
                }
            }
            p.finish();
        });
        self.expect_close(Greater, open);
        self.finish();
    }

    /// `{`, then `contents`, then `}`.
    fn braces(&mut self, contents: impl FnOnce(&mut Self, &Span)) {
        let open = self.span();
        if self.expect(LBrace) {
            contents(self, &open);
            self.expect_close(RBrace, open);
        }
    }

    /// `struct name generics? { list(member) }`
    fn structure(&mut self) {
        self.start(StructDecl);
        self.bump();
        self.name("a struct name");
        self.generics();
        self.braces(|p, _| p.list(RBrace, "a field", |k| matches!(k, Pub | Identifier), Self::member));
        self.finish();
    }

    /// `pub? name : type (= expr)?`
    fn member(&mut self) {
        self.start(StructMember);
        self.eat(Pub);
        self.name("a field name");
        if self.expect(Colon) {
            self.type_expr();
        }
        if self.eat(Equals) {
            self.expr();
        }
        self.finish();
    }

    /// `enum name generics? { list(name ((list1(type)))?) }`
    fn enumeration(&mut self) {
        self.start(EnumDecl);
        self.bump();
        self.name("an enum name");
        self.generics();
        self.braces(|p, _| {
            p.list(RBrace, "a variant", SyntaxKind::is_variant_name, |p| {
                p.start(EnumVariant);
                p.variant_name("a variant");
                let open = p.span();
                if p.eat(LParen) {
                    p.list1(RParen, "a type", starts_type, Self::type_expr);
                    p.expect_close(RParen, open);
                }
                p.finish();
            })
        });
        self.finish();
    }

    /// `trait name { (fn name params ret? ;)* }`
    fn trait_decl(&mut self) {
        self.start(TraitDecl);
        self.bump();
        self.name("a trait name");
        self.braces(|p, _| {
            p.members("a method", |k| k == Fn, |p| {
                p.start(TraitMethod);
                p.bump();
                p.name("a method name");
                p.params();
                p.return_type();
                if p.at(LBrace) {
                    p.report(|p| {
                        Diagnostic::error("E0101", "a trait's method cannot have a body")
                            .primary(p.span(), "expected `;`")
                            .help("write the body in each `impl` of the trait")
                    });
                    p.skip();
                } else {
                    p.semicolon();
                }
                p.finish();
            })
        });
        self.finish();
    }

    /// `impl generics? type (for type)? { (pub? function)* }`
    fn implementation(&mut self) {
        self.start(ImplDecl);
        self.bump();
        self.generics();
        if self.at(Identifier) {
            self.named_type();
        } else {
            self.report_expected("the name of a type or trait");
            if starts_type(self.current()) {
                self.type_expr();
            }
        }
        if self.eat(For) {
            self.type_expr();
        }
        self.braces(|p, _| {
            p.members("a method", |k| matches!(k, Fn | Async | Pub), |p| {
                if p.at(Pub) {
                    p.start(PubDecl);
                    p.bump();
                    if matches!(p.current(), Fn | Async) {
                        p.function();
                    } else {
                        p.report_expected("`fn`");
                    }
                    p.finish();
                } else {
                    p.function();
                }
            })
        });
        self.finish();
    }

    /// `item*`, up to a `}`. Any other declaration ends it: the `}` is missing.
    fn members(&mut self, what: &str, starts: fn(SyntaxKind) -> bool, item: fn(&mut Self)) {
        while !self.at(RBrace) && !self.at(Eof) {
            if starts(self.current()) {
                item(self);
            } else if starts_decl(self.current()) && !self.braces_balance {
                self.ended_early += 1;
                break;
            } else {
                self.report_expected(what);
                self.skip();
                while !self.at(Eof) && !self.at(RBrace) && !starts_decl(self.current()) {
                    self.skip();
                }
            }
        }
    }

    /// `mod name (; | { declaration* })`
    fn module(&mut self) {
        self.start(ModDecl);
        self.bump();
        self.name("a module name");
        if self.at(LBrace) {
            self.nested(|p| p.braces(|p, open| p.declarations(Some(open))));
        } else {
            self.semicolon();
        }
        self.finish();
    }

    /// `(use | import) name (:: name)* (:: { list(name) })? ;`
    fn use_decl(&mut self) {
        self.start(UseDecl);
        self.bump();
        self.path("a module name");
        if self.at(DoubleColon) {
            self.bump();
            let open = self.span();
            self.start(UseNames);
            self.bump();
            self.list(RBrace, "a name", |k| k == Identifier, Self::bump);
            self.expect_close(RBrace, open);
            self.finish();
        }
        self.semicolon();
        self.finish();
    }

    /// `name (:: name)*`, leaving a `:: {` after it.
    fn path(&mut self, what: &str) {
        self.start(Path);
        self.name(what);
        while self.at(DoubleColon) && self.nth(1) != LBrace {
            self.bump();
            self.variant_name("a name");
        }
        self.finish();
    }

    /// `let mut? binding (: type)? = expr ;`
    fn let_decl(&mut self) {
        self.start(LetDecl);
        self.bump();
        self.eat(Mut);
        self.binding();
        self.type_annotation();
        if self.expect(Equals) {
            self.expr();
        }
        self.semicolon();
        self.finish();
    }

    /// `name | _ | (part, list(part))`, where a part is `mut name` or a binding.
    fn binding(&mut self) {
        match self.current() {
            Underscore => {
                self.start(WildcardBinding);
                self.bump();
                self.finish();
            }
            LParen => {
                self.nested(Self::tuple_binding);
            }
            _ => {
                self.start(NameBinding);
                self.name("a name");
                self.finish();
            }
        }
    }

    fn tuple_binding(&mut self) {
        let open = self.span();
        let (errors, start) = (self.errors.len(), self.pos);
        self.start(TupleBinding);
        self.bump();
        let mut commas = 0;
        while !self.at(RParen) && !self.at(Eof) {
            if self.at(Mut) {
                self.start(NameBinding);
                self.bump();
                self.name("a name");
                self.finish();
            } else if matches!(self.current(), Identifier | Underscore | LParen) {
                self.binding();
            } else {
                self.report_expected("a name");
                break;
            }
            if !self.eat(Comma) {
                break;
            }
            commas += 1;
        }
        if commas == 0 && self.at(RParen) && self.errors.len() == errors {
            self.report(|p| {
                let start = p.tokens[p.significant[start]].span.start;
                Diagnostic::error("E0101", "a tuple binding needs a `,`")
                    .primary(start..p.span().end, "not a tuple")
                    .help("remove the parentheses, or write `(a,)` for a tuple of one")
            });
        }
        self.expect_close(RParen, open);
        self.finish();
    }
}

// --- Types ---

impl Parser<'_> {
    fn type_expr(&mut self) {
        self.nested(Self::type_rule);
    }

    /// ```text
    /// named | & mut? type | fn(list(type)) ret? | [type] | (type)
    ///       | () | (type, list(type))
    /// ```
    fn type_rule(&mut self) {
        let open = self.span();
        match self.current() {
            Identifier => self.named_type(),
            And => {
                self.start(RefType);
                self.bump();
                self.eat(Mut);
                self.type_expr();
                self.finish();
            }
            Fn => {
                self.start(FnType);
                self.bump();
                let open = self.span();
                if self.expect(LParen) {
                    self.list(RParen, "a type", starts_type, Self::type_expr);
                    self.expect_close(RParen, open);
                }
                self.return_type();
                self.finish();
            }
            LBrack => {
                self.start(SliceType);
                self.bump();
                self.type_expr();
                self.expect_close(RBrack, open);
                self.finish();
            }
            LParen => self.group(ParenType, TupleType, "a type", starts_type, Self::type_expr),
            _ => self.report_expected("a type"),
        }
    }

    /// `path (<list1(type)>)?`
    fn named_type(&mut self) {
        self.start(NamedType);
        self.path("a type");
        if self.at(Less) {
            let open = self.span();
            self.start(TypeArgs);
            self.bump();
            self.list1(Greater, "a type", starts_type, Self::type_expr);
            self.expect_close(Greater, open);
            self.finish();
        }
        self.finish();
    }

    /// `(item)` is a `paren`; `()`, `(item,)` and more items are a `tuple`.
    fn group(
        &mut self,
        paren: SyntaxKind,
        tuple: SyntaxKind,
        what: &str,
        starts: fn(SyntaxKind) -> bool,
        item: fn(&mut Self),
    ) {
        let open = self.span();
        let from = self.checkpoint();
        self.bump();
        let mut kind = tuple;
        if starts(self.current()) {
            item(self);
            if self.eat(Comma) {
                self.list(RParen, what, starts, item);
            } else if starts(self.current()) && self.closes_ahead(RParen) {
                // Reports the missing comma.
                self.report(|p| p.expected("`,` or `)`"));
                self.list(RParen, what, starts, item);
            } else {
                kind = paren;
            }
        } else if !self.at(RParen) {
            self.report_expected(what);
            self.list(RParen, what, starts, item);
        }
        self.expect_close(RParen, open);
        self.wrap(from, kind);
    }
}

// --- Statements ---

impl Parser<'_> {
    fn block(&mut self) {
        if !self.at(LBrace) {
            self.report(|p| {
                let error = p.expected("`{`");
                match p.current() {
                    Equals => error.help("to compare two values, use `==`"),
                    _ => error,
                }
            });
            return;
        }
        self.nested(Self::block_rule);
    }

    /// `{ statement* expr? }`
    fn block_rule(&mut self) {
        self.start(Block);
        let open = self.span();
        self.bump();
        while !self.at(RBrace) && !self.at(Eof) {
            let kind = self.current();
            if starts_stmt(kind) {
                self.statement();
            } else if starts_decl(kind) {
                let nested = self.braces_balance;
                self.report(|p| {
                    let word = p.found();
                    if nested {
                        Diagnostic::error("E0105", format!("{} is not allowed inside a function", word))
                            .primary(p.span(), "move this out of the function")
                    } else {
                        Diagnostic::error("E0103", format!("missing `}}` before {}", word))
                            .primary(p.span(), "a declaration cannot be inside a block")
                            .secondary(open.clone(), "this block is not closed")
                    }
                });
                if !nested {
                    self.ended_early += 1;
                    self.finish();
                    return;
                }
                self.declaration();
            } else if kind == Semi {
                self.report(|p| {
                    Diagnostic::error("E0101", "unexpected `;`")
                        .primary(p.span(), "there is no statement to end")
                        .help("remove it")
                });
                self.skip();
            } else {
                self.report_expected("a statement");
                self.skip();
                self.skip_statement();
            }
        }
        self.expect_close(RBrace, open);
        self.finish();
    }

    /// ```text
    /// let | if ;? | match ;? | block | expr ; | place op expr ;
    ///     | return expr? ; | break ; | continue ;
    ///     | while expr block | loop block | for binding in expr block
    /// ```
    /// An expression without a `;` before the `}` is the block's value.
    ///
    /// `if` and `match` end a statement, so one that starts with them goes no
    /// further: in `if a {} -1`, the `-1` is another statement.
    fn statement(&mut self) {
        let from = self.checkpoint();
        match self.current() {
            Let => self.let_decl(),
            If | Match => {
                if self.at(If) {
                    self.if_expr();
                } else {
                    self.match_expr();
                }
                if self.eat(Semi) {
                    self.wrap(from, ExprStmt);
                }
            }
            LBrace => {
                self.block();
                self.wrap(from, BlockStmt);
            }
            Return => {
                self.bump();
                // After a newline, what follows is another statement.
                if starts_expr(self.current()) {
                    self.expr();
                }
                self.semicolon();
                self.wrap(from, ReturnStmt);
            }
            Break | Continue => {
                let kind = if self.at(Break) { BreakStmt } else { ContinueStmt };
                self.bump();
                self.semicolon();
                self.wrap(from, kind);
            }
            While => {
                self.bump();
                self.expr();
                self.block();
                self.wrap(from, WhileStmt);
            }
            Loop => {
                self.bump();
                self.block();
                self.wrap(from, LoopStmt);
            }
            For => {
                self.bump();
                self.binding();
                if self.expect(In) {
                    self.expr();
                }
                self.block();
                self.wrap(from, ForStmt);
            }
            _ => {
                let start = self.span().start;
                let target = self.expr();
                if is_assign_op(self.current()) {
                    if !matches!(target, Some(NameExpr | IndexExpr | FieldExpr | TupleIndexExpr | DerefExpr)) {
                        self.report(|p| {
                            Diagnostic::error("E0107", "cannot assign to this expression")
                                .primary(start..p.previous_end(), "not a variable, field or element")
                        });
                    }
                    self.bump();
                    self.expr();
                    self.semicolon();
                    self.wrap(from, AssignStmt);
                } else if !self.at(RBrace) {
                    self.semicolon();
                    self.wrap(from, ExprStmt);
                }
            }
        }
    }

    /// The `;` at the end of a statement or declaration. Without one, skip
    /// what is left of the statement.
    fn semicolon(&mut self) {
        if self.eat(Semi) {
            return;
        }
        self.report(|p| {
            let kind = p.current();
            if p.after_newline() || matches!(kind, Eof | RBrace) {
                return p.missing("`;`");
            }
            let error = p.expected("`;`");
            match kind {
                LBrace if p.pos > 0 && p.tokens[p.significant[p.pos - 1]].kind == Identifier => {
                    error.help("to build a struct, write `Name <- (field: value)`")
                }
                _ => error,
            }
        });
        self.skip_statement();
    }

    /// Skip up to and including a `;`, or else up to the next statement.
    fn skip_statement(&mut self) {
        while !matches!(self.current(), Eof | RBrace | Semi) {
            let kind = self.current();
            let next = starts_decl(kind) || (self.after_newline() && starts_stmt(kind));
            if next {
                return;
            }
            self.skip();
        }
        self.eat(Semi);
    }
}

// --- Expressions ---

/// How tightly `as` binds: more than any binary operator.
const CAST: u8 = 13;
const RANGE: u8 = 2;

impl Parser<'_> {
    /// Returns the expression's kind, or `None` if there is none.
    fn expr(&mut self) -> Option<SyntaxKind> {
        self.binary(0)
    }

    /// The binary operator next and how tightly it binds.
    fn operator(&self) -> Option<u8> {
        Some(match self.current() {
            PipeForward => 1,
            DotDot | DotDotEquals => RANGE,
            OrOr => 3,
            AndAnd => 4,
            EqualEqual | NotEqual => 5,
            Less | LessEqual | Greater | GreaterEqual => 6,
            Pipe => 7,
            Carat => 8,
            And => 9,
            Shl => 10,
            GreaterJoint if self.nth(1) == Greater => 10,
            Plus | Minus | PlusPlus => 11,
            Star | Slash | Percent => 12,
            As => CAST,
            _ => return None,
        })
    }

    /// `unary (op unary | as name)*`, with operators binding at least as
    /// tightly as `min`. All are left associative, but ranges do not chain.
    fn binary(&mut self, min: u8) -> Option<SyntaxKind> {
        if !starts_expr(self.current()) {
            self.report_expected("an expression");
            return None;
        }
        let from = self.checkpoint();
        let mut kind = self.unary();
        let mut max = CAST;
        while let Some(power) = self.operator().filter(|p| (min..=max).contains(p)) {
            if self.at(GreaterJoint) {
                self.bump();
            }
            self.bump();
            kind = Some(if power == CAST {
                self.name("a type name");
                CastExpr
            } else {
                self.binary(power + 1);
                BinaryExpr
            });
            self.wrap(from, kind.unwrap_or(BinaryExpr));
            max = if power == RANGE { power - 1 } else { power };
        }
        kind
    }

    /// `(- | ! | * | await | & mut?) unary | postfix`
    fn unary(&mut self) -> Option<SyntaxKind> {
        self.nested(|p| {
            let kind = match p.current() {
                Minus => NegExpr,
                Bang => NotExpr,
                Star => DerefExpr,
                Await => AwaitExpr,
                And => RefExpr,
                _ => return p.postfix(),
            };
            p.start(kind);
            p.bump();
            if kind == RefExpr {
                p.eat(Mut);
            }
            if starts_expr(p.current()) {
                p.unary();
            } else {
                p.report_expected("an expression");
            }
            p.finish();
            Some(kind)
        })
        .flatten()
    }

    /// `primary (:: name | . name | . integer | (list(expr)) | [index] | ?)*`
    fn postfix(&mut self) -> Option<SyntaxKind> {
        let from = self.checkpoint();
        let mut kind = self.primary();
        loop {
            let open = self.span();
            let next = match self.current() {
                DoubleColon => {
                    self.bump();
                    self.variant_name("a name");
                    ScopeExpr
                }
                Dot => {
                    self.bump();
                    self.member_name()
                }
                LParen => {
                    self.start(ArgList);
                    self.bump();
                    self.list(RParen, "an argument", starts_expr, |p| {
                        p.expr();
                    });
                    self.expect_close(RParen, open);
                    self.finish();
                    CallExpr
                }
                LBrack => {
                    self.bump();
                    let kind = self.index();
                    self.expect_close(RBrack, open);
                    kind
                }
                Question => {
                    self.bump();
                    TryExpr
                }
                _ => return kind,
            };
            self.wrap(from, next);
            kind = Some(next);
        }
    }

    fn member_name(&mut self) -> SyntaxKind {
        if !self.at(Int) {
            self.name("a field or method name");
            return FieldExpr;
        }
        let text = &self.source[self.span()];
        if text.parse::<i32>().is_err() {
            self.report(|p| {
                Diagnostic::error("E0101", "this tuple index is too large").primary(p.span(), "no tuple is this long")
            });
        }
        self.bump();
        TupleIndexExpr
    }

    /// `expr | expr .. | .. expr | ..= expr | ..`, where no end of an open
    /// range may be a `|>` or another range.
    fn index(&mut self) -> SyntaxKind {
        let from = self.checkpoint();
        if matches!(self.current(), DotDot | DotDotEquals) {
            let inclusive = self.at(DotDotEquals);
            self.bump();
            if inclusive || !self.at(RBrack) {
                self.binary(RANGE + 1);
            }
            self.wrap(from, OpenRange);
            return SliceExpr;
        }
        if !starts_expr(self.current()) {
            self.report_expected("an index");
            return IndexExpr;
        }
        // Tell `a..` from `a..b` by whether the range is the last thing.
        if self.open_ended_index() {
            self.binary(RANGE + 1);
            if self.eat(DotDot) {
                self.wrap(from, OpenRange);
                return SliceExpr;
            }
        }
        self.expr();
        IndexExpr
    }

    /// Whether the `]` that closes this index comes right after a `..`.
    fn open_ended_index(&self) -> bool {
        let mut n = 0;
        loop {
            match self.nth(n) {
                // With another operator first, `..` has nothing to its left.
                PipeForward => return false,
                DotDot => return self.nth(n + 1) == RBrack,
                LParen | LBrace | LBrack => match self.closer(self.pos + n) {
                    Some(closer) => n = closer - self.pos,
                    None => return false,
                },
                RParen | RBrace | RBrack | Eof => return false,
                _ => {}
            }
            n += 1;
        }
    }

    fn primary(&mut self) -> Option<SyntaxKind> {
        let from = self.checkpoint();
        let open = self.span();
        let kind = match self.current() {
            Int | Float | Str | Char | True | False => {
                self.bump();
                Literal
            }
            // name <- (list(name : expr))
            Identifier if self.nth(1) == LArrow => {
                self.bump();
                self.bump();
                let open = self.span();
                if self.expect(LParen) {
                    self.list(RParen, "a field", |k| k == Identifier, |p| {
                        p.start(FieldInit);
                        p.bump();
                        if p.expect(Colon) {
                            p.expr();
                        }
                        p.finish();
                    });
                    self.expect_close(RParen, open);
                }
                StructExpr
            }
            Identifier => {
                self.bump();
                NameExpr
            }
            // (Some | Ok | Err)(expr)
            Some_ | Ok_ | Err_ => {
                self.bump();
                self.built_in_value(|p| {
                    p.expr();
                });
                VariantExpr
            }
            None_ => {
                self.bump();
                VariantExpr
            }
            LBrack => {
                self.bump();
                self.list(RBrack, "an element", starts_expr, |p| {
                    p.expr();
                });
                self.expect_close(RBrack, open);
                ArrayExpr
            }
            LParen => {
                let item = |p: &mut Self| {
                    p.expr();
                };
                self.group(ParenExpr, TupleExpr, "an expression", starts_expr, item);
                // `group` made the node.
                return Some(ParenExpr);
            }
            If => {
                self.if_expr();
                return Some(IfExpr);
            }
            Match => {
                self.match_expr();
                return Some(MatchExpr);
            }
            Move | Pipe | OrOr => {
                self.closure();
                return Some(ClosureExpr);
            }
            _ => {
                self.report_expected("an expression");
                return None;
            }
        };
        self.wrap(from, kind);
        Some(kind)
    }

    /// The parentheses after `Some`, `Ok` or `Err`, around one `value`.
    fn built_in_value(&mut self, value: impl FnOnce(&mut Self)) {
        let open = self.span();
        if self.eat(LParen) {
            value(self);
            self.expect_close(RParen, open);
        } else {
            self.report(|p| {
                let variant = &p.tokens[p.significant[p.pos - 1]];
                let name = &p.source[variant.span.clone()];
                Diagnostic::error("E0101", format!("`{}` needs a value", name))
                    .primary(variant.span.clone(), "nothing in it")
                    .help(format!("write `{}(...)`", name))
            });
        }
    }

    /// `if expr block (else (block | if))?`
    ///
    /// A chain of `else if` is a loop, so that its length is not limited.
    fn if_expr(&mut self) {
        let mut links = 0;
        loop {
            self.start(IfExpr);
            links += 1;
            self.bump();
            self.expr();
            self.block();
            if !self.eat(Else) {
                break;
            }
            if !self.at(If) {
                self.block();
                break;
            }
        }
        for _ in 0..links {
            self.finish();
        }
    }

    /// `match expr { (pattern (if expr)? => (block ,? | expr ,))* }`, where the
    /// last `,` is optional.
    fn match_expr(&mut self) {
        self.start(MatchExpr);
        self.bump();
        self.expr();
        self.braces(|p, _| {
            while !p.at(RBrace) && !p.at(Eof) {
                if starts_pattern(p.current()) {
                    p.match_arm();
                    continue;
                }
                if starts_decl(p.current()) && !p.braces_balance {
                    break;
                }
                p.report_expected("a pattern");
                p.skip();
                p.skip_match_arm();
            }
        });
        self.finish();
    }

    fn match_arm(&mut self) {
        self.start(MatchArm);
        self.pattern();
        if self.at(If) {
            self.start(Guard);
            self.bump();
            self.expr();
            self.finish();
        }
        if !self.expect(FatArrow) {
            self.skip_match_arm();
            self.finish();
            return;
        }
        if self.at(LBrace) {
            self.block();
            self.eat(Comma);
            self.finish();
            return;
        }
        self.expr();
        let ended = self.eat(Comma) || self.at(RBrace);
        if !ended {
            self.report(|p| {
                if p.after_newline() || p.at(Eof) {
                    p.missing("`,`")
                } else {
                    let error = p.expected("`,` or `}`");
                    match p.current() {
                        Semi => error.help("a match arm ends with `,`"),
                        _ => error,
                    }
                }
            });
            if !(self.after_newline() && starts_pattern(self.current())) {
                self.skip_match_arm();
            }
        }
        self.finish();
    }

    /// Skip up to and including a `,`, or else up to a new line's pattern.
    fn skip_match_arm(&mut self) {
        while !matches!(self.current(), Eof | RBrace | Comma) {
            let kind = self.current();
            let next = starts_decl(kind) || (self.after_newline() && starts_pattern(kind));
            if next {
                return;
            }
            self.skip();
        }
        self.eat(Comma);
    }

    /// `move? (|list(param)| | ||) (block | expr end)`
    fn closure(&mut self) {
        self.start(ClosureExpr);
        self.eat(Move);
        let open = self.span();
        match self.current() {
            OrOr => {
                self.start(ParamList);
                self.bump();
                self.finish();
            }
            Pipe => {
                self.start(ParamList);
                self.bump();
                self.list(Pipe, "a parameter", starts_param, Self::param);
                self.expect_close(Pipe, open.clone());
                self.finish();
            }
            _ => self.report_expected("a closure's parameters"),
        }
        if self.at(LBrace) {
            self.block();
        } else if self.expr().is_some() && !self.eat(End) {
            self.report(|p| {
                let error = if p.after_newline() || matches!(p.current(), Semi | RParen | Comma | Eof) {
                    p.missing("`end`")
                } else {
                    p.expected("`end`")
                };
                error
                    .secondary(open, "this closure is not ended")
                    .help("a closure is written `|x| x + 1 end` or `|x| { x + 1 }`")
            });
        }
        self.finish();
    }
}

// --- Patterns ---

impl Parser<'_> {
    /// `single (| single)*`
    fn pattern(&mut self) {
        self.nested(|p| {
            let from = p.checkpoint();
            p.single_pattern();
            if p.at(Pipe) {
                while p.eat(Pipe) {
                    p.single_pattern();
                }
                p.wrap(from, OrPattern);
            }
        });
    }

    /// ```text
    /// _ | -? number | string | char | true | false | None
    ///   | (Some | Ok | Err)(pattern) | path | path(list1(pattern))
    ///   | (pattern) | (closure) | () | (pattern, list(pattern))
    /// ```
    fn single_pattern(&mut self) {
        let from = self.checkpoint();
        let kind = match self.current() {
            Underscore => {
                self.bump();
                WildcardPattern
            }
            Minus => {
                self.bump();
                if matches!(self.current(), Int | Float) {
                    self.bump();
                } else {
                    self.report_expected("a number");
                }
                LiteralPattern
            }
            Int | Float | Str | Char | True | False => {
                self.bump();
                LiteralPattern
            }
            None_ => {
                self.bump();
                BuiltinPattern
            }
            Some_ | Ok_ | Err_ => {
                self.bump();
                self.built_in_value(Self::pattern);
                BuiltinPattern
            }
            Identifier => {
                self.path("a name");
                let open = self.span();
                if self.eat(LParen) {
                    self.list1(RParen, "a pattern", starts_pattern, Self::pattern);
                    self.expect_close(RParen, open);
                    VariantPattern
                } else {
                    PathPattern
                }
            }
            LParen if matches!(self.nth(1), Move | Pipe | OrOr) => {
                let open = self.span();
                self.bump();
                self.closure();
                self.expect_close(RParen, open);
                ClosurePattern
            }
            LParen => {
                self.group(ParenPattern, TuplePattern, "a pattern", starts_pattern, Self::pattern);
                return;
            }
            _ => {
                self.report_expected("a pattern");
                return;
            }
        };
        self.wrap(from, kind);
    }
}

// --- What tokens can begin ---

fn starts_decl(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        Fn | Async | Struct | Enum | Trait | Impl | Let | Use | Import | Derive | Mod | Extern | Pub
    )
}

fn starts_stmt(kind: SyntaxKind) -> bool {
    matches!(kind, Let | LBrace | Return | Break | Continue | While | Loop | For) || starts_expr(kind)
}

fn starts_expr(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        Int | Float | Str | Char | True | False | Identifier | Some_ | Ok_ | Err_ | None_
            | LParen | LBrack | If | Match | Move | Pipe | OrOr
            | Minus | Bang | Star | Await | And
    )
}

fn starts_type(kind: SyntaxKind) -> bool {
    matches!(kind, Identifier | And | Fn | LBrack | LParen)
}

fn starts_param(kind: SyntaxKind) -> bool {
    matches!(kind, Identifier | And)
}

fn starts_pattern(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        Underscore | Minus | Int | Float | Str | Char | True | False | Identifier | Some_ | Ok_ | Err_ | None_ | LParen
    )
}

fn is_assign_op(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        Equals | PlusEquals | MinusEquals | StarEquals | SlashEquals | PercentEquals
    )
}

fn is_keyword(kind: SyntaxKind) -> bool {
    (Let..=As).contains(&kind) && kind != Derive || matches!(kind, True | False)
}

/// How messages show a token that has to be there.
fn symbol(kind: SyntaxKind) -> &'static str {
    match kind {
        LParen => "`(`",
        RParen => "`)`",
        LBrace => "`{`",
        RBrace => "`}`",
        LBrack => "`[`",
        RBrack => "`]`",
        Greater => "`>`",
        Pipe => "`|`",
        Colon => "`:`",
        Equals => "`=`",
        FatArrow => "`=>`",
        Fn => "`fn`",
        In => "`in`",
        _ => unreachable!("{:?} is never expected by itself", kind),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use std::path::Path as FilePath;

    fn sources() -> Vec<String> {
        let root = FilePath::new(env!("CARGO_MANIFEST_DIR"));
        let mut folders = ["src", "tests", "examples"].map(|f| root.join(f)).to_vec();
        let mut files = Vec::new();
        while let Some(folder) = folders.pop() {
            for entry in fs::read_dir(folder).unwrap() {
                let path = entry.unwrap().path();
                if path.is_dir() {
                    folders.push(path);
                } else if path.extension().is_some_and(|e| e == "cblr") {
                    files.push(path);
                }
            }
        }
        files.sort();
        files.iter().map(|f| fs::read_to_string(f).unwrap()).collect()
    }

    /// The tree must hold exactly the source, and must lower without a
    /// panic, errors or not.
    fn check(source: &str) {
        let parse = parse(source);
        assert_eq!(parse.syntax().text().to_string(), source);
        let _ = parse.lower(0);
    }

    #[test]
    fn trees_hold_the_whole_source() {
        let sources = sources();
        assert!(!sources.is_empty());
        for source in sources {
            check(&source);
            check(&source.replace('\n', "\r\n"));
        }
    }

    /// Delete, repeat and swap tokens, as editing a file does.
    #[test]
    fn broken_source_still_parses() {
        let mut seed = 88172645463325252u64;
        let mut random = |below: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % below as u64) as usize
        };
        for source in sources() {
            let tokens: Vec<&str> = Lexer::new(&source).map(|t| &source[t.span]).collect();
            if tokens.is_empty() {
                continue;
            }
            for _ in 0..20 {
                let mut tokens = tokens.clone();
                let (a, b) = (random(tokens.len()), random(tokens.len()));
                match random(3) {
                    0 => drop(tokens.remove(a)),
                    1 => tokens.insert(a, tokens[b]),
                    _ => tokens.swap(a, b),
                }
                check(&tokens.concat());
            }
        }
    }

    #[test]
    fn deep_nesting_is_an_error() {
        for open in ["(", "[", "-", "f(", "|x| ", "{ ", "if a { ", "match a { _ => "] {
            let source = format!("fn main() {{ {}", open.repeat(20_000));
            check(&source);
            assert!(!parse(&source).errors.is_empty());
        }
    }

    #[test]
    fn comments_are_in_the_tree_and_outside_the_node_they_precede() {
        let source = "# about main\nfn main() {\n    // inside\n}\n";
        let file = parse(source).syntax();
        let comments: Vec<_> = file
            .descendants_with_tokens()
            .filter(|e| e.kind() == Comment)
            .map(|e| (e.to_string(), e.parent().unwrap().kind()))
            .collect();
        assert_eq!(
            comments,
            [("# about main".to_string(), SourceFile), ("// inside".to_string(), Block)]
        );
        let main = file.first_child().unwrap();
        assert_eq!(usize::from(main.text_range().start()), source.find("fn").unwrap());
    }
}
