//! Checks that references never let a value change while it is borrowed.
//!
//! `&x` and `&mut x` create loans on the place `x`. While a `&mut` loan is
//! live, nothing else may use the place; while a `&` loan is live, it may be
//! read but not changed, moved, borrowed as `&mut`, or dropped at the end of
//! its block.
//!
//! A loan is held by the variables it was stored in, and by a call argument
//! until the call returns. It is live while something holding it will still
//! be used: borrows end at their last use, as in Rust, rather than at the end
//! of a scope. As references cannot yet be stored in fields or returned, this
//! only has to follow one function at a time.
//!
//! A `BStr` view of a `String` is a loan too. A `BStr` may be stored and
//! returned, unlike a reference, as long as it is not a view: the text of a
//! literal lasts forever. So a value holding loans may not be stored in a
//! tuple, struct or variant, or returned. A `BStr` parameter may be a view of
//! the caller's, so it holds an "outside" loan, which conflicts with nothing
//! but cannot be returned either.
//!
//! "Will still be used" is decided by numbering the expressions in the order
//! they are evaluated, with two corrections: a use in another branch of the
//! same `if` or `match` never comes after, and anything in the same loop may,
//! the next time around.

use crate::diagnostics::{Diagnostic, Span};
use crate::typed::{
    Block, Bounds, Expr, ExprKind, ForSource, Function, LocalId, Pattern, PrintPart, Program, Stmt, Type, Types,
    VecOp,
};
use std::collections::{BTreeSet, HashMap, HashSet};

pub fn check(program: &Program) -> Vec<Diagnostic> {
    let mut errors = Vec::new();
    for function in &program.functions {
        // First record where each local is used, then check with that known.
        let mut collect = Borrows::new(&program.types, function, HashMap::new(), false);
        collect.function(function);
        let uses = collect.uses;
        let mut check = Borrows::new(&program.types, function, uses, true);
        check.function(function);
        errors.extend(check.errors);
    }
    errors
}

/// A path element standing for following a reference: `*r` is `r` with the
/// path `[DEREF]`, and `r.x` through it is `[DEREF, x]`.
const DEREF: usize = usize::MAX;

/// A path element standing for an item of a `Vec`: `v[i]` is `v` with the
/// path `[INDEX]`, whatever `i` is.
const INDEX: usize = usize::MAX - 1;

/// The first of the ids given to temporaries that are borrowed, which are
/// places too: evaluating the borrow again replaces the temporary.
const FIRST_TEMPORARY: usize = 1 << 40;

#[derive(Clone, PartialEq)]
enum Frame {
    Loop(usize),
    /// A construct with branches, and which branch.
    Branch(usize, usize),
}

/// A point in the code: its number in evaluation order, and the loops and
/// branches it is in.
#[derive(Clone)]
struct Point {
    order: usize,
    frames: Vec<Frame>,
    span: Span,
}

impl Point {
    /// Whether the code at `self` can run after the code at `earlier`.
    fn after(&self, earlier: &Point) -> bool {
        // Around a loop, everything in it can come again.
        let shares_loop = self
            .frames
            .iter()
            .any(|f| matches!(f, Frame::Loop(_)) && earlier.frames.contains(f));
        if shares_loop {
            return true;
        }
        let other_branch = self.frames.iter().any(|f| match f {
            Frame::Branch(id, arm) => earlier
                .frames
                .iter()
                .any(|g| matches!(g, Frame::Branch(i, a) if i == id && a != arm)),
            Frame::Loop(_) => false,
        });
        !other_branch && self.order > earlier.order
    }
}

struct Loan {
    local: LocalId,
    path: Vec<usize>,
    mutable: bool,
    /// A parameter's text, which may be a view of the caller's `String`:
    /// nothing here can conflict with it, but it cannot be returned.
    outside: bool,
    name: String,
    span: Span,
}

/// How a place is used.
#[derive(Clone, Copy, PartialEq)]
enum Access {
    Read,
    Write,
    Move,
    Borrow,
    BorrowMut,
    /// The end of the block the variable was declared in.
    Drop,
}

/// Why a loan no variable holds is live: what holds it meanwhile.
#[derive(Clone, Copy, PartialEq)]
enum Held {
    /// A call's argument, until the call returns.
    Call,
    /// A `for` loop's, while it runs.
    Loop,
    /// What `push` or `push_str` adds, while the target changes.
    Added,
    /// The value of a block, as the block's variables are dropped.
    BlockValue,
}

/// The loans each variable may hold at a point.
type Holders = HashMap<LocalId, BTreeSet<usize>>;

struct Borrows<'a> {
    types: &'a Types,
    names: &'a HashMap<LocalId, String>,
    /// The bounds of the function's type parameters.
    bounds: &'a [Bounds],
    checking: bool,
    /// Where each local is used, recorded by the first pass.
    uses: HashMap<LocalId, Vec<Point>>,
    order: usize,
    frames: Vec<Frame>,
    next_construct: usize,
    loans: Vec<Loan>,
    holders: Holders,
    /// Loans held by the arguments of calls being evaluated.
    temporaries: Vec<(usize, Held)>,
    /// The id of each borrowed temporary, by where it is written.
    temporary_ids: HashMap<(usize, usize), LocalId>,
    /// Set while starting on the function's body, whose value is returned.
    body: bool,
    errors: Vec<Diagnostic>,
    reported: HashSet<(usize, usize)>,
}

fn union(mut a: Holders, b: Holders) -> Holders {
    for (local, loans) in b {
        a.entry(local).or_default().extend(loans);
    }
    a
}

fn overlaps(a: &[usize], b: &[usize]) -> bool {
    a.starts_with(b) || b.starts_with(a)
}

impl<'a> Borrows<'a> {
    fn new(types: &'a Types, function: &'a Function, uses: HashMap<LocalId, Vec<Point>>, checking: bool) -> Self {
        Borrows {
            types,
            names: &function.names,
            bounds: &function.bounds,
            checking,
            uses,
            order: 0,
            frames: Vec::new(),
            next_construct: 0,
            loans: Vec::new(),
            holders: HashMap::new(),
            temporaries: Vec::new(),
            temporary_ids: HashMap::new(),
            body: false,
            errors: Vec::new(),
            reported: HashSet::new(),
        }
    }

    fn function(&mut self, function: &Function) {
        for (local, ty) in &function.params {
            if ty.is_bstr_like() {
                let name = self.names.get(local).cloned().unwrap_or_default();
                self.loans.push(Loan {
                    local: *local,
                    path: Vec::new(),
                    mutable: false,
                    outside: true,
                    name,
                    span: Span::default(),
                });
                self.hold(*local, BTreeSet::from([self.loans.len() - 1]));
            }
        }
        self.body = true;
        let loans = self.block(&function.body);
        if let Some(value) = &function.body.value {
            self.no_escape(value, &loans, "returned");
        }
    }

    fn point(&self, span: &Span) -> Point {
        Point {
            order: self.order,
            frames: self.frames.clone(),
            span: span.clone(),
        }
    }

    fn construct(&mut self) -> usize {
        self.next_construct += 1;
        self.next_construct
    }

    /// Check a block, returning the loans its value holds. Its variables are
    /// dropped at its end, which conflicts with the loans still live there,
    /// including those of the value it gives.
    fn block(&mut self, block: &Block) -> BTreeSet<usize> {
        let is_body = std::mem::take(&mut self.body);
        let mut declared = Vec::new();
        for stmt in &block.stmts {
            match stmt {
                Stmt::Let { local, ty, value, .. } => declared.push((*local, ty.clone(), value.span.clone())),
                Stmt::LetPattern { pattern, value, .. } => {
                    bindings(pattern, &mut |local| declared.push((local, Type::Unit, value.span.clone())))
                }
                _ => {}
            }
            self.stmt(stmt);
        }
        let loans = match &block.value {
            Some(value) => self.expr(value, false),
            None => BTreeSet::new(),
        };
        // Text returned from the body that is a view is reported as that,
        // rather than also as a variable dropped while borrowed.
        let returned_view = is_body && block.value.as_ref().is_some_and(|v| v.ty.contains_bstr());
        let held = if returned_view { BTreeSet::new() } else { loans.clone() };
        self.drop_locals(&declared, &held);
        loans
    }

    /// The end of the scope of `locals`, while `value` holds `loans`.
    fn drop_locals(&mut self, locals: &[(LocalId, Type, Span)], loans: &BTreeSet<usize>) {
        if locals.is_empty() {
            return;
        }
        self.order += 1;
        let held = self.temporaries.len();
        self.temporaries.extend(loans.iter().map(|&loan| (loan, Held::BlockValue)));
        for (local, ty, span) in locals.iter().rev() {
            let e = Expr {
                kind: ExprKind::Local(*local),
                ty: ty.clone(),
                span: span.clone(),
            };
            self.access(&e, *local, &[], Access::Drop);
        }
        self.temporaries.truncate(held);
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Let { local, value, .. } => {
                let loans = self.expr(value, true);
                self.hold(*local, loans);
            }
            Stmt::LetPattern { pattern, value, .. } => {
                let loans = self.expr(value, true);
                bindings(pattern, &mut |local| self.hold(local, loans.clone()));
            }
            Stmt::Assign(target, value) => {
                let loans = self.expr(value, true);
                self.index_operands(target);
                self.order += 1;
                match place(target) {
                    // A new value for a variable: it holds only the new loans.
                    Some((local, path)) if path.is_empty() => {
                        self.access(target, local, &path, Access::Write);
                        self.hold(local, loans);
                    }
                    Some((local, path)) => {
                        self.record_use(local, &target.span);
                        self.access(target, local, &path, Access::Write);
                        self.no_escape(value, &loans, "stored there");
                    }
                    None => {
                        self.expr(target, false);
                        self.no_escape(value, &loans, "stored there");
                    }
                }
            }
            Stmt::Expr(e) => {
                self.expr(e, false);
            }
            Stmt::Return(value) => {
                if let Some(value) = value {
                    let loans = self.expr(value, true);
                    self.no_escape(value, &loans, "returned");
                }
            }
            Stmt::While(cond, body) => self.loop_body(Some(cond), body, None, BTreeSet::new(), false),
            Stmt::Loop(body) => self.loop_body(None, body, None, BTreeSet::new(), false),
            Stmt::For(f) => {
                // What the loop borrows stays borrowed while it runs, and a
                // reference to each item holds that loan.
                let (held, variable_holds) = match &f.source {
                    ForSource::Range { start, end, .. } => {
                        self.expr(start, true);
                        self.expr(end, true);
                        (BTreeSet::new(), false)
                    }
                    ForSource::Items(e) => (self.expr(e, true), false),
                    ForSource::ItemRefs(e, _) => (self.expr(e, false), true),
                    // A `String` the loop goes through cannot change meanwhile.
                    ForSource::Chars(e) | ForSource::Bytes(e) if e.ty == Type::String && place(e).is_some() => {
                        (self.borrow(e, e, false), false)
                    }
                    ForSource::Chars(e) | ForSource::Bytes(e) => (self.expr(e, false), false),
                };
                let variable = (f.local, f.ty.clone(), f.local_span.clone());
                self.loop_body(None, &f.body, Some(variable), held, variable_holds);
            }
            Stmt::Break | Stmt::Continue => {}
        }
    }

    /// Go around a loop until the loans its variables may hold stop changing.
    /// Each time round sees the same numbering, as the first pass did.
    /// A `for` loop's variable is new each time round, so it is dropped at
    /// the end of the body.
    /// `held` are loans the loop keeps live while its body runs, which the
    /// variable also holds when `variable_holds`.
    fn loop_body(
        &mut self,
        cond: Option<&Expr>,
        body: &Block,
        variable: Option<(LocalId, Type, Span)>,
        held: BTreeSet<usize>,
        variable_holds: bool,
    ) {
        let id = self.construct();
        let (order, construct) = (self.order, self.next_construct);
        self.frames.push(Frame::Loop(id));
        let mut seen = self.holders.clone();
        loop {
            self.order = order;
            self.next_construct = construct;
            self.holders = seen.clone();
            if let Some(cond) = cond {
                self.expr(cond, false);
            }
            if let (Some((local, ..)), true) = (&variable, variable_holds) {
                self.hold(*local, held.clone());
            }
            let outer = self.temporaries.len();
            self.temporaries.extend(held.iter().map(|&loan| (loan, Held::Loop)));
            let loans = self.block(body);
            self.temporaries.truncate(outer);
            if let Some(variable) = &variable {
                self.drop_locals(std::slice::from_ref(variable), &loans);
            }
            let next = union(seen.clone(), std::mem::take(&mut self.holders));
            if next == seen || !self.checking {
                seen = next;
                break;
            }
            seen = next;
        }
        self.frames.pop();
        self.holders = seen;
    }

    fn hold(&mut self, local: LocalId, loans: BTreeSet<usize>) {
        if loans.is_empty() {
            self.holders.remove(&local);
        } else {
            self.holders.insert(local, loans);
        }
    }

    fn held_by(&self, local: LocalId) -> BTreeSet<usize> {
        self.holders.get(&local).cloned().unwrap_or_default()
    }

    fn record_use(&mut self, local: LocalId, span: &Span) {
        if !self.checking {
            let point = self.point(span);
            self.uses.entry(local).or_default().push(point);
        }
    }

    /// Check an expression, returning the loans its value holds if it is a
    /// reference or may be a view. `consume` is whether its value is taken,
    /// which for a place that is not `Copy` moves it.
    fn expr(&mut self, e: &Expr, consume: bool) -> BTreeSet<usize> {
        self.order += 1;
        if let Some((local, path)) = place(e) {
            self.index_operands(e);
            self.record_use(local, &e.span);
            let access = if consume && !self.types.is_copy_where(&e.ty, self.bounds) {
                Access::Move
            } else {
                Access::Read
            };
            self.access(e, local, &path, access);
            // A reference variable, or text that may be a view, passes on
            // the loans it holds.
            return match &e.ty {
                Type::Ref(..) if path.is_empty() => self.held_by(local),
                ty if ty.is_bstr_like() => self.held_by(local),
                _ => BTreeSet::new(),
            };
        }
        let none = BTreeSet::new();
        match &e.kind {
            ExprKind::AddressOf(inner, mutable) => self.borrow(e, inner, *mutable),
            ExprKind::View(inner) => self.borrow(e, inner, false),
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Unit
            | ExprKind::Str(_)
            | ExprKind::Global(_)
            | ExprKind::Local(_)
            | ExprKind::Error => none,
            ExprKind::Neg(inner) | ExprKind::Not(inner) | ExprKind::Cast(inner) => {
                self.expr(inner, true);
                none
            }
            // Its loans are those of the reference followed.
            ExprKind::Deref(inner) => {
                let loans = self.expr(inner, false);
                if e.ty.is_bstr_like() { loans } else { none }
            }
            ExprKind::Field(base, _) => {
                self.expr(base, consume && !self.types.is_copy_where(&e.ty, self.bounds));
                none
            }
            ExprKind::Binary(_, l, r) => {
                self.expr(l, true);
                self.expr(r, true);
                none
            }
            ExprKind::Compare(_, l, r) | ExprKind::And(l, r) | ExprKind::Or(l, r) => {
                self.expr(l, false);
                self.expr(r, false);
                none
            }
            ExprKind::Concat(parts) => {
                for part in parts {
                    self.expr(part, false);
                }
                none
            }
            ExprKind::Clone(inner) | ExprKind::Len(inner) => {
                self.expr(inner, false);
                none
            }
            // Not a place: an item of a new `Vec`.
            ExprKind::Index(base, index) => {
                self.expr(base, false);
                self.expr(index, true);
                none
            }
            // Slicing a `String` views it, as `&s` does; slicing a `BStr`
            // gives what it held.
            ExprKind::Slice(text, start, end, _) => {
                self.expr(start, true);
                self.expr(end, true);
                if text.ty == Type::String {
                    self.borrow(e, text, false)
                } else {
                    self.expr(text, false)
                }
            }
            ExprKind::VecLit(items) => {
                for item in items {
                    let loans = self.expr(item, true);
                    self.no_escape(item, &loans, "stored in a `Vec`");
                }
                none
            }
            ExprKind::VecOp(op, values) => {
                let Some((target, rest)) = values.split_first() else {
                    return none;
                };
                if !op.changes() {
                    self.expr(target, false);
                    for value in rest {
                        self.expr(value, *op != VecOp::Contains);
                    }
                    return none;
                }
                // Like `push_str`: what is added stays in use while the
                // `Vec` changes, and may not be a view.
                let held = self.temporaries.len();
                for value in rest {
                    let loans = self.expr(value, true);
                    self.no_escape(value, &loans, "stored in a `Vec`");
                    self.temporaries.extend(loans.into_iter().map(|loan| (loan, Held::Added)));
                }
                self.order += 1;
                match place(target) {
                    Some((local, path)) => {
                        self.index_operands(target);
                        self.record_use(local, &target.span);
                        self.access(target, local, &path, Access::Write);
                    }
                    None => {
                        self.expr(target, false);
                    }
                }
                self.temporaries.truncate(held);
                none
            }
            // Changes the `String` where it is, while the text added is still
            // used: `s.push_str(&s)` would read text that growing `s` freed.
            ExprKind::Append(target, text) => {
                let loans = self.expr(text, false);
                let held = self.temporaries.len();
                self.temporaries.extend(loans.into_iter().map(|loan| (loan, Held::Added)));
                self.index_operands(target);
                self.order += 1;
                match place(target) {
                    Some((local, path)) => {
                        self.record_use(local, &target.span);
                        self.access(target, local, &path, Access::Write);
                    }
                    None => {
                        self.expr(target, false);
                    }
                }
                self.temporaries.truncate(held);
                none
            }
            // Arguments' loans last until the call returns. A generic
            // function given text that may be a view may return it.
            ExprKind::Call(_, type_args, args) => {
                let generic = !type_args.is_empty();
                self.call(e, args, generic)
            }
            ExprKind::TraitCall(_, _, _, args) => self.call(e, args, true),
            ExprKind::Tuple(items) | ExprKind::Struct(items) | ExprKind::Variant(_, items) => {
                let how = match &e.kind {
                    ExprKind::Tuple(_) => "stored in a tuple",
                    ExprKind::Struct(_) => "stored in a struct",
                    _ => "stored in an enum's variant",
                };
                for item in items {
                    let loans = self.expr(item, true);
                    self.no_escape(item, &loans, how);
                }
                none
            }
            ExprKind::Let(local, value, body) => {
                let loans = self.expr(value, true);
                self.hold(*local, loans);
                self.expr(body, consume)
            }
            ExprKind::Print(parts) => {
                for part in parts {
                    if let PrintPart::Value(value) = part {
                        self.expr(value, false);
                    }
                }
                none
            }
            ExprKind::If(s) => {
                self.expr(&s.cond, false);
                let id = self.construct();
                let before = self.holders.clone();
                self.frames.push(Frame::Branch(id, 0));
                let mut loans = self.block(&s.then_block);
                self.frames.pop();
                let after_then = std::mem::replace(&mut self.holders, before);
                if let Some(other) = &s.else_block {
                    self.frames.push(Frame::Branch(id, 1));
                    loans.extend(self.block(other));
                    self.frames.pop();
                }
                self.holders = union(after_then, std::mem::take(&mut self.holders));
                loans
            }
            ExprKind::Match(m) => {
                // What a pattern binds holds what the value held.
                let value_loans = self.expr(&m.value, false);
                let id = self.construct();
                let before = self.holders.clone();
                let mut after = HashMap::new();
                let mut loans = BTreeSet::new();
                for (i, arm) in m.arms.iter().enumerate() {
                    self.holders = before.clone();
                    let mut bound = Vec::new();
                    bindings(&arm.pattern, &mut |local| bound.push((local, Type::Unit, m.value.span.clone())));
                    for (local, ..) in &bound {
                        self.hold(*local, value_loans.clone());
                    }
                    self.frames.push(Frame::Branch(id, i));
                    if let Some(guard) = &arm.guard {
                        self.expr(guard, false);
                    }
                    let arm_loans = self.block(&arm.body);
                    self.drop_locals(&bound, &arm_loans);
                    loans.extend(arm_loans);
                    self.frames.pop();
                    after = union(after, std::mem::take(&mut self.holders));
                }
                self.holders = after;
                loans
            }
        }
    }

    /// The indexes used in a place, as in `v[i + 1].x`, which are evaluated
    /// when the place is.
    fn index_operands(&mut self, e: &Expr) {
        match &e.kind {
            ExprKind::Index(base, index) => {
                self.index_operands(base);
                self.expr(index, true);
            }
            ExprKind::Field(base, _) | ExprKind::Deref(base) => self.index_operands(base),
            _ => {}
        }
    }

    /// `&inner`, `&mut inner`, or a `BStr` view of it: a loan on the place.
    /// A temporary is a place of its own, which evaluating this again
    /// replaces, as if assigning to it.
    fn borrow(&mut self, e: &Expr, inner: &Expr, mutable: bool) -> BTreeSet<usize> {
        // A global cannot change, so borrowing it needs no loan.
        if let ExprKind::Global(_) = inner.kind {
            return BTreeSet::new();
        }
        let (local, path) = match place(inner) {
            Some(found) => found,
            None => {
                self.expr(inner, false);
                let next = FIRST_TEMPORARY + self.temporary_ids.len();
                let key = (inner.span.start, inner.span.end);
                let local = *self.temporary_ids.entry(key).or_insert(LocalId(next));
                self.order += 1;
                let temporary = Expr {
                    kind: ExprKind::Local(local),
                    ty: inner.ty.clone(),
                    span: inner.span.clone(),
                };
                self.access(&temporary, local, &[], Access::Write);
                (local, Vec::new())
            }
        };
        self.order += 1;
        self.record_use(local, &inner.span);
        let access = if mutable { Access::BorrowMut } else { Access::Borrow };
        self.access(inner, local, &path, access);
        let mut loans: BTreeSet<usize> = BTreeSet::new();
        // Borrowing through a reference keeps what it borrows borrowed, and
        // so does borrowing text that may be a view.
        if path.first() == Some(&DEREF) || inner.ty.is_bstr_like() {
            loans.extend(self.held_by(local));
        }
        // The same borrow, met again around a loop, is the same loan, so that
        // what variables hold stops changing.
        let same = self.loans.iter().position(|l| {
            !l.outside && l.local == local && l.path == path && l.mutable == mutable && l.span == e.span
        });
        let id = match same {
            Some(id) => id,
            None => {
                let name = self.name(inner);
                self.loans.push(Loan {
                    local,
                    path,
                    mutable,
                    outside: false,
                    name,
                    span: e.span.clone(),
                });
                self.loans.len() - 1
            }
        };
        loans.insert(id);
        loans
    }

    /// A call. Its arguments' loans last until it returns. When `generic`,
    /// what it returns may be text it was given, so it holds their loans.
    fn call(&mut self, e: &Expr, args: &[Expr], generic: bool) -> BTreeSet<usize> {
        let held = self.temporaries.len();
        let mut given = BTreeSet::new();
        for arg in args {
            let loans = self.expr(arg, true);
            if arg.ty.is_bstr_like() {
                given.extend(loans.iter().copied());
            }
            self.temporaries.extend(loans.into_iter().map(|loan| (loan, Held::Call)));
        }
        self.temporaries.truncate(held);
        if !generic || !e.ty.contains_bstr() {
            return BTreeSet::new();
        }
        if e.ty.is_bstr_like() {
            return given;
        }
        // Text it was given could be kept in what it returns.
        self.no_escape(e, &given, "kept in what it returns");
        BTreeSet::new()
    }

    /// Report text that may be a view of a `String`, or a reference, being
    /// stored or returned: `how` says which.
    fn no_escape(&mut self, e: &Expr, loans: &BTreeSet<usize>, how: &str) {
        if !self.checking || loans.is_empty() || !e.ty.contains_bstr() {
            return;
        }
        if !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        let loan = &self.loans[*loans.iter().next().expect("not empty")];
        let mut error = Diagnostic::error("E0239", format!("a view of a `String` cannot be {}", how))
            .primary(e.span.clone(), "this text may be a view");
        error = if loan.outside {
            error.note(format!(
                "it comes from the parameter `{}`, which may be a view of the caller's `String`",
                loan.name
            ))
        } else {
            error.secondary(loan.span.clone(), format!("a view of `{}`", loan.name))
        };
        error = error.help(if how == "returned" {
            "return a `String` instead, made with `.to_string()`"
        } else {
            "store a `String` instead, made with `.to_string()`"
        });
        self.errors.push(error);
    }

    /// Check one use of a place against the loans that are live there.
    fn access(&mut self, e: &Expr, local: LocalId, path: &[usize], access: Access) {
        if !self.checking {
            return;
        }
        let here = self.point(&e.span);
        // Each live loan, and what keeps it live: a later use, or else the
        // construct holding it.
        let mut live: Vec<(usize, Result<Point, Held>)> = self
            .temporaries
            .iter()
            .map(|&(loan, why)| (loan, Err(why)))
            .collect();
        for (holder, loans) in &self.holders {
            if let Some(later) = self.next_use(*holder, &here) {
                live.extend(loans.iter().map(|&loan| (loan, Ok(later.clone()))));
            }
        }
        // Holders are in no particular order: report the use that comes
        // first, so that the same program always gets the same message.
        live.sort_by_key(|(loan, later)| (later.as_ref().map_or(0, |p| p.order + 1), *loan));
        let conflict = live.into_iter().find(|(id, _)| {
            let loan = &self.loans[*id];
            !loan.outside
                && loan.local == local
                && overlaps(&loan.path, path)
                && match access {
                    Access::Read | Access::Borrow => loan.mutable,
                    Access::Write | Access::Move | Access::BorrowMut | Access::Drop => true,
                }
        });
        if let Some((id, later)) = conflict {
            self.report(e, access, id, later);
        }
    }

    /// The first use of a local that can come after a point, if any.
    fn next_use(&self, local: LocalId, here: &Point) -> Option<Point> {
        self.uses
            .get(&local)?
            .iter()
            .filter(|u| u.after(here))
            .min_by_key(|u| u.order)
            .cloned()
    }

    fn report(&mut self, e: &Expr, access: Access, loan: usize, later: Result<Point, Held>) {
        if !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        let temporary = matches!(e.kind, ExprKind::Local(id) if id.0 >= FIRST_TEMPORARY);
        let name = if temporary { "this temporary value".to_string() } else { format!("`{}`", self.name(e)) };
        let loan = &self.loans[loan];
        let kind = if loan.mutable { "mutably " } else { "" };
        let message = match access {
            Access::Read => format!("cannot use {} while it is mutably borrowed", name),
            Access::Write if temporary => {
                "a temporary value is replaced while still borrowed, the next time round".to_string()
            }
            Access::Write => format!("cannot change {} while it is borrowed", name),
            Access::Move => format!("cannot move {} while it is borrowed", name),
            Access::Borrow => format!("cannot borrow {} while it is mutably borrowed", name),
            Access::BorrowMut => format!("cannot borrow {} as mutable while it is borrowed", name),
            Access::Drop => format!("{} does not live long enough", name),
        };
        let loan_name = if temporary { "the temporary value".to_string() } else { format!("`{}`", loan.name) };
        let mut error = Diagnostic::error("E0232", message);
        error = match access {
            Access::Drop => error
                .primary(e.span.clone(), "declared here, and dropped at the end of its block")
                .secondary(loan.span.clone(), format!("{} is {}borrowed here", loan_name, kind)),
            _ => error
                .primary(e.span.clone(), "here")
                .secondary(loan.span.clone(), format!("{} is {}borrowed here", loan_name, kind)),
        };
        error = match later {
            Ok(later) => error.secondary(later.span, "and the borrow is used later here"),
            Err(Held::BlockValue) => error.note("the borrow is still held when the block ends"),
            Err(Held::Call) => error.note("the borrow lasts until the call it is passed to returns"),
            Err(Held::Loop) => error.note("the loop keeps it borrowed while it runs"),
            Err(Held::Added) => error.note("what is added is still read while it changes"),
        };
        if temporary {
            error = error.help("store the value in a variable first, so it lasts");
        }
        self.errors.push(error);
    }

    /// How a place is written: `x`, `p.pos` or `*r`.
    fn name(&self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Local(id) => self.names.get(id).cloned().unwrap_or_else(|| "value".to_string()),
            ExprKind::Field(base, index) => {
                let field = match &base.ty {
                    Type::Struct(named, _) => self.types.structs[named.id].fields[*index].name.clone(),
                    _ => index.to_string(),
                };
                match &base.kind {
                    // `r.x` reads better than `(*r).x`.
                    ExprKind::Deref(inner) => format!("{}.{}", self.name(inner), field),
                    _ => format!("{}.{}", self.name(base), field),
                }
            }
            ExprKind::Deref(inner) => format!("*{}", self.name(inner)),
            _ => "value".to_string(),
        }
    }
}

/// The variable a place starts at, and its path of field indexes, with
/// `DEREF` for each reference followed.
fn place(e: &Expr) -> Option<(LocalId, Vec<usize>)> {
    match &e.kind {
        ExprKind::Local(id) => Some((*id, Vec::new())),
        ExprKind::Field(base, index) => {
            let (local, mut path) = place(base)?;
            path.push(*index);
            Some((local, path))
        }
        ExprKind::Deref(inner) => {
            let (local, mut path) = place(inner)?;
            path.push(DEREF);
            Some((local, path))
        }
        // Any item of a `Vec` may be any other, so it stands for them all.
        ExprKind::Index(base, _) => {
            let (local, mut path) = place(base)?;
            path.push(INDEX);
            Some((local, path))
        }
        _ => None,
    }
}

/// The names a pattern binds.
fn bindings(pattern: &Pattern, found: &mut impl FnMut(LocalId)) {
    match pattern {
        Pattern::Bind(local) => found(*local),
        Pattern::Tuple(items) | Pattern::Variant(_, items) | Pattern::Or(items) => {
            items.iter().for_each(|p| bindings(p, found))
        }
        Pattern::Wildcard | Pattern::Int(_) | Pattern::Bool(_) | Pattern::Str(_) => {}
    }
}
