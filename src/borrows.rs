//! Checks that references never let a value change while it is borrowed.
//!
//! `&x` and `&mut x` create loans on the place `x`. While a `&mut` loan is
//! live, nothing else may use the place; while a `&` loan is live, it may be
//! read but not changed, moved or borrowed as `&mut`.
//!
//! A loan is held by the reference variables it was stored in, and by a call
//! argument until the call returns. It is live while something holding it
//! will still be used: borrows end at their last use, as in Rust, rather than
//! at the end of a scope. As references cannot yet be stored in fields or
//! returned, this only has to follow one function at a time.
//!
//! "Will still be used" is decided by numbering the expressions in the order
//! they are evaluated, with two corrections: a use in another branch of the
//! same `if` or `match` never comes after, and anything in the same loop may,
//! the next time around.

use crate::diagnostics::{Diagnostic, Span};
use crate::typed::{Block, Bounds, Expr, ExprKind, Function, LocalId, PrintPart, Program, Stmt, Type, Types};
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
}

/// The loans each reference variable may hold at a point.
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
    temporaries: Vec<usize>,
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
            errors: Vec::new(),
            reported: HashSet::new(),
        }
    }

    fn function(&mut self, function: &Function) {
        self.block(&function.body);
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

    fn block(&mut self, block: &Block) -> BTreeSet<usize> {
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
        match &block.value {
            Some(value) => self.expr(value, false),
            None => BTreeSet::new(),
        }
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Let { local, value, .. } => {
                let loans = self.expr(value, true);
                self.hold(*local, loans);
            }
            Stmt::LetPattern { value, .. } => {
                self.expr(value, true);
            }
            Stmt::Assign(target, value) => {
                let loans = self.expr(value, true);
                self.order += 1;
                match place(target) {
                    // A new value for a reference variable: it holds only the new loans.
                    Some((local, path)) if path.is_empty() => {
                        self.access(target, local, &path, Access::Write);
                        self.hold(local, loans);
                    }
                    Some((local, path)) => {
                        self.record_use(local, &target.span);
                        self.access(target, local, &path, Access::Write);
                    }
                    None => {
                        self.expr(target, false);
                    }
                }
            }
            Stmt::Expr(e) => {
                self.expr(e, false);
            }
            Stmt::Return(value) => {
                if let Some(value) = value {
                    self.expr(value, true);
                }
            }
            Stmt::While(cond, body) => self.loop_body(Some(cond), body),
            Stmt::Loop(body) => self.loop_body(None, body),
            Stmt::For(f) => {
                self.expr(&f.start, true);
                self.expr(&f.end, true);
                self.loop_body(None, &f.body);
            }
            Stmt::Break | Stmt::Continue => {}
        }
    }

    /// Go around a loop until the loans its variables may hold stop changing.
    /// Each time round sees the same numbering, as the first pass did.
    fn loop_body(&mut self, cond: Option<&Expr>, body: &Block) {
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
            self.block(body);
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

    fn record_use(&mut self, local: LocalId, span: &Span) {
        if !self.checking {
            let point = self.point(span);
            self.uses.entry(local).or_default().push(point);
        }
    }

    /// Check an expression, returning the loans its value holds if it is a
    /// reference. `consume` is whether its value is taken, which for a place
    /// that is not `Copy` moves it.
    fn expr(&mut self, e: &Expr, consume: bool) -> BTreeSet<usize> {
        self.order += 1;
        if let Some((local, path)) = place(e) {
            self.record_use(local, &e.span);
            let access = if consume && !self.types.is_copy_where(&e.ty, self.bounds) {
                Access::Move
            } else {
                Access::Read
            };
            self.access(e, local, &path, access);
            // A reference variable passes on the loans it holds.
            return match &e.ty {
                Type::Ref(..) if path.is_empty() => self.holders.get(&local).cloned().unwrap_or_default(),
                _ => BTreeSet::new(),
            };
        }
        let none = BTreeSet::new();
        match &e.kind {
            ExprKind::AddressOf(inner, mutable) => {
                let Some((local, path)) = place(inner) else {
                    // A temporary: nothing else can reach it.
                    self.expr(inner, false);
                    return none;
                };
                self.order += 1;
                self.record_use(local, &inner.span);
                let access = if *mutable { Access::BorrowMut } else { Access::Borrow };
                self.access(inner, local, &path, access);
                let mut loans: BTreeSet<usize> = BTreeSet::new();
                // Borrowing through a reference keeps what it borrows borrowed.
                if path.first() == Some(&DEREF) {
                    loans.extend(self.holders.get(&local).cloned().unwrap_or_default());
                }
                let name = self.name(inner);
                self.loans.push(Loan {
                    local,
                    path,
                    mutable: *mutable,
                    name,
                    span: e.span.clone(),
                });
                loans.insert(self.loans.len() - 1);
                loans
            }
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Unit
            | ExprKind::Local(_)
            | ExprKind::Error => none,
            ExprKind::Neg(inner) | ExprKind::Not(inner) | ExprKind::Cast(inner) => {
                self.expr(inner, true);
                none
            }
            ExprKind::Deref(inner) => {
                self.expr(inner, false);
                none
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
            // Arguments' loans last until the call returns.
            ExprKind::Call(_, _, args) | ExprKind::TraitCall(_, _, _, args) => {
                let held = self.temporaries.len();
                for arg in args {
                    let loans = self.expr(arg, true);
                    self.temporaries.extend(loans);
                }
                self.temporaries.truncate(held);
                none
            }
            ExprKind::Tuple(items) | ExprKind::Struct(items) | ExprKind::Variant(_, items) => {
                for item in items {
                    self.expr(item, true);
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
                self.expr(&m.value, false);
                let id = self.construct();
                let before = self.holders.clone();
                let mut after = HashMap::new();
                let mut loans = BTreeSet::new();
                for (i, arm) in m.arms.iter().enumerate() {
                    self.holders = before.clone();
                    self.frames.push(Frame::Branch(id, i));
                    if let Some(guard) = &arm.guard {
                        self.expr(guard, false);
                    }
                    loans.extend(self.block(&arm.body));
                    self.frames.pop();
                    after = union(after, std::mem::take(&mut self.holders));
                }
                self.holders = after;
                loans
            }
        }
    }

    /// Check one use of a place against the loans that are live there.
    fn access(&mut self, e: &Expr, local: LocalId, path: &[usize], access: Access) {
        if !self.checking {
            return;
        }
        let here = self.point(&e.span);
        let mut live: Vec<(usize, Option<Point>)> = self
            .temporaries
            .iter()
            .map(|&loan| (loan, None))
            .collect();
        for (holder, loans) in &self.holders {
            if let Some(later) = self.next_use(*holder, &here) {
                live.extend(loans.iter().map(|&loan| (loan, Some(later.clone()))));
            }
        }
        let conflict = live.into_iter().find(|(id, _)| {
            let loan = &self.loans[*id];
            loan.local == local
                && overlaps(&loan.path, path)
                && match access {
                    Access::Read | Access::Borrow => loan.mutable,
                    Access::Write | Access::Move | Access::BorrowMut => true,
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

    fn report(&mut self, e: &Expr, access: Access, loan: usize, later: Option<Point>) {
        if !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        let name = self.name(e);
        let loan = &self.loans[loan];
        let kind = if loan.mutable { "mutably " } else { "" };
        let message = match access {
            Access::Read => format!("cannot use `{}` while it is mutably borrowed", name),
            Access::Write => format!("cannot change `{}` while it is borrowed", name),
            Access::Move => format!("cannot move `{}` while it is borrowed", name),
            Access::Borrow => format!("cannot borrow `{}` while it is mutably borrowed", name),
            Access::BorrowMut => format!("cannot borrow `{}` as mutable while it is borrowed", name),
        };
        let mut error = Diagnostic::error("E0232", message)
            .primary(e.span.clone(), "here")
            .secondary(loan.span.clone(), format!("`{}` is {}borrowed here", loan.name, kind));
        error = match later {
            Some(later) => error.secondary(later.span, "and the borrow is used later here"),
            None => error.note("the borrow lasts until the call it is passed to returns"),
        };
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
        _ => None,
    }
}
