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
//! of a scope. A variable holds each loan at a part of its value, a path of
//! field indexes, so that one field of a struct or tuple does not keep
//! another's borrows alive. What is behind a reference or in a `Vec` is not
//! told apart.
//!
//! A `BStr` view of a `String` is a loan too. What a parameter borrows is an
//! "outside" loan, which conflicts with nothing here: the caller checks it.
//! A function's result may only hold the outside loans of the parameters the
//! elision rules allow. A borrow stored through a parameter, into the
//! caller's value, must come from another parameter: each function records
//! which parameters flow into which, and each call applies that, so after
//! `add(&mut names, &s)` the caller's `names` holds the loan on `s`. Those
//! flows are worked out for every function together, again and again until
//! they stop changing, as functions may call each other.
//!
//! "Will still be used" is decided by numbering the expressions in the order
//! they are evaluated, with two corrections: a use in another branch of the
//! same `if` or `match` never comes after, and anything in the same loop may,
//! the next time around.

use crate::diagnostics::{Diagnostic, Span};
use crate::typed::{
    Block, Bounds, CaptureMode, Closure, Expr, ExprKind, ForSource, Function, LocalId, Pattern, PrintPart, Program,
    Stmt, Type, Types,
    VecOp,
};
use std::collections::{BTreeSet, HashMap, HashSet};

/// Which parameter's borrows, by position, a function may store into what
/// which other parameter points to: `(from, into)`.
type Flows = BTreeSet<(usize, usize)>;

pub fn check(program: &Program) -> Vec<Diagnostic> {
    let mut flows: Vec<Flows> = vec![Flows::new(); program.functions.len()];
    // Flows only grow, so this ends; the last time round, nothing changed,
    // so its errors were found with every flow known.
    loop {
        let mut errors = Vec::new();
        let mut changed = false;
        for (i, function) in program.functions.iter().enumerate() {
            // First record where each local is used, then check with that known.
            let mut collect = Borrows::new(program, function, &flows, HashMap::new(), false);
            collect.function(function);
            let uses = collect.uses;
            let mut check = Borrows::new(program, function, &flows, uses, true);
            check.function(function);
            let (found, function_errors) = (check.found, check.errors);
            errors.extend(function_errors);
            if !found.is_subset(&flows[i]) {
                flows[i].extend(found);
                changed = true;
            }
        }
        if !changed {
            return errors;
        }
    }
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

/// The loans a value holds, each with the part of the value holding it: a
/// path of field indexes, where the empty path means any part.
type Loans = BTreeSet<(Vec<usize>, usize)>;

/// Where each local is used, and the part of it used.
type Uses = HashMap<LocalId, Vec<(Point, Vec<usize>)>>;

/// The loans each variable may hold at a point.
type Holders = HashMap<LocalId, Loans>;

/// The loans themselves, whatever part holds them.
fn flat(loans: &Loans) -> BTreeSet<usize> {
    loans.iter().map(|(_, loan)| *loan).collect()
}

/// Loans held by the whole of a value.
fn whole(loans: impl IntoIterator<Item = usize>) -> Loans {
    loans.into_iter().map(|loan| (Vec::new(), loan)).collect()
}

/// What the part of a value at `path` holds. Past a reference or an item of
/// a `Vec`, parts are not told apart.
fn project(loans: &Loans, path: &[usize]) -> Loans {
    let fields = path.iter().position(|&p| p == DEREF || p == INDEX).unwrap_or(path.len());
    let (prefix, beyond) = (&path[..fields], fields < path.len());
    loans
        .iter()
        .filter_map(|(at, loan)| {
            let rest = if at.starts_with(prefix) {
                at[prefix.len()..].to_vec()
            } else if prefix.starts_with(at) {
                Vec::new()
            } else {
                return None;
            };
            Some((if beyond { Vec::new() } else { rest }, *loan))
        })
        .collect()
}

/// Loans held by field `index` of a new value.
fn inside(loans: Loans, index: usize) -> Loans {
    loans
        .into_iter()
        .map(|(mut at, loan)| {
            at.insert(0, index);
            (at, loan)
        })
        .collect()
}

struct Borrows<'a> {
    types: &'a Types,
    /// Every function, for what each call's result may borrow.
    functions: &'a [Function],
    /// What each function stores from one parameter through another.
    flows: &'a [Flows],
    /// This function's flows, found while checking it.
    found: Flows,
    /// Each parameter's position.
    param_index: HashMap<LocalId, usize>,
    /// The parameters the function's result may borrow from, and in a
    /// closure what it borrowed.
    returnable: Vec<LocalId>,
    /// In a closure's body, the locals standing for what it captured.
    captures: HashMap<LocalId, CaptureMode>,
    /// Whether this is a closure's body.
    closure: bool,
    /// Whether this is the standard library's code, whose closures may keep
    /// what they are given: `std::sync`'s channels do, and only take values
    /// that hold no borrows.
    trusted: bool,
    names: &'a HashMap<LocalId, String>,
    /// The bounds of the function's type parameters.
    bounds: &'a [Bounds],
    checking: bool,
    /// Where each local is used, recorded by the first pass.
    uses: Uses,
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
    fn new(
        program: &'a Program,
        function: &'a Function,
        flows: &'a [Flows],
        uses: Uses,
        checking: bool,
    ) -> Self {
        Borrows {
            types: &program.types,
            functions: &program.functions,
            flows,
            found: Flows::new(),
            param_index: function.params.iter().enumerate().map(|(i, (local, _))| (*local, i)).collect(),
            returnable: function.ret_borrows.iter().map(|&i| function.params[i].0).collect(),
            captures: HashMap::new(),
            closure: false,
            trusted: function.name.starts_with("std::"),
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

    /// A checker for the body of a closure in this one's function: its
    /// parameters, and the locals standing for what it captured, are given
    /// to it from outside.
    fn for_closure(&self, closure: &Closure, uses: Uses, checking: bool) -> Borrows<'a> {
        let param_types: Vec<Type> = closure.params.iter().map(|(_, t)| t.clone()).collect();
        let mut returnable: Vec<LocalId> = self
            .types
            .returned_borrows(&param_types, &closure.ret, false)
            .into_iter()
            .map(|i| closure.params[i].0)
            .collect();
        // What it borrowed is the caller's for as long as the closure is
        // used, which the call's result is kept to; what it owns is not.
        returnable.extend(closure.captures.iter().filter(|c| c.mode != CaptureMode::Value).map(|c| c.local));
        Borrows {
            types: self.types,
            functions: self.functions,
            flows: self.flows,
            found: Flows::new(),
            param_index: closure.params.iter().enumerate().map(|(i, (local, _))| (*local, i)).collect(),
            returnable,
            captures: closure.captures.iter().map(|c| (c.local, c.mode)).collect(),
            closure: true,
            trusted: self.trusted,
            names: self.names,
            bounds: self.bounds,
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

    /// Check a closure's body, as a function of its own.
    fn check_closure(&mut self, closure: &Closure) {
        let mut inputs: Vec<(LocalId, Type)> = closure.params.clone();
        inputs.extend(closure.captures.iter().map(|c| (c.local, c.place.ty.clone())));
        let mut collect = self.for_closure(closure, HashMap::new(), false);
        collect.run(&inputs, &closure.body);
        let uses = collect.uses;
        let mut check = self.for_closure(closure, uses, true);
        check.run(&inputs, &closure.body);
        self.errors.extend(check.errors);
    }

    fn function(&mut self, function: &Function) {
        self.run(&function.params, &function.body);
    }

    /// Check a body given `inputs` from outside.
    fn run(&mut self, inputs: &[(LocalId, Type)], body: &Block) {
        // What a parameter borrows is outside: it outlives the call. A value
        // of a type parameter may hold borrows too.
        for (local, ty) in inputs {
            if self.types.may_borrow(ty, true) {
                let name = self.names.get(local).cloned().unwrap_or_default();
                self.loans.push(Loan {
                    local: *local,
                    path: Vec::new(),
                    mutable: false,
                    outside: true,
                    name,
                    span: Span::default(),
                });
                self.hold(*local, whole([self.loans.len() - 1]));
            }
        }
        self.body = true;
        let loans = self.block(body);
        if let Some(value) = &body.value {
            self.check_return(value, &loans);
        }
    }

    /// What a function returns may only borrow from the parameters its
    /// signature says, by the elision rules: never from its own variables,
    /// which are dropped as it returns.
    fn check_return(&mut self, e: &Expr, loans: &Loans) {
        if !self.checking || !self.types.may_borrow(&e.ty, true) {
            return;
        }
        for id in flat(loans) {
            let loan = &self.loans[id];
            // Borrowing through a reference: what that reference borrows
            // is among the loans too, and decides.
            if loan.path.contains(&DEREF) {
                continue;
            }
            // What a closure's captures borrow from elsewhere outlives it, as
            // a parameter's does.
            if loan.outside && (self.returnable.contains(&loan.local) || self.captures.contains_key(&loan.local)) {
                continue;
            }
            // A borrow of what a closure borrowed points to the caller's.
            if self.captures.get(&loan.local).is_some_and(|m| *m != CaptureMode::Value) {
                continue;
            }
            if !self.reported.insert((e.span.start, e.span.end)) {
                return;
            }
            let error = if self.captures.contains_key(&loan.local) {
                let owned = self.names.get(&loan.local).cloned().unwrap_or_else(|| loan.name.clone());
                Diagnostic::error("E0249", format!("a closure cannot return a borrow of `{}`, which it owns", owned))
                    .primary(e.span.clone(), format!("borrows from `{}`", owned))
                    .note("the closure, and what it owns, may be dropped while the borrow is still used")
                    .help("return a copy, or capture it by borrowing, without `move`")
            } else if self.closure && loan.outside {
                Diagnostic::error("E0246", format!("this returns a borrow of `{}`, which the closure may not", loan.name))
                    .primary(e.span.clone(), format!("borrows from `{}`", loan.name))
                    .note("by the elision rules, its result may only borrow from its parameters if it has one that holds a borrow")
            } else if loan.outside {
                Diagnostic::error("E0246", format!("this returns a borrow of `{}`, not of `self`", loan.name))
                    .primary(e.span.clone(), format!("borrows from `{}`", loan.name))
                    .note("a method taking `&self` or `&mut self` can only return borrows of `self`")
                    .help("return an owned value, or make it a function taking both as parameters")
            } else {
                let temporary = loan.local.0 >= FIRST_TEMPORARY;
                let what = if temporary { "a temporary value".to_string() } else { format!("`{}`", loan.name) };
                let mut error = Diagnostic::error("E0239", format!("cannot return a borrow of {}", what))
                    .primary(e.span.clone(), "this is returned")
                    .secondary(loan.span.clone(), format!("{} is borrowed here", what))
                    .note(format!("{} is dropped when the function returns", what));
                error = if let Type::Fn(..) = e.ty {
                    error.help("make it a `move` closure, which owns what it captures")
                } else if self.types.may_borrow(&e.ty, false) && e.ty.contains_bstr() {
                    error.help("return a `String` instead, made with `.to_string()`")
                } else {
                    error.help("return an owned value instead")
                };
                error
            };
            self.errors.push(error);
            return;
        }
    }

    /// A value holding `loans` is stored into a part of the place `target`,
    /// rooted at `local` along `path`, which then holds them too: in place
    /// of what that part held if `replace`, else as well, as when pushing.
    /// Stored through a reference, it goes into what the reference borrows.
    fn store_into(&mut self, target: &Expr, local: LocalId, path: &[usize], loans: &Loans, replace: bool) {
        if loans.is_empty() {
            return;
        }
        if let Some(deref) = path.iter().position(|&p| p == DEREF) {
            let references = flat(&project(&self.held_by(local), &path[..deref]));
            self.store_through(target, &references, loans, false);
            return;
        }
        // What a closure captured outlives the call, like what a parameter
        // points to: storing into it is storing outside.
        if self.captures.contains_key(&local) {
            let outside: BTreeSet<usize> =
                self.loans.iter().position(|l| l.outside && l.local == local).into_iter().collect();
            self.store_through(target, &outside, loans, false);
            return;
        }
        let entry = self.holders.entry(local).or_default();
        match path.iter().position(|&p| p == INDEX) {
            // One part, and only it, gets a new value.
            None if replace => {
                entry.retain(|(at, _)| !at.starts_with(path));
                entry.extend(loans.iter().map(|(at, loan)| ([path, at].concat(), *loan)));
            }
            // An item of a `Vec` could be any of them.
            found => {
                let prefix = &path[..found.unwrap_or(path.len())];
                entry.extend(flat(loans).into_iter().map(|loan| (prefix.to_vec(), loan)));
            }
        }
    }

    /// Store a value holding `loans` into what the references holding
    /// `references` point to, which then holds them; only a `&mut` can be
    /// stored through. A reference that came from a parameter points into
    /// the caller's value, so only a borrow from another parameter may go
    /// there, which is recorded as a flow. `by_call` is whether a call does
    /// the storing, for the message.
    fn store_through(&mut self, target: &Expr, references: &BTreeSet<usize>, loans: &Loans, by_call: bool) {
        let loans = flat(loans);
        for &reference in references {
            let into = &self.loans[reference];
            if !into.outside {
                if into.mutable {
                    let (owner, path) = (into.local, into.path.clone());
                    let fields = path.iter().position(|&p| p == DEREF || p == INDEX).unwrap_or(path.len());
                    let entry = self.holders.entry(owner).or_default();
                    entry.extend(loans.iter().map(|&loan| (path[..fields].to_vec(), loan)));
                }
                continue;
            }
            for &loan in &loans {
                let from = &self.loans[loan];
                // Through a reference, what it borrows is among the loans
                // too, and decides.
                if loan == reference || from.path.contains(&DEREF) {
                    continue;
                }
                // Into what a closure captured: what it holds from outside,
                // and borrows of what it captured, were stored there when it
                // was made. What it was given was not.
                if self.captures.contains_key(&into.local) {
                    if self.captures.contains_key(&from.local) {
                        continue;
                    }
                    if from.outside && self.trusted {
                        continue;
                    }
                    if from.outside {
                        if !self.checking || !self.reported.insert((target.span.start, target.span.end)) {
                            return;
                        }
                        let (given, captured) = (from.name.clone(), into.name.clone());
                        self.errors.push(
                            Diagnostic::error(
                                "E0250",
                                format!("a closure cannot store a borrow it was given in `{}`, which it captured", captured),
                            )
                            .primary(target.span.clone(), format!("`{}` is stored here", given))
                            .note(format!("nothing says how long what `{}` borrows lasts", given))
                            .help("store an owned copy instead, such as `.to_string()` or `.clone()`"),
                        );
                        return;
                    }
                }
                if from.outside {
                    if let (Some(&i), Some(&j)) = (self.param_index.get(&from.local), self.param_index.get(&into.local)) {
                        self.found.insert((i, j));
                        continue;
                    }
                }
                if !self.checking || !self.reported.insert((target.span.start, target.span.end)) {
                    return;
                }
                let into = &self.loans[reference];
                let temporary = from.local.0 >= FIRST_TEMPORARY;
                let stored = if temporary { "a temporary value".to_string() } else { format!("`{}`", from.name) };
                let mut error =
                    Diagnostic::error("E0247", format!("cannot store a borrow of {} through `{}`", stored, into.name))
                        .primary(target.span.clone(), if by_call { "the call stores it here" } else { "stored here" });
                if !temporary {
                    error = error.secondary(from.span.clone(), format!("`{}` is borrowed here", from.name));
                }
                error = error
                    .note(format!("`{}` points into the caller's value, which outlives {}", into.name, stored))
                    .note("a borrow stored through a parameter must come from a parameter");
                self.errors.push(error);
                return;
            }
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
    fn block(&mut self, block: &Block) -> Loans {
        let is_body = std::mem::take(&mut self.body);
        let mut declared = Vec::new();
        for stmt in &block.stmts {
            match stmt {
                Stmt::Let { local, ty, value, .. } => declared.push((*local, ty.clone(), value.span.clone())),
                Stmt::LetPattern { pattern, value, .. } => {
                    bindings(pattern, &[], &mut |local, _| declared.push((local, Type::Unit, value.span.clone())))
                }
                _ => {}
            }
            self.stmt(stmt);
        }
        let loans = match &block.value {
            Some(value) => self.expr(value, false),
            None => Loans::new(),
        };
        // Text returned from the body that is a view is reported as that,
        // rather than also as a variable dropped while borrowed.
        let returned_view = is_body && block.value.as_ref().is_some_and(|v| self.types.may_borrow(&v.ty, true));
        let held = if returned_view { BTreeSet::new() } else { flat(&loans) };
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
                bindings(pattern, &[], &mut |local, path| self.hold(local, project(&loans, path)));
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
                        self.record_use(local, &path, &target.span);
                        self.access(target, local, &path, Access::Write);
                        self.store_into(target, local, &path, &loans, true);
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
                    let loans = self.expr(value, true);
                    self.check_return(value, &loans);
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
                    // Each item holds what the `Vec` held.
                    ForSource::Items(e) => (flat(&self.expr(e, true)), true),
                    ForSource::ItemRefs(e, _) | ForSource::SliceItems(e) => (flat(&self.expr(e, false)), true),
                    // A `String` the loop goes through cannot change meanwhile.
                    ForSource::Chars(e) | ForSource::Bytes(e) if e.ty == Type::String && place(e).is_some() => {
                        (flat(&self.borrow(e, e, false)), false)
                    }
                    ForSource::Chars(e) | ForSource::Bytes(e) => (flat(&self.expr(e, false)), false),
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
                self.hold(*local, whole(held.iter().copied()));
            }
            let outer = self.temporaries.len();
            self.temporaries.extend(held.iter().map(|&loan| (loan, Held::Loop)));
            let loans = self.block(body);
            self.temporaries.truncate(outer);
            if let Some(variable) = &variable {
                self.drop_locals(std::slice::from_ref(variable), &flat(&loans));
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

    fn hold(&mut self, local: LocalId, loans: Loans) {
        if loans.is_empty() {
            self.holders.remove(&local);
        } else {
            self.holders.insert(local, loans);
        }
    }

    fn held_by(&self, local: LocalId) -> Loans {
        self.holders.get(&local).cloned().unwrap_or_default()
    }

    /// A use of the part of `local` at `path`. Past a reference or an item
    /// of a `Vec`, parts are not told apart.
    fn record_use(&mut self, local: LocalId, path: &[usize], span: &Span) {
        if !self.checking {
            let point = self.point(span);
            let fields = path.iter().position(|&p| p == DEREF || p == INDEX).unwrap_or(path.len());
            self.uses.entry(local).or_default().push((point, path[..fields].to_vec()));
        }
    }

    /// Check an expression, returning the loans its value holds if it is a
    /// reference or may be a view. `consume` is whether its value is taken,
    /// which for a place that is not `Copy` moves it.
    fn expr(&mut self, e: &Expr, consume: bool) -> Loans {
        self.order += 1;
        if let Some((local, path)) = place(e) {
            self.index_operands(e);
            self.record_use(local, &path, &e.span);
            let access = if consume && !self.types.is_copy_where(&e.ty, self.bounds) {
                Access::Move
            } else {
                Access::Read
            };
            self.access(e, local, &path, access);
            // A value that can hold a borrow passes on what that part of
            // its variable holds.
            return if self.types.may_borrow(&e.ty, true) {
                project(&self.held_by(local), &path)
            } else {
                Loans::new()
            };
        }
        let none = Loans::new();
        match &e.kind {
            ExprKind::AddressOf(inner, mutable) => self.borrow(e, inner, *mutable),
            // A `&mut` slice borrows as `&mut` does.
            ExprKind::View(inner) => self.borrow(e, inner, matches!(e.ty, Type::Slice(_, true))),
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
                if self.types.may_borrow(&e.ty, true) { whole(flat(&loans)) } else { none }
            }
            // A part of a new value holds what that part of the value held.
            ExprKind::Field(base, index) => {
                let loans = self.expr(base, consume && !self.types.is_copy_where(&e.ty, self.bounds));
                if self.types.may_borrow(&e.ty, true) { project(&loans, &[*index]) } else { none }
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
            // Slicing a `String` or `Vec` borrows it, as `&s` does, and so
            // does slicing a `&mut` slice in a variable, which lends it on;
            // slicing a `BStr` or `&` slice gives what it held.
            ExprKind::Slice(text, start, end, _) => {
                self.expr(start, true);
                if let Some(end) = end {
                    self.expr(end, true);
                }
                let lent = matches!(text.ty, Type::Slice(_, true)) && place(text).is_some();
                if matches!(text.ty, Type::String | Type::Vec(_)) || lent {
                    self.borrow(e, text, matches!(e.ty, Type::Slice(_, true)))
                } else {
                    whole(flat(&self.expr(text, false)))
                }
            }
            ExprKind::VecLit(items) => {
                let mut loans = BTreeSet::new();
                for item in items {
                    loans.extend(flat(&self.expr(item, true)));
                }
                whole(loans)
            }
            ExprKind::VecOp(op, values) => {
                let Some((target, rest)) = values.split_first() else {
                    return none;
                };
                // A reference to an item borrows the `Vec`, and `&mut`
                // slices of its items borrow it as `&mut`.
                if matches!(op, VecOp::First | VecOp::Last | VecOp::SplitAtMut) {
                    for value in rest {
                        self.expr(value, true);
                    }
                    return self.borrow(e, target, *op == VecOp::SplitAtMut);
                }
                if !op.changes() {
                    self.expr(target, false);
                    for value in rest {
                        self.expr(value, *op != VecOp::Contains);
                    }
                    return none;
                }
                // Like `push_str`: what is added stays in use while the
                // `Vec` changes, and is then held by it.
                let held = self.temporaries.len();
                let mut added = BTreeSet::new();
                for value in rest {
                    let loans = flat(&self.expr(value, true));
                    added.extend(loans.iter().copied());
                    self.temporaries.extend(loans.into_iter().map(|loan| (loan, Held::Added)));
                }
                self.order += 1;
                // `pop` and `remove` give an item, holding what the `Vec` did.
                let mut taken = none;
                match place(target) {
                    Some((local, mut path)) => {
                        // A slice's items are reached through it.
                        if let Type::Slice(..) = target.ty {
                            path.push(DEREF);
                        }
                        self.index_operands(target);
                        self.record_use(local, &path, &target.span);
                        self.access(target, local, &path, Access::Write);
                        self.store_into(target, local, &path, &whole(added), false);
                        if self.types.may_borrow(&e.ty, true) {
                            taken = whole(flat(&project(&self.held_by(local), &path)));
                        }
                    }
                    None => {
                        self.expr(target, false);
                    }
                }
                self.temporaries.truncate(held);
                taken
            }
            // Changes the `String` where it is, while the text added is still
            // used: `s.push_str(&s)` would read text that growing `s` freed.
            ExprKind::Append(target, text) => {
                let loans = flat(&self.expr(text, false));
                let held = self.temporaries.len();
                self.temporaries.extend(loans.into_iter().map(|loan| (loan, Held::Added)));
                self.index_operands(target);
                self.order += 1;
                match place(target) {
                    Some((local, path)) => {
                        self.record_use(local, &path, &target.span);
                        self.access(target, local, &path, Access::Write);
                    }
                    None => {
                        self.expr(target, false);
                    }
                }
                self.temporaries.truncate(held);
                none
            }
            // Arguments' loans last until the call returns; the result
            // holds those of the arguments it may borrow from.
            ExprKind::Call(id, _, args) => {
                let function = &self.functions[id.0];
                let flows = &self.flows[id.0];
                self.call(e, args, &function.ret_borrows, Some(flows))
            }
            ExprKind::FnRef(..) | ExprKind::Suspend => none,
            ExprKind::Block(b) => self.block(b),
            // The result may hold what the future held.
            ExprKind::Await(inner) => {
                let loans = self.expr(inner, true);
                if self.types.may_borrow(&e.ty, true) { whole(flat(&loans)) } else { none }
            }
            // A task may outlive anything here, so it cannot borrow.
            ExprKind::Spawn(inner) => {
                let loans = self.expr(inner, true);
                if let Some(&loan) = flat(&loans).iter().find(|&&l| !self.loans[l].path.contains(&DEREF)) {
                    if self.checking && self.reported.insert((inner.span.start, inner.span.end)) {
                        let name = self.loans[loan].name.clone();
                        self.errors.push(
                            Diagnostic::error("E0256", format!("a spawned task cannot borrow `{}`", name))
                                .primary(inner.span.clone(), "this future borrows it")
                                .note("the task may run after everything here is gone")
                                .help("give the `async fn` owned values instead"),
                        );
                    }
                }
                none
            }
            // Making a closure borrows what it captures, or takes it in for
            // `move`, and holds all of that. A place it changes may get any
            // of it stored in it when it is called, so holds it from now on.
            ExprKind::Closure(c) => {
                let mut loans = BTreeSet::new();
                for capture in &c.captures {
                    let held = match capture.mode {
                        CaptureMode::Ref => self.borrow(&capture.place, &capture.place, false),
                        CaptureMode::Mut => self.borrow(&capture.place, &capture.place, true),
                        CaptureMode::Value => self.expr(&capture.place, true),
                    };
                    loans.extend(flat(&held));
                }
                for capture in c.captures.iter().filter(|c| c.mode == CaptureMode::Mut) {
                    let Some((local, path)) = place(&capture.place) else {
                        continue;
                    };
                    if !self.types.may_borrow(&capture.place.ty, true) {
                        continue;
                    }
                    let others: BTreeSet<usize> =
                        loans.iter().copied().filter(|&l| self.loans[l].local != local).collect();
                    self.store_into(&capture.place, local, &path, &whole(others), false);
                }
                if self.checking {
                    self.check_closure(c);
                }
                whole(loans)
            }
            // Which function runs is not known here: the result may hold
            // what the arguments the elision rules allow held, and what the
            // function value itself holds, such as a closure's borrows; and
            // it may store any argument's borrows through any other. The
            // function value is used until the call returns.
            ExprKind::CallValue(callee, args) => {
                let callee_loans = flat(&self.expr(callee, false));
                let Type::Fn(params, ret) = &callee.ty else {
                    return none;
                };
                let from = self.types.returned_borrows(params, ret, false);
                let held = self.temporaries.len();
                self.temporaries.extend(callee_loans.iter().map(|&loan| (loan, Held::Call)));
                let mut result = self.call(e, args, &from, None);
                self.temporaries.truncate(held);
                if self.types.may_borrow(&e.ty, true) {
                    result.extend(whole(callee_loans));
                }
                result
            }
            // Which method runs is not known here, so it may store any
            // argument's borrows through any other.
            ExprKind::TraitCall(trait_id, method, _, args) => {
                let def = &self.types.traits[*trait_id].methods[*method];
                let self_by_ref = def.has_self && matches!(def.params.first(), Some(Type::Ref(..)));
                let from = self.types.returned_borrows(&def.params, &def.ret, self_by_ref);
                self.call(e, args, &from, None)
            }
            // A tuple, struct or variant holds what its parts held, each in
            // its field.
            ExprKind::Tuple(items) | ExprKind::Struct(items) | ExprKind::Variant(_, items) => {
                let mut loans = Loans::new();
                for (i, item) in items.iter().enumerate() {
                    loans.extend(inside(self.expr(item, true), i));
                }
                loans
            }
            ExprKind::Let(local, value, body) => {
                let loans = self.expr(value, true);
                self.hold(*local, loans);
                self.expr(body, consume)
            }
            ExprKind::Print(parts, _) => {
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
                // What a pattern binds holds what that part of the value held.
                let value_loans = self.expr(&m.value, false);
                let id = self.construct();
                let before = self.holders.clone();
                let mut after = HashMap::new();
                let mut loans = Loans::new();
                for (i, arm) in m.arms.iter().enumerate() {
                    self.holders = before.clone();
                    let mut bound = Vec::new();
                    bindings(&arm.pattern, &[], &mut |local, path| {
                        bound.push((local, Type::Unit, m.value.span.clone()));
                        self.hold(local, project(&value_loans, path));
                    });
                    self.frames.push(Frame::Branch(id, i));
                    arm.pattern.tests(&mut |test| {
                        self.expr(test, false);
                    });
                    if let Some(guard) = &arm.guard {
                        self.expr(guard, false);
                    }
                    let arm_loans = self.block(&arm.body);
                    self.drop_locals(&bound, &flat(&arm_loans));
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
    fn borrow(&mut self, e: &Expr, inner: &Expr, mutable: bool) -> Loans {
        // A global cannot change, so borrowing it needs no loan.
        if let ExprKind::Global(_) = inner.kind {
            return Loans::new();
        }
        // What a temporary holds, such as the `Vec` a returned slice
        // borrows, stays borrowed through the borrow of it.
        let mut loans = BTreeSet::new();
        let (local, path) = match place(inner) {
            Some(found) => found,
            None => {
                loans.extend(flat(&self.expr(inner, false)));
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
        self.record_use(local, &path, &inner.span);
        let access = if mutable { Access::BorrowMut } else { Access::Borrow };
        self.access(inner, local, &path, access);
        // Borrowing through a reference, wherever it is in the variable,
        // keeps what it borrows borrowed, and so does borrowing text that
        // may be a view.
        if path.contains(&DEREF) || self.types.may_borrow(&inner.ty, true) {
            loans.extend(flat(&project(&self.held_by(local), &path)));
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
        whole(loans)
    }

    /// A call. Its arguments' loans last until it returns, and the result
    /// holds those of the arguments in positions `from`. The function may
    /// also store what one argument holds through another, by its `flows`,
    /// or by any flow when which function runs is not known.
    fn call(&mut self, e: &Expr, args: &[Expr], from: &[usize], flows: Option<&Flows>) -> Loans {
        let held = self.temporaries.len();
        let mut given = Vec::new();
        let mut result = BTreeSet::new();
        for (i, arg) in args.iter().enumerate() {
            let loans = flat(&self.expr(arg, true));
            if from.contains(&i) {
                result.extend(loans.iter().copied());
            }
            self.temporaries.extend(loans.iter().map(|&loan| (loan, Held::Call)));
            given.push(loans);
        }
        self.temporaries.truncate(held);
        let pairs: Vec<(usize, usize)> = match flows {
            Some(flows) => flows.iter().copied().collect(),
            None => (0..args.len())
                .flat_map(|i| (0..args.len()).filter(move |&j| j != i).map(move |j| (i, j)))
                .collect(),
        };
        for (i, j) in pairs {
            if i < args.len() && j < args.len() && !given[i].is_empty() {
                let loans = whole(given[i].iter().copied());
                self.store_through(&args[j], &given[j].clone(), &loans, true);
            }
        }
        if self.types.may_borrow(&e.ty, true) {
            whole(result)
        } else {
            Loans::new()
        }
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
        // A loan held by a part of a variable is live while that part is.
        for (holder, loans) in &self.holders {
            for (at, loan) in loans {
                if let Some(later) = self.next_use(*holder, at, &here) {
                    live.push((*loan, Ok(later)));
                }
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

    /// The first use of the part of a local at `at`, or of what contains
    /// it, that can come after a point, if any.
    fn next_use(&self, local: LocalId, at: &[usize], here: &Point) -> Option<Point> {
        self.uses
            .get(&local)?
            .iter()
            .filter(|(u, path)| overlaps(path, at) && u.after(here))
            .min_by_key(|(u, _)| u.order)
            .map(|(u, _)| u.clone())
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

    /// How a place is written: `x`, `p.pos`, `*r` or `v[_]`.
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
            // Any item of a `Vec` or slice, as one loan stands for them all.
            ExprKind::Index(base, _) => match &base.kind {
                ExprKind::Deref(inner) => format!("{}[_]", self.name(inner)),
                _ => format!("{}[_]", self.name(base)),
            },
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
        // A slice's items are reached through it, as through a reference.
        ExprKind::Index(base, _) => {
            let (local, mut path) = place(base)?;
            if let Type::Slice(..) = base.ty {
                path.push(DEREF);
            }
            path.push(INDEX);
            Some((local, path))
        }
        _ => None,
    }
}

/// The names a pattern binds, each with the path of fields to the part of
/// the value it binds, starting from `path`.
fn bindings(pattern: &Pattern, path: &[usize], found: &mut impl FnMut(LocalId, &[usize])) {
    match pattern {
        Pattern::Bind(local) => found(*local, path),
        Pattern::Tuple(items) | Pattern::Variant(_, items) => {
            for (i, item) in items.iter().enumerate() {
                bindings(item, &[path, &[i]].concat(), found);
            }
        }
        Pattern::Or(items) => items.iter().for_each(|p| bindings(p, path, found)),
        Pattern::Wildcard | Pattern::Int(_) | Pattern::Bool(_) | Pattern::Str(_) | Pattern::Test(_) => {}
    }
}
