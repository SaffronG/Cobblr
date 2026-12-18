//! Checks that no value is used after it has been moved.
//!
//! Using a value whose type is not `Copy` moves it: passing it to a function,
//! storing it in a variable, a tuple, a struct or a variant, or returning it.
//! Printing it, comparing it, and reading a `Copy` field of it do not. After a
//! move, the place it was in cannot be used until it is assigned again.
//!
//! Places are variables with paths of field indexes, so moving `p.a` leaves
//! `p.b` usable, but not `p` as a whole. The pass follows control flow: after
//! an `if` or `match`, a place moved in any branch that finishes counts as
//! moved, and a loop is followed until what it moves stops changing, so that a
//! move in one iteration is caught when the next uses the value.

use crate::diagnostics::{Diagnostic, Span};
use crate::typed::{
    Block, Bounds, CaptureMode, Expr, ExprKind, ForSource, Function, LocalId, Pattern, PrintPart, Program, Stmt, Type, Types,
    VecOp,
    OPTION, RESULT,
};
use std::collections::{HashMap, HashSet};

pub fn check(program: &Program) -> Vec<Diagnostic> {
    let mut errors = Vec::new();
    for function in &program.functions {
        let mut moves = Moves {
            types: &program.types,
            names: &function.names,
            bounds: &function.bounds,
            state: Some(Vec::new()),
            loops: Vec::new(),
            captured: Vec::new(),
            errors: Vec::new(),
            reported: HashSet::new(),
        };
        moves.function(function);
        errors.extend(moves.errors);
    }
    errors
}

/// A place that has been moved, and where.
#[derive(Clone)]
struct Moved {
    local: LocalId,
    path: Vec<usize>,
    name: String,
    span: Span,
    ty: Type,
}

/// What has been moved at a point in the code, or `None` where the code
/// cannot be reached, such as after a `return`.
type State = Option<Vec<Moved>>;

/// Where the branches that leave a loop take what has been moved.
struct LoopFlow {
    breaks: State,
    continues: State,
}

struct Moves<'a> {
    types: &'a Types,
    names: &'a HashMap<LocalId, String>,
    /// The bounds of the function's type parameters.
    bounds: &'a [Bounds],
    state: State,
    loops: Vec<LoopFlow>,
    /// The locals standing for what the closures being checked captured,
    /// which cannot be given away: a closure may be called again.
    captured: Vec<LocalId>,
    errors: Vec<Diagnostic>,
    /// The uses already reported, as a loop is followed more than once.
    reported: HashSet<(usize, usize)>,
}

/// What may have been moved after either of two paths.
fn union(a: State, b: State) -> State {
    match (a, b) {
        (None, other) | (other, None) => other,
        (Some(mut a), Some(b)) => {
            for moved in b {
                if !a.iter().any(|m| m.local == moved.local && m.path == moved.path) {
                    a.push(moved);
                }
            }
            Some(a)
        }
    }
}

fn same_places(a: &State, b: &State) -> bool {
    match (a, b) {
        (None, None) => true,
        (Some(a), Some(b)) => {
            a.len() == b.len()
                && a.iter().all(|m| b.iter().any(|n| n.local == m.local && n.path == m.path))
        }
        _ => false,
    }
}

/// Whether one path is the other or leads into it.
fn overlaps(a: &[usize], b: &[usize]) -> bool {
    a.starts_with(b) || b.starts_with(a)
}

impl Moves<'_> {
    fn function(&mut self, function: &Function) {
        self.block(&function.body, true);
    }

    fn block(&mut self, block: &Block, consume: bool) {
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
        if let Some(value) = &block.value {
            self.expr(value, consume);
        }
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Let { local, value, .. } => {
                self.expr(value, true);
                self.declare(*local);
            }
            Stmt::LetPattern { pattern, value, .. } => {
                let consume = self.binds_moved(pattern, &value.ty);
                self.expr(value, consume);
                self.declare_bindings(pattern);
            }
            Stmt::Assign(target, value) => {
                self.expr(value, true);
                match place(target) {
                    Some((local, path)) => self.assign(local, &path, value),
                    // Through a reference: only the reference is used.
                    None => self.expr(target, false),
                }
            }
            Stmt::Expr(e) => self.expr(e, true),
            Stmt::Return(value) => {
                if let Some(value) = value {
                    self.expr(value, true);
                }
                self.state = None;
            }
            Stmt::While(cond, body) => self.loop_body(Some(cond), body, None),
            Stmt::Loop(body) => self.loop_body(None, body, None),
            Stmt::For(f) => {
                let span = match &f.source {
                    ForSource::Range { start, end, .. } => {
                        self.expr(start, true);
                        self.expr(end, true);
                        start.span.clone()
                    }
                    // The `Vec` is taken, and its items with it.
                    ForSource::Items(e) => {
                        self.expr(e, true);
                        e.span.clone()
                    }
                    ForSource::ItemRefs(e, _) | ForSource::SliceItems(e) | ForSource::Chars(e) | ForSource::Bytes(e) => {
                        self.expr(e, false);
                        e.span.clone()
                    }
                };
                // The loop's own test needs nothing moved; any body exit is like `while`.
                let cond = Expr {
                    kind: ExprKind::Bool(true),
                    ty: Type::Bool,
                    span,
                };
                self.loop_body(Some(&cond), &f.body, Some(f.local));
            }
            Stmt::Break => {
                if let Some(flow) = self.loops.last_mut() {
                    flow.breaks = union(flow.breaks.take(), self.state.take());
                }
            }
            Stmt::Continue => {
                if let Some(flow) = self.loops.last_mut() {
                    flow.continues = union(flow.continues.take(), self.state.take());
                }
            }
        }
    }

    /// Follow a loop until what is moved when it starts again stops changing.
    /// `cond` is `None` for `loop`, which only leaves through `break`.
    /// `variable` is a `for` loop's, which is new each time round.
    fn loop_body(&mut self, cond: Option<&Expr>, body: &Block, variable: Option<LocalId>) {
        let before = self.state.clone();
        let mut entry = before.clone();
        loop {
            self.state = entry.clone();
            if let Some(cond) = cond {
                self.expr(cond, false);
            }
            if let Some(variable) = variable {
                self.declare(variable);
            }
            let exit = self.state.clone();
            self.loops.push(LoopFlow {
                breaks: None,
                continues: None,
            });
            self.block(body, true);
            let flow = self.loops.pop().expect("pushed above");
            let again = union(before.clone(), union(self.state.take(), flow.continues));
            if same_places(&again, &entry) {
                self.state = match cond {
                    Some(_) => union(exit, flow.breaks),
                    None => flow.breaks,
                };
                return;
            }
            entry = again;
        }
    }

    /// `consume` is whether the value is taken, rather than only looked at.
    fn expr(&mut self, e: &Expr, consume: bool) {
        if let Some((local, path)) = place(e) {
            self.use_place(e, local, &path, consume);
            return;
        }
        match &e.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Unit
            | ExprKind::Local(_)
            | ExprKind::Error => {}
            ExprKind::Neg(inner) | ExprKind::Not(inner) | ExprKind::Cast(inner) => {
                self.expr(inner, true)
            }
            ExprKind::Binary(_, l, r) => {
                self.expr(l, true);
                self.expr(r, true);
            }
            // Comparing only looks at the values.
            ExprKind::Compare(_, l, r) | ExprKind::And(l, r) | ExprKind::Or(l, r) => {
                self.expr(l, false);
                self.expr(r, false);
            }
            ExprKind::Call(_, _, args)
            | ExprKind::TraitCall(_, _, _, args)
            | ExprKind::Tuple(args)
            | ExprKind::Struct(args) => {
                args.iter().for_each(|a| self.expr(a, true))
            }
            ExprKind::Variant(_, args) => args.iter().for_each(|a| self.expr(a, true)),
            ExprKind::FnRef(..) | ExprKind::Suspend => {}
            ExprKind::Block(b) => self.block(b, consume),
            // Awaiting or spawning a future uses it up.
            ExprKind::Await(inner) | ExprKind::Spawn(inner) => self.expr(inner, true),
            // What a `move` closure captures is taken into it; what any other
            // captures is only borrowed, so must still be there. The body is
            // followed on its own, as it runs whenever the closure is called.
            ExprKind::Closure(c) => {
                for capture in &c.captures {
                    self.expr(&capture.place, capture.mode == CaptureMode::Value);
                }
                let state = self.state.replace(Vec::new());
                let loops = std::mem::take(&mut self.loops);
                let outer = self.captured.len();
                self.captured.extend(c.captures.iter().map(|capture| capture.local));
                self.block(&c.body, true);
                self.captured.truncate(outer);
                self.loops = loops;
                self.state = state;
            }
            // The function is only looked at to call it.
            ExprKind::CallValue(callee, args) => {
                self.expr(callee, false);
                args.iter().for_each(|a| self.expr(a, true));
            }
            // A field of something that is not a variable: a temporary, or what a
            // reference points to, which only a non-`Copy` field takes from.
            ExprKind::Field(base, _) => self.expr(base, consume && !self.types.is_copy_where(&e.ty, self.bounds)),
            // Borrowing only looks at the place.
            ExprKind::AddressOf(inner, _) => self.expr(inner, false),
            ExprKind::Deref(reference) => {
                if consume && !self.types.is_copy_where(&e.ty, self.bounds) {
                    self.report_behind_reference(e);
                }
                self.expr(reference, false);
            }
            ExprKind::Let(local, value, body) => {
                self.expr(value, true);
                self.declare(*local);
                self.expr(body, consume);
            }
            ExprKind::Print(parts, _) => {
                for part in parts {
                    if let PrintPart::Value(value) = part {
                        self.expr(value, false);
                    }
                }
            }
            ExprKind::Str(_) | ExprKind::Global(_) => {}
            // An item is only lent by its `Vec`: one that is not `Copy`
            // cannot be taken out, which would leave a hole.
            ExprKind::Index(base, index) => {
                if consume && !self.types.is_copy_where(&e.ty, self.bounds) {
                    self.report_out_of_vec(e);
                }
                self.expr(base, false);
                self.expr(index, true);
            }
            ExprKind::Slice(text, start, end, _) => {
                self.expr(text, false);
                self.expr(start, true);
                if let Some(end) = end {
                    self.expr(end, true);
                }
            }
            ExprKind::VecLit(items) => items.iter().for_each(|item| self.expr(item, true)),
            // The `Vec` is only used where it is; what is added is taken,
            // and what `contains` looks for is only looked at.
            ExprKind::VecOp(op, values) => {
                if let Some((target, rest)) = values.split_first() {
                    self.expr(target, false);
                    for value in rest {
                        self.expr(value, *op != VecOp::Contains);
                    }
                }
            }
            // Joining, viewing, cloning and measuring only look at the values.
            ExprKind::Concat(parts) => parts.iter().for_each(|p| self.expr(p, false)),
            ExprKind::View(inner) | ExprKind::Clone(inner) | ExprKind::Len(inner) => self.expr(inner, false),
            // Changes the `String` where it is, which must not have been moved.
            ExprKind::Append(target, text) => {
                self.expr(target, false);
                self.expr(text, false);
            }
            ExprKind::If(s) => {
                self.expr(&s.cond, false);
                let before = self.state.clone();
                self.block(&s.then_block, true);
                let after_then = self.state.take();
                self.state = before;
                if let Some(other) = &s.else_block {
                    self.block(other, true);
                }
                self.state = union(after_then, self.state.take());
            }
            ExprKind::Match(m) => {
                // Binding part of the value by name takes that part.
                let consume = m.arms.iter().any(|a| self.binds_moved(&a.pattern, &m.value.ty));
                self.expr(&m.value, consume);
                let before = self.state.clone();
                let mut after = None;
                for arm in &m.arms {
                    self.state = before.clone();
                    self.declare_bindings(&arm.pattern);
                    arm.pattern.tests(&mut |test| self.expr(test, true));
                    if let Some(guard) = &arm.guard {
                        self.expr(guard, false);
                        self.no_move_in_guard(&before);
                    }
                    self.block(&arm.body, true);
                    after = union(after, self.state.take());
                }
                self.state = after;
            }
        }
    }

    /// A variable is declared: it is new, whatever was moved out of the one
    /// declared there before, as around a loop.
    fn declare(&mut self, local: LocalId) {
        if let Some(moved) = &mut self.state {
            moved.retain(|m| m.local != local);
        }
    }

    fn declare_bindings(&mut self, pattern: &Pattern) {
        match pattern {
            Pattern::Bind(local) => self.declare(*local),
            Pattern::Tuple(items) | Pattern::Variant(_, items) | Pattern::Or(items) => {
                items.iter().for_each(|p| self.declare_bindings(p))
            }
            Pattern::Wildcard | Pattern::Int(_) | Pattern::Bool(_) | Pattern::Str(_) | Pattern::Test(_) => {}
        }
    }

    /// Use a variable or a field of one: check that none of it has been moved,
    /// then move it if it is taken and cannot be copied.
    fn use_place(&mut self, e: &Expr, local: LocalId, path: &[usize], consume: bool) {
        let Some(moved) = &self.state else {
            return;
        };
        if let Some(earlier) = moved
            .iter()
            .find(|m| m.local == local && overlaps(&m.path, path))
            .cloned()
        {
            self.report_moved(e, &earlier);
            return;
        }
        if consume && !self.types.is_copy_where(&e.ty, self.bounds) {
            if self.captured.contains(&local) {
                self.report_captured(e);
                return;
            }
            let name = self.name(e);
            if let Some(moved) = &mut self.state {
                moved.push(Moved {
                    local,
                    path: path.to_vec(),
                    name,
                    span: e.span.clone(),
                    ty: e.ty.clone(),
                });
            }
        }
    }

    /// Assigning a whole place makes it usable again; assigning into a part
    /// of one that was moved is an error, as the rest of it is gone.
    fn assign(&mut self, local: LocalId, path: &[usize], value: &Expr) {
        let Some(moved) = &mut self.state else {
            return;
        };
        if let Some(earlier) = moved
            .iter()
            .find(|m| m.local == local && path.starts_with(&m.path) && path.len() > m.path.len())
            .cloned()
        {
            let key = (value.span.start, value.span.end);
            if self.reported.insert(key) {
                self.errors.push(
                    Diagnostic::error(
                        "E0229",
                        format!("cannot assign into `{}`, which was moved", earlier.name),
                    )
                    .primary(value.span.clone(), "assigned here")
                    .secondary(earlier.span.clone(), "moved here")
                    .help(format!("assign the whole of `{}` instead", earlier.name)),
                );
            }
            return;
        }
        moved.retain(|m| !(m.local == local && m.path.starts_with(path)));
    }

    fn report_moved(&mut self, e: &Expr, earlier: &Moved) {
        if !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        let name = self.name(e);
        let message = if earlier.name == name || !earlier.name.starts_with(&name) {
            format!("`{}` was moved", earlier.name)
        } else {
            format!("part of `{}` was moved: `{}`", name, earlier.name)
        };
        // A move later in the code than the use must be from an earlier
        // time around a loop.
        let where_moved = if earlier.span.start >= e.span.start {
            "moved here, the time before around the loop"
        } else {
            "moved here"
        };
        let mut error = Diagnostic::error("E0228", message)
            .primary(e.span.clone(), "used here after the move")
            .secondary(earlier.span.clone(), where_moved);
        let moved_ty = &earlier.ty;
        error = error.note(format!("`{}` is not `Copy`, so using it moves it", moved_ty));
        // Option and Result are `Copy` when what they hold is.
        let declared = match moved_ty {
            Type::Struct(named, _) => Some(named),
            Type::Enum(named, _) if named.id != OPTION && named.id != RESULT => Some(named),
            _ => None,
        };
        if let Some(named) = declared {
            error = error.help(format!(
                "to copy it instead, add `#derive(Copy)` before `{}`'s declaration",
                named.name
            ));
        } else if let Type::Ref(_, true) = moved_ty {
            error = error.help(format!("to lend it instead, write `&mut *{}`", earlier.name));
        } else if matches!(moved_ty, Type::String | Type::Vec(_)) {
            error = error.help("to keep using it, pass a copy made with `.clone()`");
        }
        self.errors.push(error);
    }

    /// A closure can be called again, and its copies share what it
    /// captured, so it cannot give that away.
    fn report_captured(&mut self, e: &Expr) {
        if !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        let name = self.name(e);
        let mut error = Diagnostic::error("E0248", format!("a closure cannot give away `{}`, which it captured", name))
            .primary(e.span.clone(), format!("this `{}` would be moved", e.ty))
            .note("the closure can be called again, and would find it gone");
        if self.types.is_clone_where(&e.ty, self.bounds) {
            error = error.help(format!("give away a copy instead: `{}.clone()`", name));
        }
        self.errors.push(error);
    }

    fn report_out_of_vec(&mut self, e: &Expr) {
        if self.state.is_none() || !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        self.errors.push(
            Diagnostic::error("E0231", "cannot move an item out by index")
                .primary(e.span.clone(), format!("this `{}` is not `Copy`", e.ty))
                .note("taking it would leave a hole")
                .help("borrow it with `&v[i]`, copy it with `.clone()`, or take it out with `v.remove(i)`"),
        );
    }

    /// A guard only decides whether its arm runs: if it moved a value and
    /// then failed, the arms after it would find the value gone.
    fn no_move_in_guard(&mut self, before: &State) {
        let (Some(before), Some(after)) = (before, &self.state) else {
            return;
        };
        let Some(moved) = after
            .iter()
            .find(|m| !before.iter().any(|b| b.local == m.local && b.path == m.path))
            .cloned()
        else {
            return;
        };
        if self.reported.insert((moved.span.start, moved.span.end)) {
            self.errors.push(
                Diagnostic::error("E0240", format!("a guard cannot move `{}`", moved.name))
                    .primary(moved.span.clone(), "moved here")
                    .note("if the guard fails, the arms after it still need the value")
                    .help("move it in the arm's body instead"),
            );
        }
    }

    /// A reference only lends what it points to, so a value that is not
    /// `Copy` cannot be taken out through it.
    fn report_behind_reference(&mut self, e: &Expr) {
        if self.state.is_none() || !self.reported.insert((e.span.start, e.span.end)) {
            return;
        }
        let mut error = Diagnostic::error("E0231", "cannot move out of a reference")
            .primary(e.span.clone(), format!("this `{}` is behind a reference", e.ty))
            .note("a reference lends a value; taking it would leave the owner without it");
        if let Type::Struct(named, _) | Type::Enum(named, _) = &e.ty {
            if !matches!(&e.ty, Type::Enum(n, _) if n.id == OPTION || n.id == RESULT) {
                error = error.help(format!(
                    "use its `Copy` fields, or add `#derive(Copy)` before `{}`'s declaration",
                    named.name
                ));
            }
        }
        self.errors.push(error);
    }

    /// How a place is written: `p`, `p.pos` or `t.0`.
    fn name(&self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Local(id) => self.names.get(id).cloned().unwrap_or_else(|| "value".to_string()),
            ExprKind::Field(base, index) => {
                let field = match &base.ty {
                    Type::Struct(named, _) => self.types.structs[named.id].fields[*index].name.clone(),
                    _ => index.to_string(),
                };
                format!("{}.{}", self.name(base), field)
            }
            _ => "value".to_string(),
        }
    }

    /// Whether a pattern binds by name a part of the value that is not
    /// `Copy`, which takes that part.
    fn binds_moved(&self, pattern: &Pattern, ty: &Type) -> bool {
        match pattern {
            Pattern::Bind(_) => !self.types.is_copy_where(ty, self.bounds),
            Pattern::Wildcard | Pattern::Int(_) | Pattern::Bool(_) | Pattern::Str(_) | Pattern::Test(_) => false,
            Pattern::Or(items) => items.iter().any(|p| self.binds_moved(p, ty)),
            Pattern::Tuple(items) => {
                let fields = self.types.fields(ty);
                items.iter().zip(&fields).any(|(p, t)| self.binds_moved(p, t))
            }
            Pattern::Variant(v, items) => match ty {
                Type::Enum(named, args) => {
                    let fields = self.types.variant_fields(named, args, *v);
                    items.iter().zip(&fields).any(|(p, t)| self.binds_moved(p, t))
                }
                _ => false,
            },
        }
    }
}

/// The variable and field path an expression names, if it is a place.
fn place(e: &Expr) -> Option<(LocalId, Vec<usize>)> {
    match &e.kind {
        ExprKind::Local(id) => Some((*id, Vec::new())),
        ExprKind::Field(base, index) => {
            let (local, mut path) = place(base)?;
            path.push(*index);
            Some((local, path))
        }
        _ => None,
    }
}
