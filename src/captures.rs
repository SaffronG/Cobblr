//! What a closure captures, worked out from its body once it is checked.
//!
//! A closure captures each place from outside it that its body uses: a
//! variable, or a field of one however deep, as in Rust 2021, so that
//! `|| p.x += 1 end` leaves `p.y` free. A place is followed through fields
//! only, stopping at a dereference or an index: `p.items[0]` captures
//! `p.items`. When the body uses both a place and a part of it, the place
//! is captured.
//!
//! A `move` closure takes each place into itself. Any other borrows it: as
//! `&mut` if the body changes it, and as `&` otherwise. Giving away what it
//! captured is the move checker's to report.
//!
//! The body is then rewritten so that each use of a captured place is a use
//! of a local of its own, which the closure's environment provides.

use crate::typed::{Block, Capture, CaptureMode, Expr, ExprKind, LocalId, Type};

/// A captured place: its variable, its path of field indexes, the place as
/// first written, and whether the body changes it.
struct Found {
    local: LocalId,
    path: Vec<usize>,
    place: Expr,
    changed: bool,
}

/// The captures of a closure whose body is `body`, given that locals
/// numbered from `first_inner` are its own, rewriting the body to use them.
/// `new_local` makes each capture's local, named after its place.
pub fn capture(
    body: &mut Block,
    first_inner: usize,
    is_move: bool,
    new_local: &mut dyn FnMut(&Expr) -> LocalId,
) -> Vec<Capture> {
    let mut found = Vec::new();
    body.exprs(&mut |e| find(e, false, first_inner, &mut found));
    find_assigned(body, first_inner, &mut found);

    // A place used whole, or through a shorter path, covers its parts.
    found.sort_by_key(|f| (f.local.0, f.path.len()));
    let mut kept: Vec<Found> = Vec::new();
    for f in found {
        match kept.iter_mut().find(|k| k.local == f.local && f.path.starts_with(&k.path)) {
            Some(k) => k.changed |= f.changed,
            None => kept.push(f),
        }
    }

    let captures: Vec<Capture> = kept
        .into_iter()
        .map(|f| Capture {
            local: new_local(&f.place),
            mode: match (is_move, f.changed) {
                (true, _) => CaptureMode::Value,
                (false, true) => CaptureMode::Mut,
                (false, false) => CaptureMode::Ref,
            },
            place: f.place,
        })
        .collect();
    let targets: Vec<(LocalId, Vec<usize>, LocalId)> = captures
        .iter()
        .map(|c| {
            let (local, path) = fields(&c.place).expect("a captured place is a field path");
            (local, path, c.local)
        })
        .collect();
    body.exprs_mut(&mut |e| rewrite(e, &targets));
    captures
}

/// The variable and field path of a place made of fields only.
fn fields(e: &Expr) -> Option<(LocalId, Vec<usize>)> {
    match &e.kind {
        ExprKind::Local(id) => Some((*id, Vec::new())),
        ExprKind::Field(base, index) => {
            let (local, mut path) = fields(base)?;
            path.push(*index);
            Some((local, path))
        }
        _ => None,
    }
}

/// Record the outside places `e` uses. `changed` is whether `e` is a place
/// being changed or lent as `&mut`, which its parts then are too.
fn find(e: &Expr, changed: bool, first_inner: usize, found: &mut Vec<Found>) {
    if let Some((local, path)) = fields(e) {
        if local.0 < first_inner {
            found.push(Found {
                local,
                path,
                place: e.clone(),
                changed,
            });
        }
        return;
    }
    let mut visit = |e: &Expr, changed: bool| find(e, changed, first_inner, found);
    match &e.kind {
        // The place an item, slice or referent is reached through is
        // changed with it.
        ExprKind::Deref(base) => visit(base, changed),
        ExprKind::Index(base, index) => {
            visit(base, changed);
            visit(index, false);
        }
        ExprKind::AddressOf(inner, mutable) => visit(inner, *mutable),
        ExprKind::View(inner) => visit(inner, matches!(e.ty, Type::Slice(_, true))),
        ExprKind::Slice(text, start, end, _) => {
            visit(text, matches!(e.ty, Type::Slice(_, true)));
            visit(start, false);
            if let Some(end) = end {
                visit(end, false);
            }
        }
        ExprKind::VecOp(op, values) => {
            for (i, value) in values.iter().enumerate() {
                visit(value, i == 0 && op.changes());
            }
        }
        ExprKind::Append(target, text) => {
            visit(target, true);
            visit(text, false);
        }
        // A closure inside changes what it captures as `&mut`.
        ExprKind::Closure(c) => {
            for cap in &c.captures {
                visit(&cap.place, cap.mode == CaptureMode::Mut);
            }
        }
        // Assigning changes the target; blocks have statements to look in.
        ExprKind::If(_) | ExprKind::Match(_) | ExprKind::Block(_) => {
            e.children(&mut |child| visit(child, false));
            let mut blocks = Vec::new();
            collect_blocks(e, &mut blocks);
            for block in blocks {
                find_assigned(block, first_inner, found);
            }
        }
        _ => e.children(&mut |child| visit(child, false)),
    }
}

/// The blocks directly inside an `if`, a `match` or a block.
fn collect_blocks<'a>(e: &'a Expr, blocks: &mut Vec<&'a Block>) {
    match &e.kind {
        ExprKind::If(s) => {
            blocks.push(&s.then_block);
            if let Some(other) = &s.else_block {
                blocks.push(other);
            }
        }
        ExprKind::Match(m) => blocks.extend(m.arms.iter().map(|a| &a.body)),
        ExprKind::Block(b) => blocks.push(b),
        _ => {}
    }
}

/// Record the targets of the assignments in a block, however deep, as
/// changed. Everything else in it is found by `children`.
fn find_assigned(block: &Block, first_inner: usize, found: &mut Vec<Found>) {
    use crate::typed::Stmt;
    for stmt in &block.stmts {
        match stmt {
            Stmt::Assign(target, _) => find(target, true, first_inner, found),
            Stmt::While(_, body) | Stmt::Loop(body) => find_assigned(body, first_inner, found),
            Stmt::For(l) => find_assigned(&l.body, first_inner, found),
            Stmt::Expr(e) | Stmt::Let { value: e, .. } | Stmt::LetPattern { value: e, .. } => {
                nested_assigned(e, first_inner, found)
            }
            _ => {}
        }
    }
    if let Some(value) = &block.value {
        nested_assigned(value, first_inner, found);
    }
}

/// The assignments in the blocks of an `if` or `match`, however deep.
fn nested_assigned(e: &Expr, first_inner: usize, found: &mut Vec<Found>) {
    let mut blocks = Vec::new();
    collect_blocks(e, &mut blocks);
    for block in blocks {
        find_assigned(block, first_inner, found);
    }
}

/// Replace each use of a captured place with its capture's local.
fn rewrite(e: &mut Expr, targets: &[(LocalId, Vec<usize>, LocalId)]) {
    if let Some((local, path)) = fields(e) {
        if let Some((.., inner)) = targets.iter().find(|(l, p, _)| *l == local && *p == path) {
            e.kind = ExprKind::Local(*inner);
            return;
        }
        // A part of a captured place: rewrite the place inside.
        if let ExprKind::Field(base, _) = &mut e.kind {
            rewrite(base, targets);
        }
        return;
    }
    e.children_mut(&mut |child| rewrite(child, targets));
}
