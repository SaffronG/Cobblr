//! Emits textual LLVM IR for a typed program.
//!
//! Every expression becomes a string naming its LLVM value: a constant, a
//! temporary such as `%t4`, empty for unit, or `poison` if it is never reached.
//! Tuples, structs and enums are LLVM struct values; see `layout` for their
//! shapes. Printing and comparing them call helper functions, generated once
//! per type the first time they are needed.

use crate::diagnostics::line_column;
use crate::layout::Layout;
use crate::typed::{
    BinaryOp, Block, CompareOp, Expr, ExprKind, For, Function, If, LocalId, Match, Pattern,
    PrintPart, Program, Stmt, Type, OPTION, RESULT,
};
use std::collections::HashMap;
use std::fmt::Write;

/// The value of code that is never reached.
const POISON: &str = "poison";

/// Functions defined in runtime/cobblr_rt.c.
const RUNTIME: &str = "\
declare void @cobblr_print_text(ptr, i64)
declare void @cobblr_print_int(i64)
declare void @cobblr_print_bool(i1 zeroext)
declare void @cobblr_print_float(double)
declare void @cobblr_print_f32(float)
declare void @cobblr_panic(ptr, ptr, i32, i32) cold noreturn
";

pub fn emit(program: &Program, file_name: &str, source: &str) -> String {
    let mut codegen = Codegen {
        program,
        layout: Layout::new(&program.types),
        source,
        file_name,
        constants: String::new(),
        interned: HashMap::new(),
        helpers: String::new(),
        helper_names: HashMap::new(),
        f: FnState::new(Type::Unit),
    };
    let mut functions = String::new();
    for function in &program.functions {
        functions += &codegen.function(function);
    }

    let main = symbol(&program.functions[program.main.0]);
    let mut out = String::new();
    if !codegen.constants.is_empty() {
        out += &codegen.constants;
        out.push('\n');
    }
    out += RUNTIME;
    for ty in ["i32", "i64"] {
        for op in ["sadd", "ssub", "smul"] {
            out += &format!(
                "declare {{ {ty}, i1 }} @llvm.{op}.with.overflow.{ty}({ty}, {ty})\n"
            );
        }
        out += &format!("declare {ty} @llvm.fptosi.sat.{ty}.f32(float)\n");
        out += &format!("declare {ty} @llvm.fptosi.sat.{ty}.f64(double)\n");
    }
    out.push('\n');
    out += &functions;
    out += &codegen.helpers;
    out += &format!(
        "; The C entry point.\ndefine i32 @main() {{\n  call void {main}()\n  ret i32 0\n}}\n"
    );
    out
}

struct Codegen<'a> {
    program: &'a Program,
    layout: Layout<'a>,
    source: &'a str,
    file_name: &'a str,
    constants: String,
    /// Names of the string constants emitted so far, by content.
    interned: HashMap<Vec<u8>, String>,
    /// Functions that print or compare a type, and their names by kind and type.
    helpers: String,
    helper_names: HashMap<String, String>,
    /// The function being emitted.
    f: FnState,
}

/// What is being built for one function. A helper is generated in the middle
/// of another function, so this is set aside meanwhile.
struct FnState {
    body: String,
    next_id: usize,
    locals: HashMap<LocalId, Storage>,
    /// Stack slots go at the start of the function, so that loops reuse them.
    allocas: String,
    /// The basic block being emitted.
    label: String,
    /// The loops being emitted, innermost last.
    loops: Vec<LoopLabels>,
    ret: Type,
}

impl FnState {
    fn new(ret: Type) -> Self {
        FnState {
            body: String::new(),
            next_id: 0,
            locals: HashMap::new(),
            allocas: String::new(),
            label: "entry".to_string(),
            loops: Vec::new(),
            ret,
        }
    }
}

#[derive(Clone)]
enum Storage {
    /// An immutable local is just its value.
    Value(String),
    /// A mutable one is a stack slot, which LLVM turns back into a value.
    Slot(String),
}

struct LoopLabels {
    on_continue: String,
    on_break: String,
}

impl<'a> Codegen<'a> {
    fn function(&mut self, function: &Function) -> String {
        self.f = FnState::new(function.ret.clone());

        let mut params = Vec::new();
        for (id, ty) in &function.params {
            // A unit parameter has nothing to pass, so LLVM never sees it.
            if !ty.is_value() {
                self.f.locals.insert(*id, Storage::Value(String::new()));
                continue;
            }
            let value = format!("%p{}", id.0);
            params.push(format!("{} {}", self.ty(ty), value));
            self.f.locals.insert(*id, Storage::Value(value));
        }
        let value = self.block(&function.body);
        self.ret(&value);

        format!(
            "define internal {} {}({}) {{\nentry:\n{}{}}}\n\n",
            self.ty(&function.ret),
            symbol(function),
            params.join(", "),
            self.f.allocas,
            self.f.body
        )
    }

    fn ty(&self, ty: &Type) -> String {
        self.layout.llvm(ty)
    }

    /// Emit a block and return its value, as for `expr`.
    fn block(&mut self, block: &Block) -> String {
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
        let value = match &block.value {
            Some(e) => self.expr(e),
            None => String::new(),
        };
        if block.ty == Type::Never {
            return POISON.to_string();
        }
        value
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Let {
                local,
                ty,
                mutable,
                value,
            } => {
                let value = self.expr(value);
                self.declare(*local, ty, *mutable, value);
            }
            Stmt::LetPattern {
                pattern,
                mutable,
                value,
            } => {
                let ty = value.ty.clone();
                let value = self.expr(value);
                self.bind_all(pattern, &ty, &value, *mutable);
            }
            Stmt::Assign(target, value) => self.assign_place(target, value),
            Stmt::Expr(e) => {
                self.expr(e);
            }
            Stmt::Return(value) => {
                let value = match value {
                    Some(e) => self.expr(e),
                    None => String::new(),
                };
                self.ret(&value);
                self.unreachable();
            }
            Stmt::While(cond, body) => {
                let id = self.fresh();
                let (head, start, end) = (
                    format!("while{id}"),
                    format!("do{id}"),
                    format!("done{id}"),
                );
                self.jump(&head);
                self.start(&head);
                let cond = self.expr(cond);
                self.branch(&cond, &start, &end);
                self.start(&start);
                self.loop_body(body, &head, &end);
                self.jump(&head);
                self.start(&end);
            }
            Stmt::Loop(body) => {
                let id = self.fresh();
                let (head, end) = (format!("loop{id}"), format!("done{id}"));
                self.jump(&head);
                self.start(&head);
                self.loop_body(body, &head, &end);
                self.jump(&head);
                self.start(&end);
            }
            Stmt::For(f) => self.for_loop(f),
            Stmt::Break => {
                if let Some(to) = self.f.loops.last().map(|l| l.on_break.clone()) {
                    self.jump(&to);
                    self.unreachable();
                }
            }
            Stmt::Continue => {
                if let Some(to) = self.f.loops.last().map(|l| l.on_continue.clone()) {
                    self.jump(&to);
                    self.unreachable();
                }
            }
        }
    }

    /// Give a local its value: the value itself, or a stack slot holding it if
    /// it can change.
    fn declare(&mut self, local: LocalId, ty: &Type, mutable: bool, value: String) {
        let storage = if mutable && ty.is_value() {
            let slot = self.slot(ty);
            self.store(ty, &value, &slot);
            Storage::Slot(slot)
        } else {
            Storage::Value(value)
        };
        self.f.locals.insert(local, storage);
    }

    /// `x = value`, `x.a.b = value` or `*r = value`: store at the place's address.
    fn assign_place(&mut self, target: &Expr, value: &Expr) {
        let ty = value.ty.clone();
        let value = self.expr(value);
        // A unit has nothing to store.
        if !ty.is_value() || ty == Type::Never {
            return;
        }
        let address = self.address(target);
        self.store(&ty, &value, &address);
    }

    /// A pointer to a place: a mutable local's stack slot, a field within it,
    /// or what a reference points to. An immutable local, or a value that is
    /// not a place, is copied into a new slot: as it cannot change, a pointer
    /// to the copy is as good as one to it.
    fn address(&mut self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Local(id) => {
                if let Storage::Slot(slot) = self.f.locals[id].clone() {
                    return slot;
                }
            }
            ExprKind::Field(base, index) => {
                let base_address = self.address(base);
                let llvm = self.ty(&base.ty);
                return self.assign(&format!(
                    "getelementptr inbounds {llvm}, ptr {base_address}, i32 0, i32 {index}"
                ));
            }
            ExprKind::Deref(reference) => return self.expr(reference),
            _ => {}
        }
        let value = self.expr(e);
        let slot = self.slot(&e.ty);
        if e.ty.is_value() {
            self.store(&e.ty, &value, &slot);
        }
        slot
    }

    fn loop_body(&mut self, body: &Block, on_continue: &str, on_break: &str) {
        self.f.loops.push(LoopLabels {
            on_continue: on_continue.to_string(),
            on_break: on_break.to_string(),
        });
        self.block(body);
        self.f.loops.pop();
    }

    /// The counter cannot overflow: it is only incremented below the end.
    fn for_loop(&mut self, f: &For) {
        let ty = self.ty(&f.ty);
        let start = self.expr(&f.start);
        let end_value = self.expr(&f.end);
        let id = self.fresh();
        let (head, body, step, end) = (
            format!("for{id}"),
            format!("do{id}"),
            format!("next{id}"),
            format!("done{id}"),
        );

        let slot = self.slot(&f.ty);
        self.store(&f.ty, &start, &slot);
        self.jump(&head);

        self.start(&head);
        let counter = self.assign(&format!("load {ty}, ptr {slot}"));
        let op = if f.inclusive { "sle" } else { "slt" };
        let more = self.assign(&format!("icmp {op} {ty} {counter}, {end_value}"));
        self.branch(&more, &body, &end);

        self.start(&body);
        self.f.locals.insert(f.local, Storage::Value(counter.clone()));
        self.loop_body(&f.body, &step, &end);
        self.jump(&step);

        self.start(&step);
        if f.inclusive {
            // The end may be the largest integer, so stop before passing it.
            let last = self.assign(&format!("icmp eq {ty} {counter}, {end_value}"));
            let increment = format!("more{id}");
            self.branch(&last, &end, &increment);
            self.start(&increment);
        }
        let next = self.assign(&format!("add {ty} {counter}, 1"));
        self.store(&f.ty, &next, &slot);
        self.jump(&head);

        self.start(&end);
    }

    fn if_else(&mut self, s: &If, ty: &Type) -> String {
        let id = self.fresh();
        let (then_label, else_label, end) = (
            format!("then{id}"),
            format!("else{id}"),
            format!("endif{id}"),
        );
        let cond = self.expr(&s.cond);
        let otherwise = if s.else_block.is_some() {
            &else_label
        } else {
            &end
        };
        self.branch(&cond, &then_label, otherwise);

        // Nested blocks may end elsewhere than where they started, so the
        // labels for the phi are taken at the end of each branch.
        self.start(&then_label);
        let then_value = self.block(&s.then_block);
        let then_end = self.f.label.clone();
        self.jump(&end);

        let mut else_end = String::new();
        let mut else_value = String::new();
        if let Some(block) = &s.else_block {
            self.start(&else_label);
            else_value = self.block(block);
            else_end = self.f.label.clone();
            self.jump(&end);
        }

        self.start(&end);
        if ty.is_value() {
            self.assign(&format!(
                "phi {} [ {then_value}, %{then_end} ], [ {else_value}, %{else_end} ]",
                self.ty(ty)
            ))
        } else {
            String::new()
        }
    }

    /// Try the arms in order: test the pattern, then the guard, and on failure
    /// go on to the next arm. LLVM turns a chain of equality tests into a
    /// `switch` when that is better.
    fn match_expr(&mut self, m: &Match, ty: &Type) -> String {
        let value = self.expr(&m.value);
        self.f.locals.insert(m.local, Storage::Value(value.clone()));
        let id = self.fresh();
        let end = format!("endmatch{id}");
        let mut incoming = Vec::new();
        for (i, arm) in m.arms.iter().enumerate() {
            let next = format!("arm{id}.{}", i + 1);
            self.test_pattern(&arm.pattern, &m.value.ty, &value, &next);
            if let Some(guard) = &arm.guard {
                let passed = self.expr(guard);
                let body = format!("body{id}.{i}");
                self.branch(&passed, &body, &next);
                self.start(&body);
            }
            let value = self.block(&arm.body);
            incoming.push(format!("[ {value}, %{} ]", self.f.label));
            self.jump(&end);
            self.start(&next);
        }
        // The type checker made sure that an arm matches.
        self.line("unreachable");

        self.start(&end);
        if ty.is_value() {
            self.assign(&format!("phi {} {}", self.ty(ty), incoming.join(", ")))
        } else {
            String::new()
        }
    }

    /// Test a value against a pattern: jump to `fail` if it does not match,
    /// and carry on, with the pattern's names bound, if it does. Each test is
    /// its own branch, so a variant's fields are only read once its tag has
    /// been checked: before, they may be another variant's bytes.
    fn test_pattern(&mut self, pattern: &Pattern, ty: &Type, value: &str, fail: &str) {
        match pattern {
            Pattern::Wildcard => {}
            Pattern::Bind(local) => {
                self.f.locals.insert(*local, Storage::Value(value.to_string()));
            }
            Pattern::Int(n) => {
                let matched = self.assign(&format!("icmp eq {} {value}, {n}", self.ty(ty)));
                self.continue_if(&matched, fail);
            }
            Pattern::Bool(b) => {
                let matched = if *b {
                    value.to_string()
                } else {
                    self.assign(&format!("xor i1 {value}, true"))
                };
                self.continue_if(&matched, fail);
            }
            Pattern::Tuple(items) => {
                let fields = self.program.types.fields(ty);
                for (i, (item, field_ty)) in items.iter().zip(&fields).enumerate() {
                    let field = self.field(ty, value, i);
                    self.test_pattern(item, field_ty, &field, fail);
                }
            }
            Pattern::Variant(variant, items) => {
                let tag = self.assign(&format!("extractvalue {} {value}, 0", self.ty(ty)));
                let matched = self.assign(&format!("icmp eq i64 {tag}, {variant}"));
                self.continue_if(&matched, fail);
                let fields = self.variant_values(ty, value, *variant);
                let types = self.variant_types(ty, *variant);
                for ((item, field), field_ty) in items.iter().zip(&fields).zip(&types) {
                    self.test_pattern(item, field_ty, field, fail);
                }
            }
            // Alternatives have no names, so nothing needs to be merged.
            Pattern::Or(alternatives) => {
                let id = self.fresh();
                let matched = format!("or{id}");
                for (i, alternative) in alternatives.iter().enumerate() {
                    let last = i + 1 == alternatives.len();
                    let next = if last {
                        fail.to_string()
                    } else {
                        format!("or{id}.{}", i + 1)
                    };
                    self.test_pattern(alternative, ty, value, &next);
                    self.jump(&matched);
                    if !last {
                        self.start(&next);
                    }
                }
                self.start(&matched);
            }
        }
    }

    fn continue_if(&mut self, matched: &str, fail: &str) {
        let ok = format!("ok{}", self.fresh());
        self.branch(matched, &ok, fail);
        self.start(&ok);
    }

    /// Bind the names of a pattern that always matches, such as `(a, (b, _))`.
    fn bind_all(&mut self, pattern: &Pattern, ty: &Type, value: &str, mutable: bool) {
        match pattern {
            Pattern::Bind(local) => self.declare(*local, ty, mutable, value.to_string()),
            Pattern::Tuple(items) => {
                let fields = self.program.types.fields(ty);
                for (i, (item, field_ty)) in items.iter().zip(&fields).enumerate() {
                    let field = self.field(ty, value, i);
                    self.bind_all(item, field_ty, &field, mutable);
                }
            }
            _ => {}
        }
    }

    /// `&&` and `||` only evaluate the right side if the left does not decide.
    fn logical(&mut self, l: &Expr, r: &Expr, is_and: bool) -> String {
        let id = self.fresh();
        let (right, end) = (format!("right{id}"), format!("logic{id}"));
        let l = self.expr(l);
        let l_end = self.f.label.clone();
        if is_and {
            self.branch(&l, &right, &end);
        } else {
            self.branch(&l, &end, &right);
        }
        self.start(&right);
        let r = self.expr(r);
        let r_end = self.f.label.clone();
        self.jump(&end);
        self.start(&end);
        self.assign(&format!(
            "phi i1 [ {}, %{l_end} ], [ {r}, %{r_end} ]",
            !is_and
        ))
    }

    fn ret(&mut self, value: &str) {
        if self.f.ret.is_value() {
            let ty = self.ty(&self.f.ret.clone());
            self.line(&format!("ret {ty} {value}"));
        } else {
            self.line("ret void");
        }
    }

    /// Start a block for the code after a `return`, `break` or `continue`. It
    /// is never reached, and LLVM deletes it.
    fn unreachable(&mut self) {
        let label = format!("dead{}", self.fresh());
        self.start(&label);
    }

    fn start(&mut self, label: &str) {
        let _ = writeln!(self.f.body, "{label}:");
        self.f.label = label.to_string();
    }

    fn jump(&mut self, label: &str) {
        self.line(&format!("br label %{label}"));
    }

    fn branch(&mut self, cond: &str, yes: &str, no: &str) {
        self.line(&format!("br i1 {cond}, label %{yes}, label %{no}"));
    }

    fn slot(&mut self, ty: &Type) -> String {
        let slot = format!("%s{}", self.fresh());
        // A unit gets an empty struct, which can be pointed to.
        let llvm = self.layout.member(ty);
        let _ = writeln!(self.f.allocas, "  {slot} = alloca {llvm}");
        slot
    }

    fn store(&mut self, ty: &Type, value: &str, slot: &str) {
        self.line(&format!("store {} {value}, ptr {slot}", self.ty(ty)));
    }

    /// Emit an expression and return its LLVM value, which is empty for unit and
    /// poison if it is never reached.
    fn expr(&mut self, expr: &Expr) -> String {
        let value = self.expr_value(expr);
        if expr.ty == Type::Never {
            return POISON.to_string();
        }
        value
    }

    fn expr_value(&mut self, expr: &Expr) -> String {
        let ty = self.ty(&expr.ty);
        match &expr.kind {
            ExprKind::Int(n) => n.to_string(),
            // A decimal like 0.1 is only accepted if it is exact in binary, so
            // write the bits of the double in hex instead.
            ExprKind::Float(f) => format!("0x{:016X}", f.to_bits()),
            ExprKind::Bool(b) => b.to_string(),
            ExprKind::Unit => String::new(),
            ExprKind::Local(id) => match self.f.locals[id].clone() {
                Storage::Value(value) => value,
                Storage::Slot(slot) => self.assign(&format!("load {ty}, ptr {slot}")),
            },
            // All ones: flips every bit, and for an i1 is `true`.
            ExprKind::Not(inner) => {
                let value = self.expr(inner);
                self.assign(&format!("xor {ty} {value}, -1"))
            }
            ExprKind::And(l, r) => self.logical(l, r, true),
            ExprKind::Or(l, r) => self.logical(l, r, false),
            ExprKind::If(s) => self.if_else(s, &expr.ty),
            ExprKind::Match(m) => self.match_expr(m, &expr.ty),
            ExprKind::Compare(op, l, r) => {
                // If one side is never reached, the other has the type.
                let operand = if l.ty == Type::Never { &r.ty } else { &l.ty }.clone();
                let l = self.expr(l);
                let r = self.expr(r);
                self.compare(*op, &operand, &l, &r)
            }
            ExprKind::Neg(inner) => {
                let value = self.expr(inner);
                if expr.ty.is_float() {
                    self.assign(&format!("fneg {ty} {value}"))
                } else {
                    self.overflowing("ssub", &ty, "0", &value, expr)
                }
            }
            ExprKind::Binary(op, l, r) => {
                let l = self.expr(l);
                let r = self.expr(r);
                if expr.ty.is_float() {
                    // Floats do not overflow or trap: 1.0 / 0.0 is inf.
                    let op = match op {
                        BinaryOp::Add => "fadd",
                        BinaryOp::Sub => "fsub",
                        BinaryOp::Mul => "fmul",
                        BinaryOp::Div => "fdiv",
                        BinaryOp::Mod => "frem",
                        _ => unreachable!("the type checker rejects bitwise operators on floats"),
                    };
                    return self.assign(&format!("{op} {ty} {l}, {r}"));
                }
                match op {
                    BinaryOp::Add => self.overflowing("sadd", &ty, &l, &r, expr),
                    BinaryOp::Sub => self.overflowing("ssub", &ty, &l, &r, expr),
                    BinaryOp::Mul => self.overflowing("smul", &ty, &l, &r, expr),
                    BinaryOp::Div => self.division("sdiv", &l, &r, expr),
                    BinaryOp::Mod => self.division("srem", &l, &r, expr),
                    BinaryOp::BitAnd => self.assign(&format!("and {ty} {l}, {r}")),
                    BinaryOp::BitOr => self.assign(&format!("or {ty} {l}, {r}")),
                    BinaryOp::BitXor => self.assign(&format!("xor {ty} {l}, {r}")),
                    BinaryOp::Shl => self.shift("shl", &l, &r, expr),
                    BinaryOp::Shr => self.shift("ashr", &l, &r, expr),
                }
            }
            ExprKind::Cast(inner) => {
                let value = self.expr(inner);
                let from = self.ty(&inner.ty);
                let instruction = match (&inner.ty, &expr.ty) {
                    (a, b) if a == b || *a == Type::Never => return value,
                    (Type::Int32, Type::Int64) => "sext",
                    (Type::Int64, Type::Int32) => "trunc",
                    (Type::Float32, Type::Float64) => "fpext",
                    (Type::Float64, Type::Float32) => "fptrunc",
                    (a, b) if a.is_int() && b.is_float() => "sitofp",
                    // Plain fptosi is poison for NaN and out-of-range values;
                    // the saturating form gives 0 and the nearest limit, as Rust does.
                    (a, _) => {
                        let suffix = if *a == Type::Float32 { "f32" } else { "f64" };
                        return self.assign(&format!(
                            "call {ty} @llvm.fptosi.sat.{ty}.{suffix}({from} {value})"
                        ));
                    }
                };
                self.assign(&format!("{instruction} {from} {value} to {ty}"))
            }
            ExprKind::Call(id, _, args) => {
                let callee = &self.program.functions[id.0];
                // Unit arguments are still evaluated, for their effects.
                let mut values = Vec::new();
                for (arg, (_, param_ty)) in args.iter().zip(&callee.params) {
                    let value = self.expr(arg);
                    if param_ty.is_value() {
                        values.push(format!("{} {}", self.ty(param_ty), value));
                    }
                }
                let call = format!("call {} {}({})", ty, symbol(callee), values.join(", "));
                if expr.ty == Type::Unit {
                    self.line(&call);
                    String::new()
                } else {
                    self.assign(&call)
                }
            }
            ExprKind::Tuple(items) | ExprKind::Struct(items) => {
                let values: Vec<String> = items.iter().map(|e| self.expr(e)).collect();
                self.build(&expr.ty, &values)
            }
            ExprKind::Variant(variant, items) => {
                let values: Vec<String> = items.iter().map(|e| self.expr(e)).collect();
                self.build_variant(&expr.ty, *variant, &values)
            }
            ExprKind::AddressOf(inner, _) => self.address(inner),
            ExprKind::Deref(reference) => {
                let address = self.expr(reference);
                if expr.ty.is_value() {
                    self.assign(&format!("load {ty}, ptr {address}"))
                } else {
                    String::new()
                }
            }
            ExprKind::Field(inner, index) => {
                let value = self.expr(inner);
                self.field(&inner.ty, &value, *index)
            }
            ExprKind::Let(local, value, body) => {
                let value = self.expr(value);
                self.f.locals.insert(*local, Storage::Value(value));
                self.expr(body)
            }
            ExprKind::Print(parts) => {
                // Evaluate everything first, so a panic prints none of it.
                let values: Vec<(Type, String)> = parts
                    .iter()
                    .filter_map(|p| match p {
                        PrintPart::Value(e) => Some((e.ty.clone(), self.expr(e))),
                        PrintPart::Text(_) => None,
                    })
                    .collect();
                let mut values = values.into_iter();
                for part in parts {
                    match part {
                        PrintPart::Text(text) => self.print_text(text),
                        PrintPart::Value(_) => {
                            if let Some((ty, value)) = values.next() {
                                self.print_value(&ty, &value);
                            }
                        }
                    }
                }
                String::new()
            }
            ExprKind::TraitCall(..) => unreachable!("monomorphization resolves trait calls"),
            ExprKind::Error => unreachable!("the type checker rejects programs with errors"),
        }
    }

    // ---- Tuples, structs and enums ----

    /// A tuple or struct with these field values. Unit fields have no value
    /// to insert: the empty struct `zeroinitializer` gives them is theirs.
    fn build(&mut self, ty: &Type, values: &[String]) -> String {
        let llvm = self.ty(ty);
        let fields = self.program.types.fields(ty);
        let mut value = "zeroinitializer".to_string();
        for (i, (field, field_ty)) in values.iter().zip(&fields).enumerate() {
            if field_ty.is_value() {
                let member = self.layout.member(field_ty);
                value = self.assign(&format!("insertvalue {llvm} {value}, {member} {field}, {i}"));
            }
        }
        value
    }

    /// An enum value: the tag, and the fields stored into the payload bytes
    /// as the variant's own struct.
    fn build_variant(&mut self, ty: &Type, variant: usize, values: &[String]) -> String {
        let llvm = self.ty(ty);
        let tagged = format!("insertvalue {llvm} zeroinitializer, i64 {variant}, 0");
        if values.is_empty() {
            return self.assign(&tagged);
        }
        let (named, args) = enum_of(ty);
        let fields = self.variant_types(ty, variant);
        let variant_ty = self.layout.variant(named, args, variant);
        let mut payload = "zeroinitializer".to_string();
        for (i, (field, field_ty)) in values.iter().zip(&fields).enumerate() {
            if field_ty.is_value() {
                let member = self.layout.member(field_ty);
                payload = self.assign(&format!(
                    "insertvalue {variant_ty} {payload}, {member} {field}, {i}"
                ));
            }
        }
        let slot = self.slot(ty);
        let tag = self.assign(&tagged);
        self.store(ty, &tag, &slot);
        let bytes = self.assign(&format!("getelementptr inbounds {llvm}, ptr {slot}, i32 0, i32 1"));
        self.line(&format!("store {variant_ty} {payload}, ptr {bytes}"));
        self.assign(&format!("load {llvm}, ptr {slot}"))
    }

    /// A field of a tuple or struct value; empty for a unit field.
    fn field(&mut self, ty: &Type, value: &str, index: usize) -> String {
        let field_ty = self.program.types.fields(ty)[index].clone();
        if !field_ty.is_value() {
            return String::new();
        }
        let llvm = self.ty(ty);
        self.assign(&format!("extractvalue {llvm} {value}, {index}"))
    }

    fn variant_types(&self, ty: &Type, variant: usize) -> Vec<Type> {
        let (named, args) = enum_of(ty);
        self.program.types.variant_fields(named, args, variant)
    }

    /// The fields of an enum value that is known to be this variant, read
    /// from its payload bytes.
    fn variant_values(&mut self, ty: &Type, value: &str, variant: usize) -> Vec<String> {
        let fields = self.variant_types(ty, variant);
        if fields.is_empty() {
            return Vec::new();
        }
        let (named, args) = enum_of(ty);
        let variant_ty = self.layout.variant(named, args, variant);
        let llvm = self.ty(ty);
        let slot = self.slot(ty);
        self.store(ty, value, &slot);
        let bytes = self.assign(&format!("getelementptr inbounds {llvm}, ptr {slot}, i32 0, i32 1"));
        let payload = self.assign(&format!("load {variant_ty}, ptr {bytes}"));
        fields
            .iter()
            .enumerate()
            .map(|(i, field_ty)| {
                if field_ty.is_value() {
                    self.assign(&format!("extractvalue {variant_ty} {payload}, {i}"))
                } else {
                    String::new()
                }
            })
            .collect()
    }

    // ---- Comparing ----

    fn compare(&mut self, op: CompareOp, ty: &Type, l: &str, r: &str) -> String {
        if ty.is_float() {
            let llvm = self.ty(ty);
            return self.assign(&format!("fcmp {} {llvm} {l}, {r}", float_condition(op)));
        }
        if ty.is_aggregate() || *ty == Type::Unit {
            let equal = self.equal(ty, l, r);
            return match op {
                CompareOp::NotEqual => self.assign(&format!("xor i1 {equal}, true")),
                _ => equal,
            };
        }
        let llvm = self.ty(ty);
        self.assign(&format!("icmp {} {llvm} {l}, {r}", condition(op)))
    }

    /// An i1 for `l == r`, comparing field by field.
    fn equal(&mut self, ty: &Type, l: &str, r: &str) -> String {
        match ty {
            Type::Unit => "true".to_string(),
            _ if ty.is_aggregate() => {
                let helper = self.helper("eq", ty);
                let llvm = self.ty(ty);
                self.assign(&format!("call i1 {helper}({llvm} {l}, {llvm} {r})"))
            }
            _ => self.compare(CompareOp::Equal, ty, l, r),
        }
    }

    fn eq_helper(&mut self, name: &str, ty: &Type) -> String {
        let llvm = self.ty(ty);
        let result = match ty {
            Type::Enum(..) => self.eq_enum(ty),
            _ => {
                let fields = self.program.types.fields(ty);
                let mut all = "true".to_string();
                for (i, field_ty) in fields.iter().enumerate() {
                    let a = self.field(ty, "%a", i);
                    let b = self.field(ty, "%b", i);
                    let same = self.equal(field_ty, &a, &b);
                    all = self.assign(&format!("and i1 {all}, {same}"));
                }
                all
            }
        };
        self.line(&format!("ret i1 {result}"));
        format!(
            "define internal i1 {name}({llvm} %a, {llvm} %b) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        )
    }

    /// Equal tags, then the fields of that variant.
    fn eq_enum(&mut self, ty: &Type) -> String {
        let llvm = self.ty(ty);
        let a_tag = self.assign(&format!("extractvalue {llvm} %a, 0"));
        let b_tag = self.assign(&format!("extractvalue {llvm} %b, 0"));
        let same = self.assign(&format!("icmp eq i64 {a_tag}, {b_tag}"));
        self.branch(&same, "same", "end");

        self.start("same");
        let count = self.program.types.enums[enum_of(ty).0.id].variants.len();
        let cases: Vec<String> = (0..count).map(|v| format!("i64 {v}, label %v{v}")).collect();
        self.line(&format!("switch i64 {a_tag}, label %end [ {} ]", cases.join(" ")));
        let mut incoming = vec!["[ false, %entry ]".to_string(), "[ true, %same ]".to_string()];
        for v in 0..count {
            self.start(&format!("v{v}"));
            let a = self.variant_values(ty, "%a", v);
            let b = self.variant_values(ty, "%b", v);
            let mut all = "true".to_string();
            for (field_ty, (a, b)) in self.variant_types(ty, v).iter().zip(a.iter().zip(&b)) {
                let same = self.equal(field_ty, a, b);
                all = self.assign(&format!("and i1 {all}, {same}"));
            }
            incoming.push(format!("[ {all}, %{} ]", self.f.label));
            self.jump("end");
        }
        // `same` reaches `end` only for a tag with no variant, which cannot be.
        self.start("end");
        self.assign(&format!("phi i1 {}", incoming.join(", ")))
    }

    /// The name of a function that prints or compares values of a type,
    /// generated the first time it is needed.
    fn helper(&mut self, kind: &str, ty: &Type) -> String {
        let key = format!("{kind} {ty}");
        if let Some(name) = self.helper_names.get(&key) {
            return name.clone();
        }
        let name = format!("@cobblr.{kind}.{}", self.helper_names.len());
        self.helper_names.insert(key, name.clone());
        let outer = std::mem::replace(&mut self.f, FnState::new(Type::Unit));
        let text = match kind {
            "eq" => self.eq_helper(&name, ty),
            _ => self.print_helper(&name, ty),
        };
        self.f = outer;
        self.helpers += &text;
        name
    }

    // ---- Printing ----

    fn print_text(&mut self, text: &str) {
        if text.is_empty() {
            return;
        }
        let constant = self.constant(text.as_bytes());
        self.line(&format!(
            "call void @cobblr_print_text(ptr {constant}, i64 {})",
            text.len()
        ));
    }

    fn print_value(&mut self, ty: &Type, value: &str) {
        match ty {
            Type::Int32 => {
                let value = self.assign(&format!("sext i32 {value} to i64"));
                self.line(&format!("call void @cobblr_print_int(i64 {value})"));
            }
            Type::Int64 => self.line(&format!("call void @cobblr_print_int(i64 {value})")),
            Type::Float32 => self.line(&format!("call void @cobblr_print_f32(float {value})")),
            Type::Float64 => self.line(&format!("call void @cobblr_print_float(double {value})")),
            Type::Bool => self.line(&format!(
                "call void @cobblr_print_bool(i1 zeroext {value})"
            )),
            Type::Unit => self.print_text("()"),
            Type::Tuple(_) | Type::Struct(..) | Type::Enum(..) => {
                let helper = self.helper("print", ty);
                let llvm = self.ty(ty);
                self.line(&format!("call void {helper}({llvm} {value})"));
            }
            // Never reached.
            // The type checker looks through references before printing.
            Type::Ref(..) | Type::Never | Type::Error | Type::Param(_) => {}
        }
    }

    /// Prints like Rust's `{:?}`: `(1, true)`, `Point { x: 1, y: 2 }`,
    /// `Shape::Circle(1.5)`, and `Some(1)` for the built-in enums.
    fn print_helper(&mut self, name: &str, ty: &Type) -> String {
        // A copy of the reference, so that `self` stays free to change.
        let program: &'a Program = self.program;
        let types = &program.types;
        match ty {
            Type::Tuple(items) => {
                let items = items.clone();
                self.print_text("(");
                self.print_fields(ty, &items, "%v");
                if items.len() == 1 {
                    self.print_text(",");
                }
                self.print_text(")");
            }
            Type::Struct(named, _) => {
                let def = types.structs[named.id].clone();
                self.print_text(&def.name);
                if !def.fields.is_empty() {
                    self.print_text(" { ");
                    // The field types for this struct's type arguments.
                    let field_types = types.fields(ty);
                    for (i, (field, field_ty)) in def.fields.iter().zip(&field_types).enumerate() {
                        if i > 0 {
                            self.print_text(", ");
                        }
                        self.print_text(&format!("{}: ", field.name));
                        let value = self.field(ty, "%v", i);
                        self.print_value(field_ty, &value);
                    }
                    self.print_text(" }");
                }
            }
            Type::Enum(named, _) => {
                let def = types.enums[named.id].clone();
                let llvm = self.ty(ty);
                let tag = self.assign(&format!("extractvalue {llvm} %v, 0"));
                let cases: Vec<String> = (0..def.variants.len())
                    .map(|v| format!("i64 {v}, label %v{v}"))
                    .collect();
                self.line(&format!("switch i64 {tag}, label %end [ {} ]", cases.join(" ")));
                // The built-in enums are so common that their name is left out.
                let builtin = named.id == OPTION || named.id == RESULT;
                for (v, variant) in def.variants.iter().enumerate() {
                    self.start(&format!("v{v}"));
                    if builtin {
                        self.print_text(&variant.name);
                    } else {
                        self.print_text(&format!("{}::{}", def.name, variant.name));
                    }
                    let fields = self.variant_types(ty, v);
                    if !fields.is_empty() {
                        let values = self.variant_values(ty, "%v", v);
                        self.print_text("(");
                        for (i, (field_ty, value)) in fields.iter().zip(&values).enumerate() {
                            if i > 0 {
                                self.print_text(", ");
                            }
                            self.print_value(field_ty, value);
                        }
                        self.print_text(")");
                    }
                    self.jump("end");
                }
                self.start("end");
            }
            _ => {}
        }
        self.line("ret void");
        let llvm = self.ty(ty);
        format!(
            "define internal void {name}({llvm} %v) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        )
    }

    fn print_fields(&mut self, ty: &Type, fields: &[Type], value: &str) {
        for (i, field_ty) in fields.iter().enumerate() {
            if i > 0 {
                self.print_text(", ");
            }
            let field = self.field(ty, value, i);
            self.print_value(field_ty, &field);
        }
    }

    // ---- Checked arithmetic ----

    /// An operation that panics instead of wrapping around.
    fn overflowing(&mut self, op: &str, ty: &str, l: &str, r: &str, at: &Expr) -> String {
        let pair = self.assign(&format!(
            "call {{ {ty}, i1 }} @llvm.{op}.with.overflow.{ty}({ty} {l}, {ty} {r})"
        ));
        let overflowed = self.assign(&format!("extractvalue {{ {ty}, i1 }} {pair}, 1"));
        self.panic_if(&overflowed, "integer overflow", at);
        self.assign(&format!("extractvalue {{ {ty}, i1 }} {pair}, 0"))
    }

    /// Dividing by zero, and the minimum by -1, are undefined behavior in LLVM.
    fn division(&mut self, op: &str, l: &str, r: &str, at: &Expr) -> String {
        let ty = self.ty(&at.ty);
        let min = match at.ty {
            Type::Int32 => i64::from(i32::MIN),
            _ => i64::MIN,
        };
        let zero = self.assign(&format!("icmp eq {ty} {r}, 0"));
        self.panic_if(&zero, "division by zero", at);
        let is_min = self.assign(&format!("icmp eq {ty} {l}, {min}"));
        let is_neg1 = self.assign(&format!("icmp eq {ty} {r}, -1"));
        let overflow = self.assign(&format!("and i1 {is_min}, {is_neg1}"));
        self.panic_if(&overflow, "integer overflow", at);
        self.assign(&format!("{op} {ty} {l}, {r}"))
    }

    /// Shifting by the width or more, or by a negative amount, is poison in
    /// LLVM. One unsigned comparison catches both, as a negative is huge.
    fn shift(&mut self, op: &str, l: &str, r: &str, at: &Expr) -> String {
        let ty = self.ty(&at.ty);
        let bits = match at.ty {
            Type::Int32 => 32,
            _ => 64,
        };
        let out_of_range = self.assign(&format!("icmp uge {ty} {r}, {bits}"));
        self.panic_if(&out_of_range, "shift amount out of range", at);
        self.assign(&format!("{op} {ty} {l}, {r}"))
    }

    fn panic_if(&mut self, condition: &str, message: &str, at: &Expr) {
        let id = self.fresh();
        let message = self.constant(&c_string(message));
        let file = self.constant(&c_string(self.file_name));
        let (line, column) = line_column(self.source, at.span.start);
        self.branch(condition, &format!("panic{id}"), &format!("ok{id}"));
        self.start(&format!("panic{id}"));
        self.line(&format!(
            "call void @cobblr_panic(ptr {message}, ptr {file}, i32 {line}, i32 {column})"
        ));
        self.line("unreachable");
        self.start(&format!("ok{id}"));
    }

    /// The name of a constant with these bytes.
    fn constant(&mut self, bytes: &[u8]) -> String {
        if let Some(name) = self.interned.get(bytes) {
            return name.clone();
        }
        let name = format!("@.str{}", self.interned.len());
        let mut escaped = String::new();
        for &b in bytes {
            if (b.is_ascii_graphic() || b == b' ') && b != b'"' && b != b'\\' {
                escaped.push(b as char);
            } else {
                escaped += &format!("\\{b:02X}");
            }
        }
        self.constants += &format!(
            "{name} = private unnamed_addr constant [{} x i8] c\"{escaped}\"\n",
            bytes.len()
        );
        self.interned.insert(bytes.to_vec(), name.clone());
        name
    }

    fn fresh(&mut self) -> usize {
        self.f.next_id += 1;
        self.f.next_id
    }

    fn assign(&mut self, instruction: &str) -> String {
        let name = format!("%t{}", self.fresh());
        self.line(&format!("{name} = {instruction}"));
        name
    }

    fn line(&mut self, instruction: &str) {
        let _ = writeln!(self.f.body, "  {instruction}");
    }
}

fn enum_of(ty: &Type) -> (&crate::typed::Named, &[Type]) {
    match ty {
        Type::Enum(named, args) => (named, args),
        _ => unreachable!("only an enum has variants"),
    }
}

/// User functions get a prefix so they cannot clash with the C library. The
/// name is quoted, as a method's, such as `Rect::area`, has colons.
fn symbol(function: &Function) -> String {
    format!("@\"cobblr.{}\"", function.name)
}

fn condition(op: CompareOp) -> &'static str {
    match op {
        CompareOp::Equal => "eq",
        CompareOp::NotEqual => "ne",
        CompareOp::Less => "slt",
        CompareOp::LessEq => "sle",
        CompareOp::Greater => "sgt",
        CompareOp::GreaterEq => "sge",
    }
}

/// Ordered conditions are false when either side is NaN; `une` is true, so
/// NaN != NaN, as IEEE 754 requires.
fn float_condition(op: CompareOp) -> &'static str {
    match op {
        CompareOp::Equal => "oeq",
        CompareOp::NotEqual => "une",
        CompareOp::Less => "olt",
        CompareOp::LessEq => "ole",
        CompareOp::Greater => "ogt",
        CompareOp::GreaterEq => "oge",
    }
}

fn c_string(text: &str) -> Vec<u8> {
    let mut bytes = text.as_bytes().to_vec();
    bytes.push(0);
    bytes
}
