//! Emits textual LLVM IR for a typed program.

use crate::diagnostics::line_column;
use crate::typed::{
    BinaryOp, Block, CompareOp, Expr, ExprKind, For, Function, If, LocalId, Match, Pattern,
    PrintPart, Program, Stmt, Type,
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
        source,
        body: String::new(),
        constants: String::new(),
        interned: HashMap::new(),
        file_name,
        next_id: 0,
        locals: HashMap::new(),
        allocas: String::new(),
        label: String::new(),
        loops: Vec::new(),
        ret: Type::Unit,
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
    out += &format!(
        "; The C entry point.\ndefine i32 @main() {{\n  call void {main}()\n  ret i32 0\n}}\n"
    );
    out
}

struct Codegen<'a> {
    program: &'a Program,
    source: &'a str,
    file_name: &'a str,
    constants: String,
    /// Names of the string constants emitted so far, by content.
    interned: HashMap<Vec<u8>, String>,

    // The function being emitted.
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
        self.body.clear();
        self.next_id = 0;
        self.locals.clear();
        self.allocas.clear();
        self.label = "entry".to_string();
        self.ret = function.ret;

        let mut params = Vec::new();
        for &(id, ty) in &function.params {
            // A unit parameter has nothing to pass, so LLVM never sees it.
            if !ty.is_value() {
                self.locals.insert(id, Storage::Value(String::new()));
                continue;
            }
            let value = format!("%p{}", id.0);
            params.push(format!("{} {}", llvm_type(ty), value));
            self.locals.insert(id, Storage::Value(value));
        }
        let value = self.block(&function.body);
        self.ret(&value);

        format!(
            "define internal {} {}({}) {{\nentry:\n{}{}}}\n\n",
            llvm_type(function.ret),
            symbol(function),
            params.join(", "),
            self.allocas,
            self.body
        )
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
                let storage = if *mutable && ty.is_value() {
                    let slot = self.slot(*ty);
                    self.store(*ty, &value, &slot);
                    Storage::Slot(slot)
                } else {
                    Storage::Value(value)
                };
                self.locals.insert(*local, storage);
            }
            Stmt::Assign(local, value) => {
                let ty = value.ty;
                let value = self.expr(value);
                // A unit variable has no slot, and nothing to store in one.
                if let Storage::Slot(slot) = self.locals[local].clone() {
                    self.store(ty, &value, &slot);
                }
            }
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
                if let Some(to) = self.loops.last().map(|l| l.on_break.clone()) {
                    self.jump(&to);
                    self.unreachable();
                }
            }
            Stmt::Continue => {
                if let Some(to) = self.loops.last().map(|l| l.on_continue.clone()) {
                    self.jump(&to);
                    self.unreachable();
                }
            }
        }
    }

    fn loop_body(&mut self, body: &Block, on_continue: &str, on_break: &str) {
        self.loops.push(LoopLabels {
            on_continue: on_continue.to_string(),
            on_break: on_break.to_string(),
        });
        self.block(body);
        self.loops.pop();
    }

    /// The counter cannot overflow: it is only incremented below the end.
    fn for_loop(&mut self, f: &For) {
        let ty = llvm_type(f.ty);
        let start = self.expr(&f.start);
        let end_value = self.expr(&f.end);
        let id = self.fresh();
        let (head, body, step, end) = (
            format!("for{id}"),
            format!("do{id}"),
            format!("next{id}"),
            format!("done{id}"),
        );

        let slot = self.slot(f.ty);
        self.store(f.ty, &start, &slot);
        self.jump(&head);

        self.start(&head);
        let counter = self.assign(&format!("load {ty}, ptr {slot}"));
        let op = if f.inclusive { "sle" } else { "slt" };
        let more = self.assign(&format!("icmp {op} {ty} {counter}, {end_value}"));
        self.branch(&more, &body, &end);

        self.start(&body);
        self.locals
            .insert(f.local, Storage::Value(counter.clone()));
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
        self.store(f.ty, &next, &slot);
        self.jump(&head);

        self.start(&end);
    }

    fn if_else(&mut self, s: &If, ty: Type) -> String {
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
        let then_end = self.label.clone();
        self.jump(&end);

        let mut else_end = String::new();
        let mut else_value = String::new();
        if let Some(block) = &s.else_block {
            self.start(&else_label);
            else_value = self.block(block);
            else_end = self.label.clone();
            self.jump(&end);
        }

        self.start(&end);
        if ty.is_value() {
            self.assign(&format!(
                "phi {} [ {then_value}, %{then_end} ], [ {else_value}, %{else_end} ]",
                llvm_type(ty)
            ))
        } else {
            String::new()
        }
    }

    /// Try the arms in order: test the pattern, then the guard, and on failure
    /// go on to the next arm. LLVM turns a chain of equality tests into a
    /// `switch` when that is better.
    fn match_expr(&mut self, m: &Match, ty: Type) -> String {
        let value = self.expr(&m.value);
        self.locals.insert(m.local, Storage::Value(value.clone()));
        let id = self.fresh();
        let end = format!("endmatch{id}");
        let mut incoming = Vec::new();
        for (i, arm) in m.arms.iter().enumerate() {
            let next = format!("arm{id}.{}", i + 1);
            let body = format!("body{id}.{i}");
            let test = self.pattern_test(&arm.pattern, m.value.ty, &value);
            self.bind(&arm.pattern, &value);

            let after_test = match &arm.guard {
                Some(_) => format!("guard{id}.{i}"),
                None => body.clone(),
            };
            match test {
                Some(matched) => self.branch(&matched, &after_test, &next),
                None => self.jump(&after_test),
            }
            if let Some(guard) = &arm.guard {
                self.start(&after_test);
                let passed = self.expr(guard);
                self.branch(&passed, &body, &next);
            }

            self.start(&body);
            let value = self.block(&arm.body);
            incoming.push(format!("[ {value}, %{} ]", self.label));
            self.jump(&end);
            self.start(&next);
        }
        // The type checker made sure that an arm matches.
        self.line("unreachable");

        self.start(&end);
        if ty.is_value() {
            self.assign(&format!("phi {} {}", llvm_type(ty), incoming.join(", ")))
        } else {
            String::new()
        }
    }

    /// An i1 that is true if the pattern matches, or `None` if it always does.
    fn pattern_test(&mut self, pattern: &Pattern, ty: Type, value: &str) -> Option<String> {
        match pattern {
            Pattern::Wildcard | Pattern::Bind(_) => None,
            Pattern::Int(n) => Some(self.assign(&format!("icmp eq {} {value}, {n}", llvm_type(ty)))),
            Pattern::Bool(true) => Some(value.to_string()),
            Pattern::Bool(false) => Some(self.assign(&format!("xor i1 {value}, true"))),
            Pattern::Or(alternatives) => {
                let mut any: Option<String> = None;
                for alternative in alternatives {
                    let matched = self.pattern_test(alternative, ty, value)?;
                    any = Some(match any {
                        Some(before) => self.assign(&format!("or i1 {before}, {matched}")),
                        None => matched,
                    });
                }
                any
            }
        }
    }

    fn bind(&mut self, pattern: &Pattern, value: &str) {
        if let Pattern::Bind(local) = pattern {
            self.locals.insert(*local, Storage::Value(value.to_string()));
        }
    }

    /// `&&` and `||` only evaluate the right side if the left does not decide.
    fn logical(&mut self, l: &Expr, r: &Expr, is_and: bool) -> String {
        let id = self.fresh();
        let (right, end) = (format!("right{id}"), format!("logic{id}"));
        let l = self.expr(l);
        let l_end = self.label.clone();
        if is_and {
            self.branch(&l, &right, &end);
        } else {
            self.branch(&l, &end, &right);
        }
        self.start(&right);
        let r = self.expr(r);
        let r_end = self.label.clone();
        self.jump(&end);
        self.start(&end);
        self.assign(&format!(
            "phi i1 [ {}, %{l_end} ], [ {r}, %{r_end} ]",
            !is_and
        ))
    }

    fn ret(&mut self, value: &str) {
        if self.ret.is_value() {
            self.line(&format!("ret {} {}", llvm_type(self.ret), value));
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
        let _ = writeln!(self.body, "{label}:");
        self.label = label.to_string();
    }

    fn jump(&mut self, label: &str) {
        self.line(&format!("br label %{label}"));
    }

    fn branch(&mut self, cond: &str, yes: &str, no: &str) {
        self.line(&format!("br i1 {cond}, label %{yes}, label %{no}"));
    }

    fn slot(&mut self, ty: Type) -> String {
        let slot = format!("%s{}", self.fresh());
        let _ = writeln!(self.allocas, "  {slot} = alloca {}", llvm_type(ty));
        slot
    }

    fn store(&mut self, ty: Type, value: &str, slot: &str) {
        self.line(&format!("store {} {value}, ptr {slot}", llvm_type(ty)));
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
        let ty = llvm_type(expr.ty);
        match &expr.kind {
            ExprKind::Int(n) => n.to_string(),
            // A decimal like 0.1 is only accepted if it is exact in binary, so
            // write the bits of the double in hex instead.
            ExprKind::Float(f) => format!("0x{:016X}", f.to_bits()),
            ExprKind::Bool(b) => b.to_string(),
            ExprKind::Unit => String::new(),
            ExprKind::Local(id) => match self.locals[id].clone() {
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
            ExprKind::If(s) => self.if_else(s, expr.ty),
            ExprKind::Match(m) => self.match_expr(m, expr.ty),
            ExprKind::Compare(op, l, r) => {
                // If one side is never reached, the other has the type.
                let operand = if l.ty == Type::Never { r.ty } else { l.ty };
                let ty = llvm_type(operand);
                let l = self.expr(l);
                let r = self.expr(r);
                if operand.is_float() {
                    self.assign(&format!("fcmp {} {ty} {l}, {r}", float_condition(*op)))
                } else {
                    self.assign(&format!("icmp {} {ty} {l}, {r}", condition(*op)))
                }
            }
            ExprKind::Neg(inner) => {
                let value = self.expr(inner);
                if expr.ty.is_float() {
                    self.assign(&format!("fneg {ty} {value}"))
                } else {
                    self.overflowing("ssub", ty, "0", &value, expr)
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
                    BinaryOp::Add => self.overflowing("sadd", ty, &l, &r, expr),
                    BinaryOp::Sub => self.overflowing("ssub", ty, &l, &r, expr),
                    BinaryOp::Mul => self.overflowing("smul", ty, &l, &r, expr),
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
                let from = llvm_type(inner.ty);
                let instruction = match (inner.ty, expr.ty) {
                    (a, b) if a == b || a == Type::Never => return value,
                    (Type::Int32, Type::Int64) => "sext",
                    (Type::Int64, Type::Int32) => "trunc",
                    (Type::Float32, Type::Float64) => "fpext",
                    (Type::Float64, Type::Float32) => "fptrunc",
                    (a, b) if a.is_int() && b.is_float() => "sitofp",
                    // Plain fptosi is poison for NaN and out-of-range values;
                    // the saturating form gives 0 and the nearest limit, as Rust does.
                    (a, _) => {
                        let suffix = if a == Type::Float32 { "f32" } else { "f64" };
                        return self.assign(&format!(
                            "call {ty} @llvm.fptosi.sat.{ty}.{suffix}({from} {value})"
                        ));
                    }
                };
                self.assign(&format!("{instruction} {from} {value} to {ty}"))
            }
            ExprKind::Call(id, args) => {
                let callee = &self.program.functions[id.0];
                // Unit arguments are still evaluated, for their effects.
                let args: Vec<String> = args
                    .iter()
                    .zip(&callee.params)
                    .filter_map(|(a, &(_, ty))| {
                        let value = self.expr(a);
                        ty.is_value().then(|| format!("{} {}", llvm_type(ty), value))
                    })
                    .collect();
                let call = format!("call {} {}({})", ty, symbol(callee), args.join(", "));
                if expr.ty == Type::Unit {
                    self.line(&call);
                    String::new()
                } else {
                    self.assign(&call)
                }
            }
            ExprKind::Let(local, value, body) => {
                let value = self.expr(value);
                self.locals.insert(*local, Storage::Value(value));
                self.expr(body)
            }
            ExprKind::Print(parts) => {
                // Evaluate everything first, so a panic prints none of it.
                let values: Vec<(Type, String)> = parts
                    .iter()
                    .filter_map(|p| match p {
                        PrintPart::Value(e) => Some((e.ty, self.expr(e))),
                        PrintPart::Text(_) => None,
                    })
                    .collect();
                let mut values = values.into_iter();
                for part in parts {
                    match part {
                        PrintPart::Text(text) => self.print_text(text),
                        PrintPart::Value(_) => {
                            if let Some((ty, value)) = values.next() {
                                self.print_value(ty, &value);
                            }
                        }
                    }
                }
                String::new()
            }
            ExprKind::Error => unreachable!("the type checker rejects programs with errors"),
        }
    }

    fn print_text(&mut self, text: &str) {
        let constant = self.constant(text.as_bytes());
        self.line(&format!(
            "call void @cobblr_print_text(ptr {constant}, i64 {})",
            text.len()
        ));
    }

    fn print_value(&mut self, ty: Type, value: &str) {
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
            // Never reached.
            Type::Unit | Type::Never | Type::Error => {}
        }
    }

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
        let ty = llvm_type(at.ty);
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
        let ty = llvm_type(at.ty);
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
        self.next_id += 1;
        self.next_id
    }

    fn assign(&mut self, instruction: &str) -> String {
        let name = format!("%t{}", self.fresh());
        self.line(&format!("{name} = {instruction}"));
        name
    }

    fn line(&mut self, instruction: &str) {
        let _ = writeln!(self.body, "  {instruction}");
    }
}

/// User functions get a prefix so they cannot clash with the C library.
fn symbol(function: &Function) -> String {
    format!("@cobblr.{}", function.name)
}

fn llvm_type(ty: Type) -> &'static str {
    match ty {
        Type::Int32 => "i32",
        Type::Int64 => "i64",
        Type::Float32 => "float",
        Type::Float64 => "double",
        Type::Bool => "i1",
        Type::Unit => "void",
        // Its only value is poison, which any type has.
        Type::Never => "i64",
        Type::Error => unreachable!("the type checker rejects programs with errors"),
    }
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
