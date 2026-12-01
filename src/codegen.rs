//! Emits textual LLVM IR for a typed program.

use crate::diagnostics::line_column;
use crate::typed::{
    BinaryOp, Block, Expr, ExprKind, Function, LocalId, PrintPart, Program, Stmt, Type,
};
use std::collections::HashMap;
use std::fmt::Write;

/// Functions defined in runtime/cobblr_rt.c.
const RUNTIME: &str = "\
declare void @cobblr_print_text(ptr, i64)
declare void @cobblr_print_int(i64)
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
    /// The value of each local. Locals are immutable, so they need no storage.
    locals: HashMap<LocalId, String>,
}

impl<'a> Codegen<'a> {
    fn function(&mut self, function: &Function) -> String {
        self.body.clear();
        self.next_id = 0;
        self.locals.clear();

        let mut params = Vec::new();
        for &(id, ty) in &function.params {
            let value = format!("%p{}", id.0);
            params.push(format!("{} {}", llvm_type(ty), value));
            self.locals.insert(id, value);
        }
        self.block(&function.body, function.ret);

        format!(
            "define internal {} {}({}) {{\nentry:\n{}}}\n\n",
            llvm_type(function.ret),
            symbol(function),
            params.join(", "),
            self.body
        )
    }

    fn block(&mut self, block: &Block, ret: Type) {
        for stmt in &block.stmts {
            match stmt {
                Stmt::Let(id, value) => {
                    let value = self.expr(value);
                    self.locals.insert(*id, value);
                }
                Stmt::Expr(e) => {
                    self.expr(e);
                }
                // Anything after a return is unreachable.
                Stmt::Return(value) => return self.ret(value.as_ref(), ret),
            }
        }
        self.ret(block.value.as_ref(), ret)
    }

    fn ret(&mut self, value: Option<&Expr>, ty: Type) {
        let value = value.map(|e| self.expr(e)).unwrap_or_default();
        if ty == Type::Unit {
            self.line("ret void");
        } else {
            self.line(&format!("ret {} {}", llvm_type(ty), value));
        }
    }

    /// Emit an expression and return its LLVM value, which is empty for unit.
    fn expr(&mut self, expr: &Expr) -> String {
        let ty = llvm_type(expr.ty);
        match &expr.kind {
            ExprKind::Int(n) => n.to_string(),
            ExprKind::Local(id) => self.locals[id].clone(),
            ExprKind::Neg(inner) => {
                let value = self.expr(inner);
                self.overflowing("ssub", ty, "0", &value, expr)
            }
            ExprKind::Binary(op, l, r) => {
                let l = self.expr(l);
                let r = self.expr(r);
                match op {
                    BinaryOp::Add => self.overflowing("sadd", ty, &l, &r, expr),
                    BinaryOp::Sub => self.overflowing("ssub", ty, &l, &r, expr),
                    BinaryOp::Mul => self.overflowing("smul", ty, &l, &r, expr),
                    BinaryOp::Div => self.division("sdiv", &l, &r, expr),
                    BinaryOp::Mod => self.division("srem", &l, &r, expr),
                }
            }
            ExprKind::Cast(inner) => {
                let value = self.expr(inner);
                match (inner.ty, expr.ty) {
                    (Type::Int32, Type::Int64) => self.assign(&format!("sext i32 {value} to i64")),
                    (Type::Int64, Type::Int32) => self.assign(&format!("trunc i64 {value} to i32")),
                    _ => value,
                }
            }
            ExprKind::Call(id, args) => {
                let callee = &self.program.functions[id.0];
                let args: Vec<String> = args
                    .iter()
                    .map(|a| format!("{} {}", llvm_type(a.ty), self.expr(a)))
                    .collect();
                let call = format!("call {} {}({})", ty, symbol(callee), args.join(", "));
                if expr.ty == Type::Unit {
                    self.line(&call);
                    String::new()
                } else {
                    self.assign(&call)
                }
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
                                self.print_int(ty, value);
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

    fn print_int(&mut self, ty: Type, value: String) {
        let value = match ty {
            Type::Int32 => self.assign(&format!("sext i32 {value} to i64")),
            _ => value,
        };
        self.line(&format!("call void @cobblr_print_int(i64 {value})"));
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

    fn panic_if(&mut self, condition: &str, message: &str, at: &Expr) {
        let id = self.fresh();
        let message = self.constant(&c_string(message));
        let file = self.constant(&c_string(self.file_name));
        let (line, column) = line_column(self.source, at.span.start);
        self.line(&format!(
            "br i1 {condition}, label %panic{id}, label %ok{id}"
        ));
        let _ = writeln!(self.body, "panic{id}:");
        self.line(&format!(
            "call void @cobblr_panic(ptr {message}, ptr {file}, i32 {line}, i32 {column})"
        ));
        self.line("unreachable");
        let _ = writeln!(self.body, "ok{id}:");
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
        Type::Unit => "void",
        Type::Error => unreachable!("the type checker rejects programs with errors"),
    }
}

fn c_string(text: &str) -> Vec<u8> {
    let mut bytes = text.as_bytes().to_vec();
    bytes.push(0);
    bytes
}
