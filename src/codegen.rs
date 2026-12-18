//! Emits textual LLVM IR for a typed program.
//!
//! Every expression becomes a string naming its LLVM value: a constant, a
//! temporary such as `%t4`, empty for unit, or `poison` if it is never reached.
//! Tuples, structs and enums are LLVM struct values; see `layout` for their
//! shapes. Printing, comparing, cloning and dropping them call helper
//! functions, generated once per type the first time they are needed.
//!
//! # Ownership
//!
//! A value that owns memory, such as a `String` or a struct holding one, is
//! freed ("dropped") when its owner is done with it. Every variable of such a
//! type lives in a stack slot. Moving a value out of a variable, or out of a
//! field of one, writes zeros in its place; the all-zero value of every type
//! owns nothing, so dropping it does nothing. At the end of a block each of
//! its variables is dropped, whatever was moved out of it, and dropping
//! leaves zeros behind, so dropping again is harmless. That handles moves on
//! some paths and not others, and moves of single fields, without tracking
//! them; LLVM removes most of the extra stores.
//!
//! An expression is one of three kinds (see `Kind`): a place rooted at a
//! variable, which is moved out of when taken and only read when looked at;
//! something reached through a reference, which is only ever read; or a new
//! value, which belongs to what takes it. A new value that is only looked at,
//! such as `f()` in `print("{}", f())`, is a temporary, dropped at the end of
//! the statement. A temporary that is borrowed lasts until the function
//! returns or the borrow is evaluated again, which the borrow checker allows
//! only once no use of the old borrow remains.

use crate::diagnostics::SourceMap;
use crate::layout::Layout;
use crate::typed::{
    BinaryOp, Block, CaptureMode, Closure, CompareOp, Expr, ExprKind, For, ForSource, Function, If, LocalId, Match, Pattern,
    PrintPart, Program, Stmt, Type, VecOp, OPTION, RESULT,
};
use std::collections::HashMap;
use std::fmt::Write;

/// The value of code that is never reached.
const POISON: &str = "poison";

/// Where printing goes: no `String`, so stdout.
const STDOUT: &str = "null";

/// Where `eprint` goes: stderr, which the runtime knows by this address.
const STDERR: &str = "inttoptr (i64 1 to ptr)";

/// Functions defined in runtime/cobblr_rt.c.
const RUNTIME: &str = "\
declare void @cobblr_write_text(ptr, ptr, i64)
declare void @cobblr_write_quoted(ptr, ptr, i64)
declare void @cobblr_write_int(ptr, i64)
declare void @cobblr_write_bool(ptr, i1 zeroext)
declare void @cobblr_write_float(ptr, double)
declare void @cobblr_write_f32(ptr, float)
declare void @cobblr_string_drop(ptr)
declare void @cobblr_string_from(ptr, ptr, i64)
declare i32 @cobblr_text_compare(ptr, i64, ptr, i64)
declare void @cobblr_write_char(ptr, i32, i1 zeroext)
declare i32 @cobblr_next_char(ptr, i64, ptr)
declare void @cobblr_check_slice(ptr, i64, i64, i64, ptr, i32, i32)
declare void @cobblr_check_range(ptr, i64, i64, i64, ptr, i32, i32)
declare void @cobblr_panic_index(i64, i64, ptr, i32, i32) cold noreturn
declare void @cobblr_vec_reserve(ptr, i64, i64)
declare void @cobblr_vec_free(ptr)
declare ptr @cobblr_vec_insert(ptr, i64, i64, ptr, i32, i32)
declare void @cobblr_vec_remove(ptr, i64, i64, ptr, ptr, i32, i32)
declare void @cobblr_reverse(ptr, i64, i64)
declare ptr @cobblr_alloc(i64)
declare void @cobblr_free(ptr)
declare void @cobblr_task_done(ptr)
declare i1 @cobblr_poll(ptr, ptr)
declare ptr @cobblr_spawn(ptr)
declare void @cobblr_future_drop(ptr)
declare void @cobblr_task_drop(ptr)
declare void @cobblr_forget(ptr)
declare void @cobblr_run(ptr)
declare token @llvm.coro.id(i32, ptr, ptr, ptr)
declare i64 @llvm.coro.size.i64()
declare ptr @llvm.coro.begin(token, ptr)
declare i8 @llvm.coro.suspend(token, i1)
declare ptr @llvm.coro.free(token, ptr)
declare void @llvm.coro.end(ptr, i1, token)
declare void @llvm.coro.resume(ptr)
declare void @llvm.coro.destroy(ptr)
declare ptr @llvm.coro.promise(ptr, i32, i1)

; What the runtime needs of a coroutine, by its handle.
define void @cobblr_coro_resume(ptr %h) {
  call void @llvm.coro.resume(ptr %h)
  ret void
}
define void @cobblr_coro_destroy(ptr %h) {
  call void @llvm.coro.destroy(ptr %h)
  ret void
}
define ptr @cobblr_coro_promise(ptr %h) {
  %p = call ptr @llvm.coro.promise(ptr %h, i32 8, i1 false)
  ret ptr %p
}
declare void @cobblr_set_args(i32, ptr)
declare void @cobblr_env_retain(ptr)
declare void @cobblr_env_release(ptr)
declare void @cobblr_check_split(i64, i64, ptr, i32, i32)
declare void @cobblr_exit()
declare void @cobblr_panic(ptr, ptr, i32, i32) cold noreturn
";

/// How `llvm.coro.end` is declared, which LLVM has changed twice.
#[derive(Clone, Copy, PartialEq)]
pub enum CoroEnd {
    /// LLVM 22 and later, and what `emit` writes.
    Void,
    /// LLVM 18 to 21: it returns an `i1`.
    Bool,
    /// LLVM 17 and earlier: it also takes no token.
    BoolNoToken,
}

impl CoroEnd {
    pub const ALL: [CoroEnd; 3] = [CoroEnd::Void, CoroEnd::Bool, CoroEnd::BoolNoToken];

    pub fn for_clang(version: u32) -> CoroEnd {
        match version {
            22.. => CoroEnd::Void,
            18..=21 => CoroEnd::Bool,
            _ => CoroEnd::BoolNoToken,
        }
    }
}

/// Rewrite IR from `emit` for an LLVM that declares `llvm.coro.end` as `form`.
pub fn with_coro_end(ir: &str, form: CoroEnd) -> String {
    if form == CoroEnd::Void {
        return ir.to_string();
    }
    let mut out = String::with_capacity(ir.len());
    for line in ir.lines() {
        // Matched from the start of the line, so never inside a string constant.
        let found = ["declare ", "  call "]
            .into_iter()
            .find_map(|start| Some((start, line.strip_prefix(start)?.strip_prefix("void @llvm.coro.end(")?)));
        match found {
            Some((start, args)) => {
                let args = match form {
                    CoroEnd::BoolNoToken => args.replace(", token none)", ")").replace(", token)", ")"),
                    _ => args.to_string(),
                };
                out += &format!("{start}i1 @llvm.coro.end({args}");
            }
            None => out += line,
        }
        out.push('\n');
    }
    out
}

pub fn emit(program: &Program, sources: &SourceMap) -> String {
    let mut codegen = Codegen {
        program,
        layout: Layout::new(&program.types),
        sources,
        constants: String::new(),
        interned: HashMap::new(),
        helpers: String::new(),
        helper_names: HashMap::new(),
        thunks: std::collections::HashSet::new(),
        closures: 0,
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
    // An `async fn main` is run by the executor, with the tasks it spawns.
    let run_main = if program.functions[program.main.0].is_async {
        format!("  %task = call ptr {main}()\n  call void @cobblr_run(ptr %task)\n")
    } else {
        format!("  call void {main}()\n")
    };
    out += &format!(
        "; The C entry point.\ndefine i32 @main(i32 %argc, ptr %argv) {{\n  call void @cobblr_set_args(i32 %argc, ptr %argv)\n{run_main}  call void @cobblr_exit()\n  ret i32 0\n}}\n"
    );
    out
}

struct Codegen<'a> {
    program: &'a Program,
    layout: Layout<'a>,
    sources: &'a SourceMap,
    constants: String,
    /// Names of the string constants emitted so far, by content.
    interned: HashMap<Vec<u8>, String>,
    /// Functions that print, compare, clone or drop a type, and their names
    /// by kind and type.
    helpers: String,
    helper_names: HashMap<String, String>,
    /// The functions whose thunks have been made: see `thunk`.
    thunks: std::collections::HashSet<usize>,
    /// How many closures have been emitted, to name the next.
    closures: usize,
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
    /// For each block being emitted, outermost first, the slots of its
    /// variables that must be dropped at its end. The first is the
    /// function's own: its parameters, and temporaries that are borrowed.
    scopes: Vec<Vec<(Type, String)>>,
    /// Temporaries to drop at the end of the statement being emitted.
    temps: Vec<(Type, String)>,
    /// In an `async fn`, its coroutine.
    coro: Option<Coro>,
}

/// An `async fn` being emitted: its coroutine's handle, its
/// promise, where its result goes, and the result's type. The promise is
/// `{ ptr waiter, i64 state, T result }`; the runtime knows the first two.
struct Coro {
    handle: String,
    promise: String,
    promise_ty: String,
    result: Type,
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
            scopes: Vec::new(),
            temps: Vec::new(),
            coro: None,
        }
    }
}

#[derive(Clone)]
enum Storage {
    /// An immutable local is just its value.
    Value(String),
    /// A mutable one, or one that owns memory, is a stack slot, which LLVM
    /// turns back into a value.
    Slot(String),
}

struct LoopLabels {
    on_continue: String,
    on_break: String,
    /// How many scopes and temporaries were open outside the loop: leaving
    /// it drops the rest.
    scopes: usize,
    temps: usize,
}

/// What an expression's value is, for ownership. See the module comment.
#[derive(Clone, Copy, PartialEq)]
enum Kind {
    /// A variable, or a field of one however deep.
    Place,
    /// What a reference points to, or a field of it.
    Borrowed,
    /// A new value.
    Owned,
}

fn kind(e: &Expr) -> Kind {
    match &e.kind {
        ExprKind::Local(_) => Kind::Place,
        // An item is reached through its `Vec`'s pointer, and never moved
        // out of.
        ExprKind::Deref(_) | ExprKind::Index(..) => Kind::Borrowed,
        ExprKind::Field(base, _) => match kind(base) {
            Kind::Owned => Kind::Owned,
            other => other,
        },
        _ => Kind::Owned,
    }
}

impl<'a> Codegen<'a> {
    fn function(&mut self, function: &Function) -> String {
        // A function of the C runtime is only declared.
        if function.external {
            let params: Vec<String> = function
                .params
                .iter()
                .filter(|(_, ty)| ty.is_value())
                .map(|(_, ty)| self.ty(ty))
                .collect();
            return format!("declare {} {}({})\n\n", self.ty(&function.ret), symbol(function), params.join(", "));
        }
        if function.is_async {
            return self.async_function(function);
        }
        self.f = FnState::new(function.ret.clone());
        self.f.scopes.push(Vec::new());

        let mut params = Vec::new();
        for (id, ty) in &function.params {
            // A unit parameter has nothing to pass, so LLVM never sees it.
            if !ty.is_value() {
                self.f.locals.insert(*id, Storage::Value(String::new()));
                continue;
            }
            let value = format!("%p{}", id.0);
            params.push(format!("{} {}", self.ty(ty), value));
            // The function owns what it is given, and drops it at the end.
            self.declare(*id, ty, false, value);
        }
        let value = self.block(&function.body);
        self.drop_temps_from(0);
        self.drop_scopes_from(0);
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

    /// An `async fn`: a coroutine, which calling makes and suspends at once,
    /// giving its handle as the future. Its frame, on the heap, holds its
    /// variables while it is suspended.
    fn async_function(&mut self, function: &Function) -> String {
        let Type::Future(result) = &function.ret else {
            unreachable!("an `async fn` gives a `Future`")
        };
        let result = (**result).clone();
        self.f = FnState::new(result.clone());
        self.f.scopes.push(Vec::new());

        let promise_ty = format!("{{ ptr, i64, {} }}", self.layout.member(&result));
        let promise = self.plain_slot(&promise_ty);
        let id = self.assign(&format!("call token @llvm.coro.id(i32 8, ptr {promise}, ptr null, ptr null)"));
        let size = self.assign("call i64 @llvm.coro.size.i64()");
        let memory = self.assign(&format!("call ptr @cobblr_alloc(i64 {size})"));
        let handle = self.assign(&format!("call ptr @llvm.coro.begin(token {id}, ptr {memory})"));
        self.line(&format!("store ptr null, ptr {promise}"));
        let state = self.assign(&format!("getelementptr inbounds {promise_ty}, ptr {promise}, i32 0, i32 1"));
        self.line(&format!("store i64 0, ptr {state}"));
        self.f.coro = Some(Coro {
            handle: handle.clone(),
            promise: promise.clone(),
            promise_ty: promise_ty.clone(),
            result: result.clone(),
        });

        // The frame owns what the call is given, from the start.
        let mut params = Vec::new();
        for (local, ty) in &function.params {
            if !ty.is_value() {
                self.f.locals.insert(*local, Storage::Value(String::new()));
                continue;
            }
            let value = format!("%p{}", local.0);
            params.push(format!("{} {}", self.ty(ty), value));
            self.declare(*local, ty, false, value);
        }

        // Nothing runs until it is awaited or spawned. Destroyed first, it
        // drops what it was given.
        let first = self.assign("call i8 @llvm.coro.suspend(token none, i1 false)");
        self.line(&format!(
            "switch i8 {first}, label %coro.suspend [ i8 0, label %coro.start i8 1, label %coro.destroy.start ]"
        ));
        self.start("coro.destroy.start");
        self.drop_scopes_from(0);
        self.jump("coro.cleanup");
        self.start("coro.start");
        let value = self.block(&function.body);
        self.drop_temps_from(0);
        self.drop_scopes_from(0);
        self.ret(&value);

        // Done: whoever awaits it is told, and destroys it once it has the
        // result. A result never taken is dropped with it.
        self.start("coro.final");
        self.line(&format!("call void @cobblr_task_done(ptr {handle})"));
        let last = self.assign("call i8 @llvm.coro.suspend(token none, i1 true)");
        self.line(&format!(
            "switch i8 {last}, label %coro.suspend [ i8 0, label %coro.unreachable i8 1, label %coro.destroy.final ]"
        ));
        self.start("coro.destroy.final");
        if self.needs_drop(&result) {
            let state_now = self.assign(&format!("load i64, ptr {state}"));
            let taken = self.assign(&format!("and i64 {state_now}, 2"));
            let is_taken = self.assign(&format!("icmp ne i64 {taken}, 0"));
            self.branch(&is_taken, "coro.cleanup", "coro.drop.result");
            self.start("coro.drop.result");
            let slot = self.assign(&format!("getelementptr inbounds {promise_ty}, ptr {promise}, i32 0, i32 2"));
            self.drop_at(&result, &slot);
        }
        self.jump("coro.cleanup");
        self.start("coro.cleanup");
        self.line(&format!("call void @cobblr_forget(ptr {handle})"));
        let frame = self.assign(&format!("call ptr @llvm.coro.free(token {id}, ptr {handle})"));
        self.line(&format!("call void @cobblr_free(ptr {frame})"));
        self.jump("coro.suspend");
        self.start("coro.suspend");
        self.line(&format!("call void @llvm.coro.end(ptr {handle}, i1 false, token none)"));
        self.line(&format!("ret ptr {handle}"));
        self.start("coro.unreachable");
        self.line("unreachable");

        format!(
            "define internal ptr {}({}) presplitcoroutine {{\nentry:\n{}{}}}\n\n",
            symbol(function),
            params.join(", "),
            self.f.allocas,
            self.f.body
        )
    }

    /// `await f`: drive the future, or wait for the task, until it has its
    /// result, suspending meanwhile; then take the result and destroy it.
    fn await_expr(&mut self, future: &Expr, ty: &Type) -> String {
        let Some(coro) = &self.f.coro else {
            unreachable!("the type checker only allows `await` in an `async fn`")
        };
        let handle = coro.handle.clone();
        let value = self.expr(future);
        if value == POISON {
            return POISON.to_string();
        }
        // In a slot of the scope, so that destroying this coroutine while it
        // waits destroys the future too.
        let slot = self.slot(&future.ty);
        self.store(&future.ty, &value, &slot);
        if let Some(scope) = self.f.scopes.last_mut() {
            scope.push((future.ty.clone(), slot.clone()));
        }
        let id = self.fresh();
        let (wait, ready, destroy) = (format!("await{id}.wait"), format!("await{id}.ready"), format!("await{id}.destroy"));
        let done = self.assign(&format!("call i1 @cobblr_poll(ptr {value}, ptr {handle})"));
        self.branch(&done, &ready, &wait);
        self.start(&wait);
        let resumed = self.assign("call i8 @llvm.coro.suspend(token none, i1 false)");
        self.line(&format!(
            "switch i8 {resumed}, label %coro.suspend [ i8 0, label %{ready} i8 1, label %{destroy} ]"
        ));
        self.start(&destroy);
        self.drop_temps_from(0);
        self.drop_scopes_from(0);
        self.jump("coro.cleanup");

        // Take the result out of its promise, then destroy it.
        self.start(&ready);
        let promise_ty = format!("{{ ptr, i64, {} }}", self.layout.member(ty));
        let promise = self.assign(&format!("call ptr @cobblr_coro_promise(ptr {value})"));
        let state = self.assign(&format!("getelementptr inbounds {promise_ty}, ptr {promise}, i32 0, i32 1"));
        let old = self.assign(&format!("load i64, ptr {state}"));
        let taken = self.assign(&format!("or i64 {old}, 2"));
        self.line(&format!("store i64 {taken}, ptr {state}"));
        let result = if ty.is_value() {
            let at = self.assign(&format!("getelementptr inbounds {promise_ty}, ptr {promise}, i32 0, i32 2"));
            self.assign(&format!("load {}, ptr {at}", self.layout.member(ty)))
        } else {
            String::new()
        };
        self.drop_at(&future.ty, &slot);
        result
    }

    fn ty(&self, ty: &Type) -> String {
        self.layout.llvm(ty)
    }

    fn needs_drop(&self, ty: &Type) -> bool {
        self.program.types.needs_drop(ty)
    }

    /// Whether copies of a value share what it owns, counting them: a
    /// `Copy` type that needs dropping, which holds a function value.
    fn shares(&self, ty: &Type) -> bool {
        self.program.types.is_copy(ty) && self.needs_drop(ty)
    }

    /// Make a closure: its code, and an environment holding what it
    /// captures, which one copy shares so far. One that captures nothing
    /// needs none.
    fn closure(&mut self, c: &Closure) -> String {
        let (code, drop) = self.closure_code(c);
        if c.captures.is_empty() {
            return format!("{{ ptr {code}, ptr null }}");
        }
        let env_ty = closure_env(c);
        let llvm = self.layout.member(&env_ty);
        let size = self.layout.item_size(&env_ty);
        let env = self.assign(&format!("call ptr @cobblr_alloc(i64 {size})"));
        let count = self.assign(&format!("getelementptr inbounds {llvm}, ptr {env}, i32 0, i32 0"));
        self.line(&format!("store i64 1, ptr {count}"));
        let drop_field = self.assign(&format!("getelementptr inbounds {llvm}, ptr {env}, i32 0, i32 1"));
        self.line(&format!("store ptr {drop}, ptr {drop_field}"));
        for (i, capture) in c.captures.iter().enumerate() {
            let ty = capture.place.ty.clone();
            let value = match capture.mode {
                CaptureMode::Ref | CaptureMode::Mut if ty.is_value() => {
                    format!("ptr {}", self.address(&capture.place))
                }
                CaptureMode::Value => {
                    let value = self.expr(&capture.place);
                    if !ty.is_value() {
                        continue;
                    }
                    format!("{} {value}", self.layout.member(&ty))
                }
                _ => continue,
            };
            let field = self.assign(&format!("getelementptr inbounds {llvm}, ptr {env}, i32 0, i32 {}", i + 2));
            self.line(&format!("store {value}, ptr {field}"));
        }
        let with_code = self.assign(&format!("insertvalue {{ ptr, ptr }} poison, ptr {code}, 0"));
        self.assign(&format!("insertvalue {{ ptr, ptr }} {with_code}, ptr {env}, 1"))
    }

    /// Emit a closure's code, taking its environment first, and the function
    /// that drops what the environment owns, and return their names. In the
    /// body, what it borrowed is reached through the pointer in its
    /// environment, and what it owns is in the environment itself.
    fn closure_code(&mut self, c: &Closure) -> (String, String) {
        let n = self.closures;
        self.closures += 1;
        let (code, drop) = (format!("@\"cobblr.closure.{n}\""), format!("@\"cobblr.closure.{n}.drop\""));
        let llvm = self.layout.member(&closure_env(c));

        let outer = std::mem::replace(&mut self.f, FnState::new(c.ret.clone()));
        self.f.scopes.push(Vec::new());
        let mut params = vec!["ptr %env".to_string()];
        for (id, ty) in &c.params {
            if !ty.is_value() {
                self.f.locals.insert(*id, Storage::Value(String::new()));
                continue;
            }
            let value = format!("%p{}", id.0);
            params.push(format!("{} {}", self.ty(ty), value));
            self.declare(*id, ty, false, value);
        }
        for (i, capture) in c.captures.iter().enumerate() {
            if !capture.place.ty.is_value() {
                self.f.locals.insert(capture.local, Storage::Value(String::new()));
                continue;
            }
            let field = self.assign(&format!("getelementptr inbounds {llvm}, ptr %env, i32 0, i32 {}", i + 2));
            let slot = match capture.mode {
                CaptureMode::Value => field,
                CaptureMode::Ref | CaptureMode::Mut => self.assign(&format!("load ptr, ptr {field}")),
            };
            self.f.locals.insert(capture.local, Storage::Slot(slot));
        }
        let value = self.block(&c.body);
        self.drop_temps_from(0);
        self.drop_scopes_from(0);
        self.ret(&value);
        let text = format!(
            "define internal {} {code}({}) {{\nentry:\n{}{}}}\n\n",
            self.ty(&c.ret),
            params.join(", "),
            self.f.allocas,
            self.f.body
        );

        self.f = FnState::new(Type::Unit);
        for (i, capture) in c.captures.iter().enumerate() {
            if capture.mode == CaptureMode::Value && self.needs_drop(&capture.place.ty) {
                let field = self.assign(&format!("getelementptr inbounds {llvm}, ptr %env, i32 0, i32 {}", i + 2));
                self.drop_at(&capture.place.ty, &field);
            }
        }
        self.line("ret void");
        let drop_text = format!(
            "define internal void {drop}(ptr %env) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        );
        self.f = outer;
        self.helpers += &text;
        self.helpers += &drop_text;
        (code, drop)
    }

    /// The thunk of a named function, made the first time it is needed: it
    /// takes an environment first, as a closure's code does, and ignores it.
    fn thunk(&mut self, id: usize) -> String {
        let function = &self.program.functions[id];
        let name = format!("@\"cobblr.thunk.{}\"", function.name);
        if !self.thunks.insert(id) {
            return name;
        }
        let ret = self.ty(&function.ret);
        let mut params = vec!["ptr %env".to_string()];
        let mut args = Vec::new();
        for (i, (_, ty)) in function.params.iter().enumerate() {
            if ty.is_value() {
                params.push(format!("{} %a{i}", self.ty(ty)));
                args.push(format!("{} %a{i}", self.ty(ty)));
            }
        }
        let call = format!("call {ret} {}({})", symbol(function), args.join(", "));
        let body = if function.ret == Type::Unit {
            format!("  {call}\n  ret void\n")
        } else {
            format!("  %r = {call}\n  ret {ret} %r\n")
        };
        self.helpers += &format!(
            "define internal {ret} {name}({}) {{\nentry:\n{body}}}\n\n",
            params.join(", ")
        );
        name
    }

    /// Emit a block and return its value, as for `expr`. Its variables are
    /// dropped at its end, after its value is taken.
    fn block(&mut self, block: &Block) -> String {
        self.f.scopes.push(Vec::new());
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
        let value = match &block.value {
            Some(e) => self.expr(e),
            None => String::new(),
        };
        let scope = self.f.scopes.pop().unwrap_or_default();
        for (ty, slot) in scope.iter().rev() {
            self.drop_at(ty, slot);
        }
        if block.ty == Type::Never {
            return POISON.to_string();
        }
        value
    }

    fn stmt(&mut self, stmt: &Stmt) {
        let mark = self.f.temps.len();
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
            } => self.let_pattern(pattern, *mutable, value),
            Stmt::Assign(target, value) => self.assign_place(target, value),
            Stmt::Expr(e) => {
                // A value no one takes is dropped.
                let value = self.expr(e);
                self.temporary(&e.ty, &value);
            }
            Stmt::Return(value) => {
                let value = match value {
                    Some(e) => self.expr(e),
                    None => String::new(),
                };
                self.drop_temps_from(0);
                self.drop_scopes_from(0);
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
                let cond = self.condition(cond);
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
            Stmt::Break | Stmt::Continue => {
                let Some(target) = self.f.loops.last() else {
                    return;
                };
                let to = match stmt {
                    Stmt::Break => target.on_break.clone(),
                    _ => target.on_continue.clone(),
                };
                let (scopes, temps) = (target.scopes, target.temps);
                self.drop_temps_from(temps);
                self.drop_scopes_from(scopes);
                self.jump(&to);
                self.unreachable();
            }
        }
        // Temporaries of a statement that never finishes are dropped where
        // it leaves; emitting the drops again after that is harmless.
        let pending = self.f.temps.split_off(mark.min(self.f.temps.len()));
        for (ty, slot) in pending.iter().rev() {
            self.drop_at(ty, slot);
        }
    }

    /// A condition, whose temporaries are dropped before branching on it.
    fn condition(&mut self, cond: &Expr) -> String {
        let mark = self.f.temps.len();
        let value = self.expr(cond);
        let pending = self.f.temps.split_off(mark);
        for (ty, slot) in pending.iter().rev() {
            self.drop_at(ty, slot);
        }
        value
    }

    /// Give a local its value: the value itself, or a stack slot holding it if
    /// it can change or owns memory. One that owns memory is dropped at the
    /// end of the block.
    fn declare(&mut self, local: LocalId, ty: &Type, mutable: bool, value: String) {
        let owns = self.needs_drop(ty);
        let storage = if (mutable || owns) && ty.is_value() {
            let slot = self.slot(ty);
            self.store(ty, &value, &slot);
            if owns {
                if let Some(scope) = self.f.scopes.last_mut() {
                    scope.push((ty.clone(), slot.clone()));
                }
            }
            Storage::Slot(slot)
        } else {
            Storage::Value(value)
        };
        self.f.locals.insert(local, storage);
    }

    /// `x = value`, `x.a.b = value` or `*r = value`: drop what is there,
    /// then store at the place's address.
    fn assign_place(&mut self, target: &Expr, value: &Expr) {
        let ty = value.ty.clone();
        let value = self.expr(value);
        // A unit has nothing to store.
        if !ty.is_value() || ty == Type::Never {
            return;
        }
        let address = self.address(target);
        self.drop_at(&ty, &address);
        self.store(&ty, &value, &address);
    }

    /// `let (a, (b, _)) = value;`. Taking parts of a value that owns
    /// memory takes the value, and the parts not named are dropped.
    fn let_pattern(&mut self, pattern: &Pattern, mutable: bool, value: &Expr) {
        let ty = value.ty.clone();
        let takes = self.needs_drop(&ty) && (kind(value) == Kind::Owned || self.binds_moved(pattern, &ty));
        if !takes {
            let value = self.read(value);
            self.bind_all(pattern, &ty, &value, mutable);
            return;
        }
        let whole = self.expr(value);
        let slot = self.slot(&ty);
        self.store(&ty, &whole, &slot);
        self.bind_all(pattern, &ty, &whole, mutable);
        self.take_bindings(pattern, &ty, &slot);
        self.drop_at(&ty, &slot);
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
            ExprKind::Field(base, index) if kind(base) != Kind::Owned => {
                let base_address = self.address(base);
                let llvm = self.ty(&base.ty);
                return self.assign(&format!(
                    "getelementptr inbounds {llvm}, ptr {base_address}, i32 0, i32 {index}"
                ));
            }
            ExprKind::Deref(reference) => return self.expr(reference),
            ExprKind::Index(vec, index) => return self.item_address(vec, index, e),
            _ => {}
        }
        if kind(e) == Kind::Owned {
            let value = self.expr(e);
            return self.hold_temporary(&e.ty, &value);
        }
        let value = self.read(e);
        let slot = self.slot(&e.ty);
        if e.ty.is_value() {
            self.store(&e.ty, &value, &slot);
        }
        slot
    }

    /// The address of `vec[index]`, once the index is checked: a negative
    /// one is huge as unsigned, so one comparison catches both ends.
    fn item_address(&mut self, vec: &Expr, index: &Expr, at: &Expr) -> String {
        let address = self.address(vec);
        let i = self.expr(index);
        let (Type::Vec(item_ty) | Type::Slice(item_ty, _)) = &vec.ty else {
            unreachable!("the type checker only indexes a `Vec`")
        };
        let llvm = self.ty(&vec.ty);
        let member = self.layout.member(item_ty);
        let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"));
        let len = self.assign(&format!("load i64, ptr {len_address}"));
        let outside = self.assign(&format!("icmp uge i64 {i}, {len}"));
        let id = self.fresh();
        self.branch(&outside, &format!("badindex{id}"), &format!("index{id}"));
        self.start(&format!("badindex{id}"));
        let location = self.location(at);
        self.line(&format!("call void @cobblr_panic_index(i64 {i}, i64 {len}, {location})"));
        self.line("unreachable");
        self.start(&format!("index{id}"));
        let items = self.assign(&format!("load ptr, ptr {address}"));
        self.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {i}"))
    }

    /// Keep a new value that is borrowed in a slot of its own, until the
    /// function returns or this code runs again, which drops the value before.
    fn hold_temporary(&mut self, ty: &Type, value: &str) -> String {
        let slot = self.slot(ty);
        if !ty.is_value() {
            return slot;
        }
        if self.needs_drop(ty) {
            self.drop_at(ty, &slot);
            self.f.scopes[0].push((ty.clone(), slot.clone()));
        }
        self.store(ty, value, &slot);
        slot
    }

    /// A new value no one takes: dropped at the end of the statement.
    fn temporary(&mut self, ty: &Type, value: &str) {
        if !self.needs_drop(ty) || value == POISON {
            return;
        }
        let slot = self.slot(ty);
        self.store(ty, value, &slot);
        self.f.temps.push((ty.clone(), slot));
    }

    /// Drop each temporary from `mark` on, without forgetting them: this is
    /// for leaving early, when the code after still drops them.
    fn drop_temps_from(&mut self, mark: usize) {
        let pending: Vec<(Type, String)> = self.f.temps[mark.min(self.f.temps.len())..].to_vec();
        for (ty, slot) in pending.iter().rev() {
            self.drop_at(ty, slot);
        }
    }

    /// Drop the variables of each scope from `depth` on, innermost first,
    /// for leaving them early.
    fn drop_scopes_from(&mut self, depth: usize) {
        let scopes: Vec<Vec<(Type, String)>> = self.f.scopes[depth.min(self.f.scopes.len())..].to_vec();
        for scope in scopes.iter().rev() {
            for (ty, slot) in scope.iter().rev() {
                self.drop_at(ty, slot);
            }
        }
    }

    fn loop_body(&mut self, body: &Block, on_continue: &str, on_break: &str) {
        let scopes = self.f.scopes.len();
        self.loop_body_from(body, on_continue, on_break, scopes);
    }

    /// A loop body, where leaving the loop drops the scopes from `scopes`
    /// on, such as one holding the loop's variable.
    fn loop_body_from(&mut self, body: &Block, on_continue: &str, on_break: &str, scopes: usize) {
        self.f.loops.push(LoopLabels {
            on_continue: on_continue.to_string(),
            on_break: on_break.to_string(),
            scopes,
            temps: self.f.temps.len(),
        });
        self.block(body);
        self.f.loops.pop();
    }

    fn for_loop(&mut self, f: &For) {
        match &f.source {
            ForSource::Range { start, end, inclusive } => self.range_loop(f, start, end, *inclusive),
            // The loop owns the `Vec`, which it drops after, or on leaving
            // early; each item is moved out in turn, leaving zeros.
            ForSource::Items(e) => {
                let vec = self.expr(e);
                let slot = self.slot(&e.ty);
                self.store(&e.ty, &vec, &slot);
                self.f.scopes.push(vec![(e.ty.clone(), slot.clone())]);
                self.items_loop(f, &e.ty, &slot, true);
                let scope = self.f.scopes.pop().unwrap_or_default();
                for (ty, slot) in scope.iter().rev() {
                    self.drop_at(ty, slot);
                }
            }
            ForSource::ItemRefs(e, _) => {
                let address = self.expr(e);
                let Type::Ref(vec_ty, _) = &e.ty else {
                    unreachable!("the type checker gives a reference to a `Vec`")
                };
                self.items_loop(f, vec_ty, &address, false);
            }
            // A slice is a value: its pointer and length are kept in a slot.
            ForSource::SliceItems(e) => {
                let value = self.read(e);
                let llvm = self.ty(&e.ty);
                let slot = self.plain_slot(&llvm);
                self.store(&e.ty, &value, &slot);
                self.items_loop(f, &e.ty, &slot, false);
            }
            ForSource::Chars(e) => self.text_loop(f, e, true),
            ForSource::Bytes(e) => self.text_loop(f, e, false),
        }
    }

    /// The variable holds each item of the `Vec` at `address`: the item
    /// itself, taken, when `owning`, or else a pointer to it.
    fn items_loop(&mut self, f: &For, vec_ty: &Type, address: &str, owning: bool) {
        let (Type::Vec(item_ty) | Type::Slice(item_ty, _)) = vec_ty else {
            unreachable!("the type checker gives a `Vec`")
        };
        let llvm = self.ty(vec_ty);
        let item = self.layout.member(item_ty);
        let id = self.fresh();
        let (head, body, step, end) = (format!("for{id}"), format!("do{id}"), format!("next{id}"), format!("done{id}"));
        let counter = self.plain_slot("i64");
        self.line(&format!("store i64 0, ptr {counter}"));
        self.jump(&head);

        self.start(&head);
        let i = self.assign(&format!("load i64, ptr {counter}"));
        let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"));
        let len = self.assign(&format!("load i64, ptr {len_address}"));
        let more = self.assign(&format!("icmp slt i64 {i}, {len}"));
        self.branch(&more, &body, &end);

        self.start(&body);
        let items = self.assign(&format!("load ptr, ptr {address}"));
        let item_address = self.assign(&format!("getelementptr inbounds {item}, ptr {items}, i64 {i}"));
        let scopes = self.f.scopes.len();
        self.f.scopes.push(Vec::new());
        if owning {
            let value = if item_ty.is_value() {
                self.assign(&format!("load {item}, ptr {item_address}"))
            } else {
                String::new()
            };
            if self.needs_drop(item_ty) {
                self.zero(item_ty, &item_address);
            }
            self.declare(f.local, item_ty, false, value);
        } else {
            self.f.locals.insert(f.local, Storage::Value(item_address));
        }
        self.loop_body_from(&f.body, &step, &end, scopes);
        self.end_scope();
        self.jump(&step);

        self.start(&step);
        let next = self.assign(&format!("add i64 {i}, 1"));
        self.line(&format!("store i64 {next}, ptr {counter}"));
        self.jump(&head);
        self.start(&end);
    }

    /// Each character of some text, decoded from UTF-8, or each byte.
    fn text_loop(&mut self, f: &For, text: &Expr, chars: bool) {
        let value = self.read(text);
        let (bytes, len) = self.text_parts(&text.ty, &value);
        let id = self.fresh();
        let (head, body, step, end) = (format!("for{id}"), format!("do{id}"), format!("next{id}"), format!("done{id}"));
        let position = self.plain_slot("i64");
        self.line(&format!("store i64 0, ptr {position}"));
        self.jump(&head);

        self.start(&head);
        let at = self.assign(&format!("load i64, ptr {position}"));
        let more = self.assign(&format!("icmp slt i64 {at}, {len}"));
        self.branch(&more, &body, &end);

        self.start(&body);
        let value = if chars {
            // Moves the position past the character.
            self.assign(&format!("call i32 @cobblr_next_char(ptr {bytes}, i64 {len}, ptr {position})"))
        } else {
            let address = self.assign(&format!("getelementptr inbounds i8, ptr {bytes}, i64 {at}"));
            let byte = self.assign(&format!("load i8, ptr {address}"));
            let next = self.assign(&format!("add i64 {at}, 1"));
            self.line(&format!("store i64 {next}, ptr {position}"));
            self.assign(&format!("zext i8 {byte} to i64"))
        };
        self.f.locals.insert(f.local, Storage::Value(value));
        self.loop_body(&f.body, &step, &end);
        self.jump(&step);
        self.start(&step);
        self.jump(&head);
        self.start(&end);
    }

    /// Close the innermost scope, dropping its variables.
    fn end_scope(&mut self) {
        let scope = self.f.scopes.pop().unwrap_or_default();
        for (ty, slot) in scope.iter().rev() {
            self.drop_at(ty, slot);
        }
    }

    /// The counter cannot overflow: it is only incremented below the end.
    fn range_loop(&mut self, f: &For, start: &Expr, end: &Expr, inclusive: bool) {
        let ty = self.ty(&f.ty);
        let start = self.expr(start);
        let end_value = self.expr(end);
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
        let op = if inclusive { "sle" } else { "slt" };
        let more = self.assign(&format!("icmp {op} {ty} {counter}, {end_value}"));
        self.branch(&more, &body, &end);

        self.start(&body);
        self.f.locals.insert(f.local, Storage::Value(counter.clone()));
        self.loop_body(&f.body, &step, &end);
        self.jump(&step);

        self.start(&step);
        if inclusive {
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
        let cond = self.condition(&s.cond);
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
    ///
    /// If an arm takes parts of a value that owns memory, the match takes
    /// the value into a slot of its own. An arm that matches takes the parts
    /// it names, once its guard has passed, and the rest is dropped after.
    fn match_expr(&mut self, m: &Match, ty: &Type) -> String {
        let value_ty = m.value.ty.clone();
        let takes = self.needs_drop(&value_ty)
            && (kind(&m.value) == Kind::Owned || m.arms.iter().any(|a| self.binds_moved(&a.pattern, &value_ty)));
        let (value, whole) = if takes {
            let value = self.expr(&m.value);
            let slot = self.slot(&value_ty);
            self.store(&value_ty, &value, &slot);
            self.f.scopes.push(vec![(value_ty.clone(), slot.clone())]);
            (value, Some(slot))
        } else {
            (self.read(&m.value), None)
        };
        self.f.locals.insert(m.local, Storage::Value(value.clone()));
        let id = self.fresh();
        let end = format!("endmatch{id}");
        let mut incoming = Vec::new();
        for (i, arm) in m.arms.iter().enumerate() {
            let next = format!("arm{id}.{}", i + 1);
            self.test_pattern(&arm.pattern, &value_ty, &value, &next);
            if let Some(guard) = &arm.guard {
                let passed = self.condition(guard);
                let body = format!("body{id}.{i}");
                self.branch(&passed, &body, &next);
                self.start(&body);
            }
            self.f.scopes.push(Vec::new());
            if let Some(slot) = &whole {
                self.take_bindings(&arm.pattern, &value_ty, slot);
            }
            let value = self.block(&arm.body);
            let scope = self.f.scopes.pop().unwrap_or_default();
            for (ty, slot) in scope.iter().rev() {
                self.drop_at(ty, slot);
            }
            incoming.push(format!("[ {value}, %{} ]", self.f.label));
            self.jump(&end);
            self.start(&next);
        }
        // The type checker made sure that an arm matches.
        self.line("unreachable");

        self.start(&end);
        let result = if ty.is_value() {
            self.assign(&format!("phi {} {}", self.ty(ty), incoming.join(", ")))
        } else {
            String::new()
        };
        if whole.is_some() {
            let scope = self.f.scopes.pop().unwrap_or_default();
            for (ty, slot) in scope.iter().rev() {
                self.drop_at(ty, slot);
            }
        }
        result
    }

    /// Whether a pattern binds by name a part of the value that is not
    /// `Copy`, which takes that part. As the move checker decides.
    fn binds_moved(&self, pattern: &Pattern, ty: &Type) -> bool {
        let types = &self.program.types;
        match pattern {
            // A shared value is copied out with its count, as if taken.
            Pattern::Bind(_) => !types.is_copy(ty) || self.needs_drop(ty),
            Pattern::Wildcard | Pattern::Int(_) | Pattern::Bool(_) | Pattern::Str(_) | Pattern::Test(_) => false,
            Pattern::Or(items) => items.iter().any(|p| self.binds_moved(p, ty)),
            Pattern::Tuple(items) => {
                let fields = types.fields(ty);
                items.iter().zip(&fields).any(|(p, t)| self.binds_moved(p, t))
            }
            Pattern::Variant(v, items) => match ty {
                Type::Enum(named, args) => {
                    let fields = types.variant_fields(named, args, *v);
                    items.iter().zip(&fields).any(|(p, t)| self.binds_moved(p, t))
                }
                _ => false,
            },
        }
    }

    /// The names of a pattern that own memory take their parts of the value
    /// at `address`: they get slots of their own, dropped with the scope,
    /// and zeros are left where the parts were.
    fn take_bindings(&mut self, pattern: &Pattern, ty: &Type, address: &str) {
        match pattern {
            Pattern::Bind(local) if self.needs_drop(ty) => {
                if let Some(Storage::Value(value)) = self.f.locals.get(local).cloned() {
                    self.declare(*local, ty, false, value);
                }
                self.zero(ty, address);
            }
            Pattern::Tuple(items) => {
                let fields = self.program.types.fields(ty);
                let llvm = self.ty(ty);
                for (i, (item, field_ty)) in items.iter().zip(&fields).enumerate() {
                    if self.needs_drop(field_ty) {
                        let field = self.assign(&format!(
                            "getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 {i}"
                        ));
                        self.take_bindings(item, field_ty, &field);
                    }
                }
            }
            Pattern::Variant(variant, items) => {
                let (named, args) = enum_of(ty);
                let variant_ty = self.layout.variant(named, args, *variant);
                let llvm = self.ty(ty);
                let payload = self.assign(&format!(
                    "getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"
                ));
                let fields = self.variant_types(ty, *variant);
                for (i, (item, field_ty)) in items.iter().zip(&fields).enumerate() {
                    if self.needs_drop(field_ty) {
                        let field = self.assign(&format!(
                            "getelementptr inbounds {variant_ty}, ptr {payload}, i32 0, i32 {i}"
                        ));
                        self.take_bindings(item, field_ty, &field);
                    }
                }
            }
            _ => {}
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
            // The closure is made, called with the value, and dropped.
            Pattern::Test(test) => {
                let Type::Fn(params, _) = &test.ty else {
                    unreachable!("a test is a closure")
                };
                let given = params[0].clone();
                let function = self.expr(test);
                let mut args = Vec::new();
                if given.is_value() {
                    let arg = match &given {
                        Type::Ref(..) => {
                            let slot = self.slot(ty);
                            self.store(ty, value, &slot);
                            slot
                        }
                        _ => self.clone_value(ty, value),
                    };
                    args.push(format!("{} {arg}", self.ty(&given)));
                }
                let code = self.assign(&format!("extractvalue {{ ptr, ptr }} {function}, 0"));
                let env = self.assign(&format!("extractvalue {{ ptr, ptr }} {function}, 1"));
                args.insert(0, format!("ptr {env}"));
                let matched = self.assign(&format!("call i1 {code}({})", args.join(", ")));
                self.line(&format!("call void @cobblr_env_release(ptr {env})"));
                self.continue_if(&matched, fail);
            }
            Pattern::Str(text) => {
                let literal = self.str_constant(text);
                let matched = self.compare_text(CompareOp::Equal, ty, value, &Type::BStr, &literal);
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
        // An `async fn` keeps its result in its promise, and suspends.
        if let Some(coro) = &self.f.coro {
            let (promise, promise_ty, result) = (coro.promise.clone(), coro.promise_ty.clone(), coro.result.clone());
            if result.is_value() && value != POISON {
                let slot = self.assign(&format!("getelementptr inbounds {promise_ty}, ptr {promise}, i32 0, i32 2"));
                self.store(&result, value, &slot);
            }
            self.jump("coro.final");
            return;
        }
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

    /// A stack slot. One for a type that owns memory starts as zeros, which
    /// own nothing, so that dropping it before anything is stored is harmless.
    fn slot(&mut self, ty: &Type) -> String {
        let slot = format!("%s{}", self.fresh());
        // A unit gets an empty struct, which can be pointed to.
        let llvm = self.layout.member(ty);
        let _ = writeln!(self.f.allocas, "  {slot} = alloca {llvm}");
        if self.needs_drop(ty) {
            let _ = writeln!(self.f.allocas, "  store {llvm} zeroinitializer, ptr {slot}");
        }
        slot
    }

    fn store(&mut self, ty: &Type, value: &str, slot: &str) {
        self.line(&format!("store {} {value}, ptr {slot}", self.ty(ty)));
    }

    /// Leave zeros at an address, which own nothing.
    fn zero(&mut self, ty: &Type, address: &str) {
        let llvm = self.ty(ty);
        self.line(&format!("store {llvm} zeroinitializer, ptr {address}"));
    }

    /// Emit an expression whose value is taken, and return its LLVM value,
    /// which is empty for unit and poison if it is never reached. Taking a
    /// place that owns memory moves out of it, unless it is `Copy`, which a
    /// type that needs dropping only is by sharing, as a function value
    /// does: then the copy is counted.
    fn expr(&mut self, expr: &Expr) -> String {
        let value = self.expr_value(expr);
        if expr.ty == Type::Never {
            return POISON.to_string();
        }
        if kind(expr) != Kind::Owned && self.shares(&expr.ty) {
            return self.clone_value(&expr.ty, &value);
        }
        if kind(expr) == Kind::Place && self.needs_drop(&expr.ty) {
            let address = self.address(expr);
            self.zero(&expr.ty, &address);
        }
        value
    }

    /// Emit an expression that is only looked at. A new value that owns
    /// memory is dropped at the end of the statement.
    fn read(&mut self, expr: &Expr) -> String {
        let value = self.expr_value(expr);
        if expr.ty == Type::Never {
            return POISON.to_string();
        }
        if kind(expr) == Kind::Owned {
            self.temporary(&expr.ty, &value);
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
            ExprKind::Str(text) => self.str_constant(text),
            // Its value is made of literals: emit it where it is used.
            ExprKind::Global(id) => {
                let program: &'a Program = self.program;
                self.expr_value(&program.globals[*id].value)
            }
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
                let (l_ty, r_ty) = (l.ty.clone(), r.ty.clone());
                let l = self.read(l);
                let r = self.read(r);
                if l_ty.is_text() || r_ty.is_text() {
                    return self.compare_text(*op, &l_ty, &l, &r_ty, &r);
                }
                // If one side is never reached, the other has the type.
                let operand = if l_ty == Type::Never { r_ty } else { l_ty };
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
                    (Type::Char, Type::Int32) => return value,
                    (Type::Char, _) => "zext",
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
            // A named function's value: a thunk that takes an environment it
            // ignores, so that it is called as closures are, and none.
            ExprKind::FnRef(id, _) => {
                let thunk = self.thunk(id.0);
                format!("{{ ptr {thunk}, ptr null }}")
            }
            // The code is called with the environment first.
            ExprKind::CallValue(callee, args) => {
                let Type::Fn(params, _) = &callee.ty else {
                    unreachable!("the type checker only calls functions")
                };
                let params = params.clone();
                let function = self.read(callee);
                let mut values = vec![String::new()];
                for (arg, param_ty) in args.iter().zip(&params) {
                    let value = self.expr(arg);
                    if param_ty.is_value() {
                        values.push(format!("{} {}", self.ty(param_ty), value));
                    }
                }
                if function == POISON {
                    return POISON.to_string();
                }
                let code = self.assign(&format!("extractvalue {{ ptr, ptr }} {function}, 0"));
                let env = self.assign(&format!("extractvalue {{ ptr, ptr }} {function}, 1"));
                values[0] = format!("ptr {env}");
                let call = format!("call {} {code}({})", ty, values.join(", "));
                if expr.ty == Type::Unit {
                    self.line(&call);
                    String::new()
                } else {
                    self.assign(&call)
                }
            }
            ExprKind::Closure(c) => self.closure(c),
            ExprKind::Block(b) => self.block(b),
            ExprKind::Await(future) => self.await_expr(future, &expr.ty),
            ExprKind::Suspend => {
                let id = self.fresh();
                let (resume, destroy) = (format!("suspend{id}.resume"), format!("suspend{id}.destroy"));
                let resumed = self.assign("call i8 @llvm.coro.suspend(token none, i1 false)");
                self.line(&format!(
                    "switch i8 {resumed}, label %coro.suspend [ i8 0, label %{resume} i8 1, label %{destroy} ]"
                ));
                self.start(&destroy);
                self.drop_temps_from(0);
                self.drop_scopes_from(0);
                self.jump("coro.cleanup");
                self.start(&resume);
                String::new()
            }
            // The executor runs it from now on; the handle is its future's.
            ExprKind::Spawn(future) => {
                let value = self.expr(future);
                self.assign(&format!("call ptr @cobblr_spawn(ptr {value})"))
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
            // A field of a new value: what is left of the value is dropped.
            ExprKind::Field(inner, index) if kind(inner) == Kind::Owned => {
                let value = self.expr(inner);
                let field = self.field(&inner.ty, &value, *index);
                if self.needs_drop(&inner.ty) {
                    let rest = if self.needs_drop(&expr.ty) {
                        let llvm = self.ty(&inner.ty);
                        let member = self.layout.member(&expr.ty);
                        self.assign(&format!("insertvalue {llvm} {value}, {member} zeroinitializer, {index}"))
                    } else {
                        value
                    };
                    self.temporary(&inner.ty, &rest);
                }
                field
            }
            ExprKind::Field(inner, index) => {
                let value = self.read(inner);
                self.field(&inner.ty, &value, *index)
            }
            ExprKind::Let(local, value, body) => {
                let value_ty = value.ty.clone();
                let value = self.expr(value);
                if self.needs_drop(&value_ty) {
                    // Taken by the body; dropped after it, if it is not.
                    let slot = self.slot(&value_ty);
                    self.store(&value_ty, &value, &slot);
                    self.f.temps.push((value_ty, slot.clone()));
                    self.f.locals.insert(*local, Storage::Slot(slot));
                } else {
                    self.f.locals.insert(*local, Storage::Value(value));
                }
                self.expr(body)
            }
            ExprKind::Print(parts, stderr) => {
                let out = if *stderr { STDERR } else { STDOUT };
                // Evaluate everything first, so a panic prints none of it.
                let values: Vec<(Type, String)> = parts
                    .iter()
                    .filter_map(|p| match p {
                        PrintPart::Value(e) => Some((e.ty.clone(), self.read(e))),
                        PrintPart::Text(_) => None,
                    })
                    .collect();
                let mut values = values.into_iter();
                for part in parts {
                    match part {
                        PrintPart::Text(text) => self.write_text(text, out),
                        PrintPart::Value(_) => {
                            if let Some((ty, value)) = values.next() {
                                self.write_value(&ty, &value, out, false);
                            }
                        }
                    }
                }
                String::new()
            }
            // Written into a new `String`, the way `print` writes.
            ExprKind::Concat(parts) => {
                let values: Vec<(Type, String)> = parts.iter().map(|p| (p.ty.clone(), self.read(p))).collect();
                let slot = self.slot(&Type::String);
                self.zero(&Type::String, &slot);
                for (part_ty, value) in values {
                    self.write_value(&part_ty, &value, &slot, false);
                }
                self.assign(&format!("load {ty}, ptr {slot}"))
            }
            ExprKind::View(inner) => {
                let string = if kind(inner) == Kind::Owned {
                    let value = self.expr(inner);
                    self.hold_temporary(&inner.ty, &value);
                    value
                } else {
                    self.read(inner)
                };
                let (text, len) = self.text_parts(&inner.ty, &string);
                let with_text = self.assign(&format!("insertvalue {ty} poison, ptr {text}, 0"));
                self.assign(&format!("insertvalue {ty} {with_text}, i64 {len}, 1"))
            }
            ExprKind::Clone(inner) => {
                let value = self.read(inner);
                self.clone_value(&inner.ty, &value)
            }
            ExprKind::Len(inner) => {
                let value = self.read(inner);
                let (_, len) = self.text_parts(&inner.ty, &value);
                len
            }
            ExprKind::Append(target, text) => {
                let text_ty = text.ty.clone();
                let text = self.read(text);
                let address = self.address(target);
                self.write_value(&text_ty, &text, &address, false);
                String::new()
            }
            ExprKind::Index(..) => {
                let address = self.address(expr);
                if expr.ty.is_value() {
                    self.assign(&format!("load {ty}, ptr {address}"))
                } else {
                    String::new()
                }
            }
            ExprKind::Slice(text, start, end, inclusive) => {
                let value = if kind(text) == Kind::Owned {
                    let value = self.expr(text);
                    self.hold_temporary(&text.ty, &value);
                    value
                } else {
                    self.read(text)
                };
                let start = self.expr(start);
                let end = end.as_ref().map(|end| self.expr(end));
                // Text and items both start with a pointer and a length.
                let (bytes, len) = self.text_parts(&text.ty, &value);
                let mut end = end.unwrap_or_else(|| len.clone());
                if *inclusive {
                    end = self.assign(&format!("add i64 {end}, 1"));
                }
                let location = self.location(expr);
                let (check, member) = match &text.ty {
                    Type::Vec(item) | Type::Slice(item, _) => ("cobblr_check_range", self.layout.member(item)),
                    _ => ("cobblr_check_slice", "i8".to_string()),
                };
                self.line(&format!(
                    "call void @{check}(ptr {bytes}, i64 {len}, i64 {start}, i64 {end}, {location})"
                ));
                let from = self.assign(&format!("getelementptr inbounds {member}, ptr {bytes}, i64 {start}"));
                let count = self.assign(&format!("sub i64 {end}, {start}"));
                let with_text = self.assign(&format!("insertvalue {ty} poison, ptr {from}, 0"));
                self.assign(&format!("insertvalue {ty} {with_text}, i64 {count}, 1"))
            }
            // The items are evaluated first, so a panic leaves nothing allocated.
            ExprKind::VecLit(items) => {
                let Type::Vec(item_ty) = &expr.ty else {
                    unreachable!("a `Vec` literal is a `Vec`")
                };
                let values: Vec<String> = items.iter().map(|e| self.expr(e)).collect();
                let slot = self.plain_slot(&ty);
                self.zero(&expr.ty, &slot);
                if !values.is_empty() {
                    let size = self.layout.item_size(item_ty);
                    let member = self.layout.member(item_ty);
                    self.line(&format!("call void @cobblr_vec_reserve(ptr {slot}, i64 {}, i64 {size})", values.len()));
                    let buffer = self.assign(&format!("load ptr, ptr {slot}"));
                    if item_ty.is_value() {
                        for (i, value) in values.iter().enumerate() {
                            let address = self.assign(&format!("getelementptr inbounds {member}, ptr {buffer}, i64 {i}"));
                            self.line(&format!("store {member} {value}, ptr {address}"));
                        }
                    }
                    let len_address = self.assign(&format!("getelementptr inbounds {ty}, ptr {slot}, i32 0, i32 1"));
                    self.line(&format!("store i64 {}, ptr {len_address}", values.len()));
                }
                self.assign(&format!("load {ty}, ptr {slot}"))
            }
            ExprKind::VecOp(op, values) => self.vec_op(*op, values, expr),
            ExprKind::TraitCall(..) => unreachable!("monomorphization resolves trait calls"),
            ExprKind::Error => unreachable!("the type checker rejects programs with errors"),
        }
    }

    // ---- Vec ----

    /// A method of `Vec`. `values[0]` is the `Vec`, and `at` the call.
    fn vec_op(&mut self, op: VecOp, values: &[Expr], at: &Expr) -> String {
        let vec = &values[0];
        let (Type::Vec(item_ty) | Type::Slice(item_ty, _)) = &vec.ty else {
            unreachable!("the type checker calls these on a `Vec`")
        };
        let item_ty = (**item_ty).clone();
        let llvm = self.ty(&vec.ty);
        let member = self.layout.member(&item_ty);
        let size = self.layout.item_size(&item_ty);
        match op {
            VecOp::Len | VecOp::IsEmpty => {
                let value = self.read(vec);
                let len = self.assign(&format!("extractvalue {llvm} {value}, 1"));
                match op {
                    VecOp::Len => len,
                    _ => self.assign(&format!("icmp eq i64 {len}, 0")),
                }
            }
            VecOp::Push => {
                let value = self.expr(&values[1]);
                let address = self.address(vec);
                self.line(&format!("call void @cobblr_vec_reserve(ptr {address}, i64 1, i64 {size})"));
                let items = self.assign(&format!("load ptr, ptr {address}"));
                let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"));
                let len = self.assign(&format!("load i64, ptr {len_address}"));
                if item_ty.is_value() {
                    let slot = self.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {len}"));
                    self.line(&format!("store {member} {value}, ptr {slot}"));
                }
                let new_len = self.assign(&format!("add i64 {len}, 1"));
                self.line(&format!("store i64 {new_len}, ptr {len_address}"));
                String::new()
            }
            // The last item is taken: past the new length, it needs no zeros.
            VecOp::Pop => {
                let address = self.address(vec);
                let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"));
                let len = self.assign(&format!("load i64, ptr {len_address}"));
                let empty = self.assign(&format!("icmp eq i64 {len}, 0"));
                let last = self.assign(&format!("sub i64 {len}, 1"));
                self.maybe_item(&at.ty, &empty, Some(&item_ty), |this| {
                    this.line(&format!("store i64 {last}, ptr {len_address}"));
                    let items = this.assign(&format!("load ptr, ptr {address}"));
                    this.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {last}"))
                })
            }
            VecOp::First | VecOp::Last => {
                let value = self.read(vec);
                let items = self.assign(&format!("extractvalue {llvm} {value}, 0"));
                let len = self.assign(&format!("extractvalue {llvm} {value}, 1"));
                let empty = self.assign(&format!("icmp eq i64 {len}, 0"));
                let index = if op == VecOp::First { "0".to_string() } else { self.assign(&format!("sub i64 {len}, 1")) };
                // A reference to the item: its address.
                self.maybe_item(&at.ty, &empty, None, |this| {
                    this.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {index}"))
                })
            }
            VecOp::Insert => {
                let index = self.expr(&values[1]);
                let value = self.expr(&values[2]);
                let address = self.address(vec);
                let location = self.location(at);
                let slot = self.assign(&format!(
                    "call ptr @cobblr_vec_insert(ptr {address}, i64 {index}, i64 {size}, {location})"
                ));
                if item_ty.is_value() {
                    self.line(&format!("store {member} {value}, ptr {slot}"));
                }
                String::new()
            }
            VecOp::Remove => {
                let index = self.expr(&values[1]);
                let address = self.address(vec);
                let out = self.plain_slot(&member);
                let location = self.location(at);
                self.line(&format!(
                    "call void @cobblr_vec_remove(ptr {address}, i64 {index}, i64 {size}, ptr {out}, {location})"
                ));
                if item_ty.is_value() {
                    self.assign(&format!("load {member}, ptr {out}"))
                } else {
                    String::new()
                }
            }
            VecOp::Contains => {
                let value = self.read(vec);
                let wanted = self.read(&values[1]);
                let items = self.assign(&format!("extractvalue {llvm} {value}, 0"));
                let len = self.assign(&format!("extractvalue {llvm} {value}, 1"));
                if !item_ty.is_value() {
                    return self.assign(&format!("icmp ne i64 {len}, 0"));
                }
                let helper = self.helper("contains", &item_ty);
                self.assign(&format!("call i1 {helper}(ptr {items}, i64 {len}, {member} {wanted})"))
            }
            VecOp::Clear => {
                let address = self.address(vec);
                self.drop_items(&vec.ty, &address);
                let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"));
                self.line(&format!("store i64 0, ptr {len_address}"));
                String::new()
            }
            // A `Vec` and a slice both start with the items and their count.
            VecOp::Reverse => {
                let value = self.read(vec);
                let items = self.assign(&format!("extractvalue {llvm} {value}, 0"));
                let len = self.assign(&format!("extractvalue {llvm} {value}, 1"));
                self.line(&format!("call void @cobblr_reverse(ptr {items}, i64 {len}, i64 {size})"));
                String::new()
            }
            VecOp::SplitAtMut => {
                let value = self.read(vec);
                let at_index = self.expr(&values[1]);
                let items = self.assign(&format!("extractvalue {llvm} {value}, 0"));
                let len = self.assign(&format!("extractvalue {llvm} {value}, 1"));
                let location = self.location(at);
                self.line(&format!("call void @cobblr_check_split(i64 {len}, i64 {at_index}, {location})"));
                let rest = self.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {at_index}"));
                let rest_len = self.assign(&format!("sub i64 {len}, {at_index}"));
                let slice = "{ ptr, i64 }";
                let first = self.assign(&format!("insertvalue {slice} poison, ptr {items}, 0"));
                let first = self.assign(&format!("insertvalue {slice} {first}, i64 {at_index}, 1"));
                let second = self.assign(&format!("insertvalue {slice} poison, ptr {rest}, 0"));
                let second = self.assign(&format!("insertvalue {slice} {second}, i64 {rest_len}, 1"));
                let pair = self.ty(&at.ty);
                let with_first = self.assign(&format!("insertvalue {pair} poison, {slice} {first}, 0"));
                self.assign(&format!("insertvalue {pair} {with_first}, {slice} {second}, 1"))
            }
        }
    }

    /// `None` when `empty`, or else `Some` of the item at the address that
    /// `item` emits: an `Option` of type `ty`, of the item itself, of type
    /// `item_ty`, or of the address when that is `None`.
    fn maybe_item(&mut self, ty: &Type, empty: &str, item_ty: Option<&Type>, item: impl FnOnce(&mut Self) -> String) -> String {
        let id = self.fresh();
        let (none, some, end) = (format!("none{id}"), format!("some{id}"), format!("maybe{id}"));
        self.branch(empty, &none, &some);
        self.start(&some);
        let address = item(self);
        let value = match item_ty {
            Some(item_ty) if item_ty.is_value() => {
                let member = self.layout.member(item_ty);
                self.assign(&format!("load {member}, ptr {address}"))
            }
            Some(_) => String::new(),
            None => address,
        };
        let with_item = self.build_variant(ty, 1, &[value]);
        let some_end = self.f.label.clone();
        self.jump(&end);
        self.start(&none);
        let without = self.build_variant(ty, 0, &[]);
        self.jump(&end);
        self.start(&end);
        let llvm = self.ty(ty);
        self.assign(&format!("phi {llvm} [ {with_item}, %{some_end} ], [ {without}, %{none} ]"))
    }

    /// Emit `body` once, run for each `i` from 0 up to `len`.
    fn count_loop(&mut self, len: &str, body: &mut dyn FnMut(&mut Self, &str)) {
        let id = self.fresh();
        let (head, each, end) = (format!("each{id}"), format!("item{id}"), format!("eachdone{id}"));
        let counter = self.plain_slot("i64");
        self.line(&format!("store i64 0, ptr {counter}"));
        self.jump(&head);
        self.start(&head);
        let i = self.assign(&format!("load i64, ptr {counter}"));
        let more = self.assign(&format!("icmp slt i64 {i}, {len}"));
        self.branch(&more, &each, &end);
        self.start(&each);
        body(self, &i);
        let next = self.assign(&format!("add i64 {i}, 1"));
        self.line(&format!("store i64 {next}, ptr {counter}"));
        self.jump(&head);
        self.start(&end);
    }

    /// Drop each item of the `Vec` at `address`, leaving its memory.
    fn drop_items(&mut self, vec_ty: &Type, address: &str) {
        let Type::Vec(item_ty) = vec_ty else {
            return;
        };
        if !self.needs_drop(item_ty) {
            return;
        }
        let item_ty = (**item_ty).clone();
        let llvm = self.ty(vec_ty);
        let member = self.layout.member(&item_ty);
        let items = self.assign(&format!("load ptr, ptr {address}"));
        let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {address}, i32 0, i32 1"));
        let len = self.assign(&format!("load i64, ptr {len_address}"));
        self.count_loop(&len, &mut |this, i| {
            let item = this.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {i}"));
            this.drop_at(&item_ty, &item);
        });
    }

    /// Whether a `Vec`'s items hold `%x`, comparing each with `==`.
    fn contains_helper(&mut self, name: &str, item_ty: &Type) -> String {
        let member = self.layout.member(item_ty);
        self.count_loop("%len", &mut |this, i| {
            let address = this.assign(&format!("getelementptr inbounds {member}, ptr %items, i64 {i}"));
            let item = this.assign(&format!("load {member}, ptr {address}"));
            let same = this.equal(item_ty, "%x", &item);
            let next = format!("notyet{}", this.fresh());
            this.branch(&same, "found", &next);
            this.start(&next);
        });
        self.line("ret i1 false");
        self.start("found");
        self.line("ret i1 true");
        format!(
            "define internal i1 {name}(ptr %items, i64 %len, {member} %x) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        )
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
        // A plain slot: the value is only put together in it.
        let slot = format!("%s{}", self.fresh());
        let _ = writeln!(self.f.allocas, "  {slot} = alloca {llvm}");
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
        // A plain slot: the value is still owned by where it came from.
        let slot = format!("%s{}", self.fresh());
        let _ = writeln!(self.f.allocas, "  {slot} = alloca {llvm}");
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

    // ---- Text ----

    /// A literal's `BStr`: its bytes, which are a constant, and its length.
    fn str_constant(&mut self, text: &str) -> String {
        if text.is_empty() {
            return "{ ptr null, i64 0 }".to_string();
        }
        let constant = self.constant(text.as_bytes());
        format!("{{ ptr {constant}, i64 {} }}", text.len())
    }

    /// The pointer and length of a `String` or `BStr`, which both start with them.
    fn text_parts(&mut self, ty: &Type, value: &str) -> (String, String) {
        let llvm = self.ty(ty);
        let text = self.assign(&format!("extractvalue {llvm} {value}, 0"));
        let len = self.assign(&format!("extractvalue {llvm} {value}, 1"));
        (text, len)
    }

    /// Compare text by its bytes, a `String` or `BStr` on either side.
    fn compare_text(&mut self, op: CompareOp, l_ty: &Type, l: &str, r_ty: &Type, r: &str) -> String {
        if l == POISON || r == POISON {
            return POISON.to_string();
        }
        let (l_text, l_len) = self.text_parts(l_ty, l);
        let (r_text, r_len) = self.text_parts(r_ty, r);
        let order = self.assign(&format!(
            "call i32 @cobblr_text_compare(ptr {l_text}, i64 {l_len}, ptr {r_text}, i64 {r_len})"
        ));
        self.assign(&format!("icmp {} i32 {order}, 0", condition(op)))
    }

    // ---- Comparing ----

    fn compare(&mut self, op: CompareOp, ty: &Type, l: &str, r: &str) -> String {
        if ty.is_float() {
            let llvm = self.ty(ty);
            return self.assign(&format!("fcmp {} {llvm} {l}, {r}", float_condition(op)));
        }
        if ty.is_text() {
            return self.compare_text(op, ty, l, ty, r);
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

    /// An i1 for `l == r`, comparing field by field, and references by what
    /// they point to.
    fn equal(&mut self, ty: &Type, l: &str, r: &str) -> String {
        match ty {
            Type::Unit => "true".to_string(),
            Type::Ref(inner, _) if !inner.is_value() => "true".to_string(),
            Type::Ref(inner, _) => {
                let llvm = self.ty(inner);
                let a = self.assign(&format!("load {llvm}, ptr {l}"));
                let b = self.assign(&format!("load {llvm}, ptr {r}"));
                self.equal(inner, &a, &b)
            }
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
            Type::Vec(_) => self.eq_vec(ty),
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

    /// Equal lengths, then each pair of items, stopping at the first that
    /// differ.
    fn eq_vec(&mut self, ty: &Type) -> String {
        let (Type::Vec(item_ty) | Type::Slice(item_ty, _)) = ty else {
            unreachable!("only for a `Vec`")
        };
        let item_ty = (**item_ty).clone();
        let llvm = self.ty(ty);
        let member = self.layout.member(&item_ty);
        let a_items = self.assign(&format!("extractvalue {llvm} %a, 0"));
        let a_len = self.assign(&format!("extractvalue {llvm} %a, 1"));
        let b_items = self.assign(&format!("extractvalue {llvm} %b, 0"));
        let b_len = self.assign(&format!("extractvalue {llvm} %b, 1"));
        let same_len = self.assign(&format!("icmp eq i64 {a_len}, {b_len}"));
        self.branch(&same_len, "items", "differ");
        self.start("items");
        if item_ty.is_value() {
            self.count_loop(&a_len, &mut |this, i| {
                let a = this.assign(&format!("getelementptr inbounds {member}, ptr {a_items}, i64 {i}"));
                let b = this.assign(&format!("getelementptr inbounds {member}, ptr {b_items}, i64 {i}"));
                let a = this.assign(&format!("load {member}, ptr {a}"));
                let b = this.assign(&format!("load {member}, ptr {b}"));
                let same = this.equal(&item_ty, &a, &b);
                let next = format!("same{}", this.fresh());
                this.branch(&same, &next, "differ");
                this.start(&next);
            });
        }
        let all_end = self.f.label.clone();
        self.jump("result");
        self.start("differ");
        self.jump("result");
        self.start("result");
        self.assign(&format!("phi i1 [ true, %{all_end} ], [ false, %differ ]"))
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

    /// The name of a function that prints, compares, clones or drops values
    /// of a type, generated the first time it is needed.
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
            "contains" => self.contains_helper(&name, ty),
            "drop" => self.drop_helper(&name, ty),
            "clone" => self.clone_helper(&name, ty),
            _ => self.print_helper(&name, ty),
        };
        self.f = outer;
        self.helpers += &text;
        name
    }

    // ---- Dropping and cloning ----

    /// Drop the value at an address, if it owns memory, leaving zeros.
    fn drop_at(&mut self, ty: &Type, address: &str) {
        if !self.needs_drop(ty) {
            return;
        }
        if *ty == Type::String {
            self.line(&format!("call void @cobblr_string_drop(ptr {address})"));
            return;
        }
        // A future is destroyed; a task is let go, to finish on its own.
        if let Type::Future(_) | Type::Task(_) = ty {
            let handle = self.assign(&format!("load ptr, ptr {address}"));
            let drop = if matches!(ty, Type::Future(_)) { "cobblr_future_drop" } else { "cobblr_task_drop" };
            self.line(&format!("call void @{drop}(ptr {handle})"));
            self.line(&format!("store ptr null, ptr {address}"));
            return;
        }
        // One copy fewer shares the environment.
        if let Type::Fn(..) = ty {
            let env_address = self.assign(&format!("getelementptr inbounds {{ ptr, ptr }}, ptr {address}, i32 0, i32 1"));
            let env = self.assign(&format!("load ptr, ptr {env_address}"));
            self.line(&format!("call void @cobblr_env_release(ptr {env})"));
            self.zero(ty, address);
            return;
        }
        let helper = self.helper("drop", ty);
        self.line(&format!("call void {helper}(ptr {address})"));
    }

    /// Drops each field that owns memory, or each of the variant's fields.
    fn drop_helper(&mut self, name: &str, ty: &Type) -> String {
        let llvm = self.ty(ty);
        match ty {
            Type::Vec(_) => {
                self.drop_items(ty, "%p");
                self.line("call void @cobblr_vec_free(ptr %p)");
            }
            Type::Enum(named, args) => {
                let count = self.program.types.enums[named.id].variants.len();
                let tag_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr %p, i32 0, i32 0"));
                let tag = self.assign(&format!("load i64, ptr {tag_address}"));
                let payload = self.assign(&format!("getelementptr inbounds {llvm}, ptr %p, i32 0, i32 1"));
                let cases: Vec<String> = (0..count).map(|v| format!("i64 {v}, label %v{v}")).collect();
                self.line(&format!("switch i64 {tag}, label %end [ {} ]", cases.join(" ")));
                for v in 0..count {
                    self.start(&format!("v{v}"));
                    let variant_ty = self.layout.variant(named, args, v);
                    for (i, field_ty) in self.variant_types(ty, v).iter().enumerate() {
                        if self.needs_drop(field_ty) {
                            let field = self.assign(&format!(
                                "getelementptr inbounds {variant_ty}, ptr {payload}, i32 0, i32 {i}"
                            ));
                            self.drop_at(field_ty, &field);
                        }
                    }
                    self.jump("end");
                }
                self.start("end");
            }
            _ => {
                for (i, field_ty) in self.program.types.fields(ty).iter().enumerate() {
                    if self.needs_drop(field_ty) {
                        let field = self.assign(&format!("getelementptr inbounds {llvm}, ptr %p, i32 0, i32 {i}"));
                        self.drop_at(field_ty, &field);
                    }
                }
            }
        }
        self.line("ret void");
        format!(
            "define internal void {name}(ptr %p) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        )
    }

    /// A deep copy of a value: new memory for each `String` in it.
    fn clone_value(&mut self, ty: &Type, value: &str) -> String {
        if !self.needs_drop(ty) || value == POISON {
            return value.to_string();
        }
        let helper = self.helper("clone", ty);
        let llvm = self.ty(ty);
        self.assign(&format!("call {llvm} {helper}({llvm} {value})"))
    }

    fn clone_helper(&mut self, name: &str, ty: &Type) -> String {
        let llvm = self.ty(ty);
        let result = match ty {
            // One copy more shares the environment.
            Type::Fn(..) => {
                let env = self.assign(&format!("extractvalue {llvm} %v, 1"));
                self.line(&format!("call void @cobblr_env_retain(ptr {env})"));
                "%v".to_string()
            }
            Type::String => {
                let (text, len) = self.text_parts(ty, "%v");
                let slot = self.slot(ty);
                self.line(&format!("call void @cobblr_string_from(ptr {slot}, ptr {text}, i64 {len})"));
                self.assign(&format!("load {llvm}, ptr {slot}"))
            }
            // New memory of the same length, and a clone of each item.
            Type::Vec(item_ty) => {
                let item_ty = (**item_ty).clone();
                let member = self.layout.member(&item_ty);
                let size = self.layout.item_size(&item_ty);
                let from = self.assign(&format!("extractvalue {llvm} %v, 0"));
                let len = self.assign(&format!("extractvalue {llvm} %v, 1"));
                let slot = self.plain_slot(&llvm);
                self.zero(ty, &slot);
                self.line(&format!("call void @cobblr_vec_reserve(ptr {slot}, i64 {len}, i64 {size})"));
                let to = self.assign(&format!("load ptr, ptr {slot}"));
                if item_ty.is_value() {
                    self.count_loop(&len, &mut |this, i| {
                        let source = this.assign(&format!("getelementptr inbounds {member}, ptr {from}, i64 {i}"));
                        let item = this.assign(&format!("load {member}, ptr {source}"));
                        let copy = this.clone_value(&item_ty, &item);
                        let target = this.assign(&format!("getelementptr inbounds {member}, ptr {to}, i64 {i}"));
                        this.line(&format!("store {member} {copy}, ptr {target}"));
                    });
                }
                let len_address = self.assign(&format!("getelementptr inbounds {llvm}, ptr {slot}, i32 0, i32 1"));
                self.line(&format!("store i64 {len}, ptr {len_address}"));
                self.assign(&format!("load {llvm}, ptr {slot}"))
            }
            Type::Enum(named, _) => {
                let count = self.program.types.enums[named.id].variants.len();
                let tag = self.assign(&format!("extractvalue {llvm} %v, 0"));
                let cases: Vec<String> = (0..count).map(|v| format!("i64 {v}, label %v{v}")).collect();
                self.line(&format!("switch i64 {tag}, label %v0 [ {} ]", cases.join(" ")));
                let mut incoming = Vec::new();
                for v in 0..count {
                    self.start(&format!("v{v}"));
                    let values = self.variant_values(ty, "%v", v);
                    let types = self.variant_types(ty, v);
                    let cloned: Vec<String> = values
                        .iter()
                        .zip(&types)
                        .map(|(value, field_ty)| self.clone_value(field_ty, value))
                        .collect();
                    let built = self.build_variant(ty, v, &cloned);
                    incoming.push(format!("[ {built}, %{} ]", self.f.label));
                    self.jump("end");
                }
                self.start("end");
                self.assign(&format!("phi {llvm} {}", incoming.join(", ")))
            }
            _ => {
                let types = self.program.types.fields(ty);
                let cloned: Vec<String> = types
                    .iter()
                    .enumerate()
                    .map(|(i, field_ty)| {
                        let value = self.field(ty, "%v", i);
                        self.clone_value(field_ty, &value)
                    })
                    .collect();
                self.build(ty, &cloned)
            }
        };
        self.line(&format!("ret {llvm} {result}"));
        format!(
            "define internal {llvm} {name}({llvm} %v) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        )
    }

    // ---- Printing ----
    //
    // Values are written to `out`: stdout when it is `STDOUT`, or else the
    // address of a `String` being built.

    fn write_text(&mut self, text: &str, out: &str) {
        if text.is_empty() {
            return;
        }
        let constant = self.constant(text.as_bytes());
        self.line(&format!(
            "call void @cobblr_write_text(ptr {out}, ptr {constant}, i64 {})",
            text.len()
        ));
    }

    /// Write a value. Text inside a tuple, struct or enum is `quoted`.
    fn write_value(&mut self, ty: &Type, value: &str, out: &str, quoted: bool) {
        match ty {
            Type::Fn(..) | Type::Future(_) | Type::Task(_) => unreachable!("the type checker rejects showing a function or future"),
            Type::Int32 => {
                let value = self.assign(&format!("sext i32 {value} to i64"));
                self.line(&format!("call void @cobblr_write_int(ptr {out}, i64 {value})"));
            }
            Type::Int64 => self.line(&format!("call void @cobblr_write_int(ptr {out}, i64 {value})")),
            Type::Float32 => self.line(&format!("call void @cobblr_write_f32(ptr {out}, float {value})")),
            Type::Float64 => self.line(&format!("call void @cobblr_write_float(ptr {out}, double {value})")),
            Type::Bool => self.line(&format!(
                "call void @cobblr_write_bool(ptr {out}, i1 zeroext {value})"
            )),
            Type::Unit => self.write_text("()", out),
            Type::String | Type::BStr => {
                let (text, len) = self.text_parts(ty, value);
                let function = if quoted { "cobblr_write_quoted" } else { "cobblr_write_text" };
                self.line(&format!("call void @{function}(ptr {out}, ptr {text}, i64 {len})"));
            }
            Type::Char => self.line(&format!(
                "call void @cobblr_write_char(ptr {out}, i32 {value}, i1 zeroext {quoted})"
            )),
            Type::Tuple(_) | Type::Struct(..) | Type::Enum(..) | Type::Vec(_) | Type::Slice(..) => {
                let helper = self.helper("print", ty);
                let llvm = self.ty(ty);
                self.line(&format!("call void {helper}({llvm} {value}, ptr {out})"));
            }
            // In a tuple, struct or enum: what it points to.
            Type::Ref(inner, _) => {
                let value = if inner.is_value() {
                    let llvm = self.ty(inner);
                    self.assign(&format!("load {llvm}, ptr {value}"))
                } else {
                    String::new()
                };
                self.write_value(inner, &value, out, quoted);
            }
            // Never reached.
            Type::Never | Type::Error | Type::Param(_) => {}
        }
    }

    /// Prints like Rust's `{:?}`: `(1, true)`, `Point { x: 1, y: 2 }`,
    /// `Shape::Circle(1.5)`, and `Some(1)` for the built-in enums.
    fn print_helper(&mut self, name: &str, ty: &Type) -> String {
        // A copy of the reference, so that `self` stays free to change.
        let program: &'a Program = self.program;
        let types = &program.types;
        let out = "%out";
        match ty {
            Type::Vec(item_ty) | Type::Slice(item_ty, _) => {
                let item_ty = (**item_ty).clone();
                let llvm = self.ty(ty);
                let member = self.layout.member(&item_ty);
                self.write_text("[", out);
                let items = self.assign(&format!("extractvalue {llvm} %v, 0"));
                let len = self.assign(&format!("extractvalue {llvm} %v, 1"));
                self.count_loop(&len, &mut |this, i| {
                    let first = this.assign(&format!("icmp eq i64 {i}, 0"));
                    let id = this.fresh();
                    let (comma, item) = (format!("comma{id}"), format!("write{id}"));
                    this.branch(&first, &item, &comma);
                    this.start(&comma);
                    this.write_text(", ", out);
                    this.jump(&item);
                    this.start(&item);
                    let value = if item_ty.is_value() {
                        let address = this.assign(&format!("getelementptr inbounds {member}, ptr {items}, i64 {i}"));
                        this.assign(&format!("load {member}, ptr {address}"))
                    } else {
                        String::new()
                    };
                    this.write_value(&item_ty, &value, out, true);
                });
                self.write_text("]", out);
            }
            Type::Tuple(items) => {
                let items = items.clone();
                self.write_text("(", out);
                for (i, item_ty) in items.iter().enumerate() {
                    if i > 0 {
                        self.write_text(", ", out);
                    }
                    let field = self.field(ty, "%v", i);
                    self.write_value(item_ty, &field, out, true);
                }
                if items.len() == 1 {
                    self.write_text(",", out);
                }
                self.write_text(")", out);
            }
            Type::Struct(named, _) => {
                let def = types.structs[named.id].clone();
                self.write_text(&def.name, out);
                if !def.fields.is_empty() {
                    self.write_text(" { ", out);
                    // The field types for this struct's type arguments.
                    let field_types = types.fields(ty);
                    for (i, (field, field_ty)) in def.fields.iter().zip(&field_types).enumerate() {
                        if i > 0 {
                            self.write_text(", ", out);
                        }
                        self.write_text(&format!("{}: ", field.name), out);
                        let value = self.field(ty, "%v", i);
                        self.write_value(field_ty, &value, out, true);
                    }
                    self.write_text(" }", out);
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
                        self.write_text(&variant.name, out);
                    } else {
                        self.write_text(&format!("{}::{}", def.name, variant.name), out);
                    }
                    let fields = self.variant_types(ty, v);
                    if !fields.is_empty() {
                        let values = self.variant_values(ty, "%v", v);
                        self.write_text("(", out);
                        for (i, (field_ty, value)) in fields.iter().zip(&values).enumerate() {
                            if i > 0 {
                                self.write_text(", ", out);
                            }
                            self.write_value(field_ty, value, out, true);
                        }
                        self.write_text(")", out);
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
            "define internal void {name}({llvm} %v, ptr %out) {{\nentry:\n{}{}}}\n\n",
            self.f.allocas, self.f.body
        )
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
        let location = self.location(at);
        self.branch(condition, &format!("panic{id}"), &format!("ok{id}"));
        self.start(&format!("panic{id}"));
        self.line(&format!("call void @cobblr_panic(ptr {message}, {location})"));
        self.line("unreachable");
        self.start(&format!("ok{id}"));
    }

    /// The file, line and column of an expression, as the runtime's panicking
    /// functions take them last.
    fn location(&mut self, at: &Expr) -> String {
        let (name, line, column) = self.sources.locate(at.span.start);
        let name = name.to_string();
        let file = self.constant(&c_string(&name));
        format!("ptr {file}, i32 {line}, i32 {column}")
    }

    /// A stack slot of an LLVM type, for the compiler's own use.
    fn plain_slot(&mut self, llvm: &str) -> String {
        let slot = format!("%s{}", self.fresh());
        let _ = writeln!(self.f.allocas, "  {slot} = alloca {llvm}");
        slot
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
/// The layout of a closure's environment: the count of copies sharing it,
/// the function dropping what it owns, then a pointer to each place it
/// borrows, or the value of each it owns.
fn closure_env(c: &Closure) -> Type {
    let mut fields = vec![Type::Int64, Type::Ref(Box::new(Type::Unit), false)];
    fields.extend(c.captures.iter().map(|capture| match capture.mode {
        CaptureMode::Value => capture.place.ty.clone(),
        CaptureMode::Ref | CaptureMode::Mut => Type::Ref(Box::new(capture.place.ty.clone()), false),
    }));
    Type::Tuple(fields)
}

fn symbol(function: &Function) -> String {
    if function.external {
        let name = function.name.rsplit("::").next().unwrap_or(&function.name);
        return format!("@{}", name);
    }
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
