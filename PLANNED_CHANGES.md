# Planned changes

Work that is agreed on but not started. Remove an entry once it is done.

## Auto formatter: `cobblr fmt`

Rewrites Cobblr source in a consistent layout.

**Builds on:** the concrete syntax tree (`src/cst/mod.rs`), which keeps every
comment and space. The AST cannot be used, since it has neither.

**Commands**

- `cobblr fmt <file>` formats a file in place.
- `cobblr fmt --check <file>` changes nothing, and exits with 1 if the file
  is not formatted. For CI.

**It must**

- Change only layout: the formatted file has the same AST as the original.
- Keep every comment, next to the code it was written beside.
- Be stable: formatting a formatted file changes nothing.
- Leave a file with syntax errors as it is, and report the errors.

**Tests:** check the first three for every `.cblr` file in the repository, and
add snapshots of the layout.

**To decide**

- One fixed style, as `gofmt` has, or a configurable one. Fixed is suggested.
- The style itself: line width, when lists go on several lines, trailing
  commas, and how many blank lines are kept.

## Types that grow inside themselves use up all memory

A generic type that contains itself with larger type arguments makes the
compiler run out of memory, which can take the whole computer's with it:

```
enum G<A> { Node(Vec<G<(A, A)>>), Leaf(A) }
struct H<A> { a: A, h: H<(A, A)> }
```

`H` does so once it is declared. `G` does when a value is printed, which
`cobblr check` hits too, or only dropped, which `cobblr run` hits. Declaring
`G` without using it works.

**Cause:** `G<int>` contains `G<(int, int)>`, which contains a larger one, and
so on. `check_not_recursive` (`src/analysis/type_checker.rs`) and
`Types::any_part` (`src/analysis/typed.rs`) stop at a type they have seen, but
here each is new. Codegen likewise needs a drop function for each.

**It must:** report an error at the declaration, before anything looks through
the type's fields, and not look through them afterwards. Only arguments that
grow are wrong: `G<B, A>` inside `G<A, B>` differs too, but ends, and works
today. Growth through other types counts, as when `G<A>` contains `K<A>` and
`K<A>` contains `G<(A, A)>`.

A limit on depth, as `MAX_DEPTH` in `src/analysis/mono.rs`, is not enough:
`(A, A)` doubles each time, so 32 levels are already 2^32 types.

**Tests:** in `tests/check`, both types above, one that grows by `Vec<A>`, and
two that grow through each other; in `tests/run`, `G<B, A>` inside `G<A, B>`.
Limit memory while working on this, with `ulimit -v 1500000` for example.

## `None`, `Some`, `Ok` and `Err` cannot be variant names

An enum cannot have a variant named `None`, and `Enum::None` cannot refer to
one. `Some`, `Ok` and `Err` fail the same way. This should compile:

```
enum Choice { Some(i32), None }

fn main() {
    let c = Choice::None;
    match c {
        Choice::Some(x) => print("{}", x),
        Choice::None => print("none"),
    }
}
```

Today it reports `` expected a variant, found `None` ``,
`` expected a name, found the keyword `None` ``, and the same for `Some`. The
skipped `Some` also leaves `(i32)` behind, which gives a second error,
`` expected a variant, found `(` ``.

**Cause:** the lexer makes these four words keywords (`src/cst/tokens.rs`), so that
a bare `None` or `Some(x)` means the `Option` or `Result` variant. The parser
accepts only an `Identifier` as a variant name in an enum
(`enumeration` in `src/cst/parser.rs`), and after `::` in a path (`name`).

**It must**

- Accept the four keywords as a variant name in an enum declaration, and as
  the name after `::` in expressions, patterns and `use` paths. A helper next
  to `name`, used only in those places, keeps them keywords everywhere else.
- Lower them as names: `src/ast/lower.rs` looks for an `Identifier` token.
- Keep a bare `None`, `Some(x)`, `Ok(x)` and `Err(x)` meaning `Option` and
  `Result`, even when an enum in scope has a variant of that name. Only
  `Enum::None` means the enum's.
- Check that the type checker's special cases for these names
  (`src/analysis/type_checker.rs`, which compares variant names with `"Some"` and
  `"None"`) apply only to the bare forms, never to `Enum::Some`.

**Tests:** in `tests/run`, the example above, plus a `Result`-like enum with
`Ok` and `Err` that is built, matched and printed, with `Option` and `Result`
used beside it. In `tests/check`, a bare `None` where an enum with a `None`
variant is expected, which must report a type mismatch that names
`Option`.

## Error handling: `std::error`

`Option`, `Result` and `?` are built in, but there is little to use them with:
no methods such as `unwrap` or `map_err`, no `panic`, no `Error` trait, and
every error from `std` is a `String`.

In this order, since later steps use earlier ones:

1. **Matching through a reference.** `match` on a reference gives references to
   the fields. Today this is E0231, "cannot move out of a reference", so a
   method taking `&self` cannot read an error that holds a `String`:

   ```
   enum Error { Io(String) }

   impl Error {
       fn message(&self) -> String {
           match self { Error::Io(why) => "io: " ++ why }
       }
   }
   ```

2. **Methods on `Option` and `Result`.** `map`, `map_err`, `ok_or`,
   `unwrap_or`, `is_some`, `is_none`, `is_ok` and `is_err`, written in
   `src/std/prelude.cblr` and called as `Vec::map` is. A generic `map_err`
   written as a plain function already works.
3. **`panic(message)`**, then `unwrap` and `expect`, which use it. Only checks
   made at run time, such as overflow, can panic now.
4. **`std::error`**, with an `Error` trait, and an `io::Error` enum in place of
   the `String` that `std::io` returns, so that a program can tell a missing
   file from one it may not read.
5. **Conversion in `?`**, from the error it is given to the one the function
   returns. Today the two must be the same (`infer_try` in
   `src/analysis/type_checker.rs`).

**Releases:** changing the errors of `std::io` breaks programs that use them as a
`String`, so that part of step 4 waits for 2.0.0, by the design philosophy in
`README.md`. The rest can come in a 1.x release if it breaks no program, such as
one with a `panic` function of its own.

**It must**

- Keep a `match` on a reference to `Copy` fields working as it does now.
- Report a borrow through such a `match` that outlives the value.
- Treat `panic` as never returning, so that it fits where any type is expected.

**Tests:** in `tests/run`, the example above, each method, a `panic_` test each
for `panic`, `unwrap` and `expect`, and `?` between two error types. In
`tests/check`, a borrow that outlives its value, and `?` where there is no
conversion.

**To decide**

- How a conversion is declared. A trait such as `From` needs two things that
  Cobblr does not have: traits with type parameters, as `trait From<T>` is a
  syntax error, and calling a trait's function that has no `self` on a type, as
  `A::make(3)` is E0222. A smaller first step is suggested: `?` wraps the error
  when exactly one variant of the function's error enum holds only that type.
  Until then, `map_err(...)?` does the same by hand.
- Whether `main` may return a `Result`, which is E0208 now.

## Testing: `cobblr test` and `std::testing`

A way to write tests in Cobblr and run them with one command. It needs no
macros: what a macro would give, finding the tests and quoting the source of a
failed check, the compiler can do itself, as it does for `println`. Go and Zig
test this way. `src/std/testing.cblr` is empty so far.

In this order:

1. **`#test` and `cobblr test <file>`.** `#test` marks a function with no
   parameters that returns `()` or a `Result`. The lexer treats any `#` but
   `#derive` as a comment (`derive_or_comment` in `src/cst/tokens.rs`), so
   `#test` is new there. `cobblr test` builds the file with a `main` of its own
   that runs each marked function and reports which passed.
2. **Each test in a process of its own**, so that a panic fails one test, not
   the run. A panic already exits with 101. This also gives "this test should
   panic" without unwinding.
3. **`assert(cond)` and `assert_eq(got, want)`**, built in as `println` is. On
   failure they panic with the place, the text of the expression, and for
   `assert_eq` both values. A generic `check_eq<T: PartialEq>` that compares and
   prints its values already works as a plain function; only the source text
   needs the compiler.
4. **`std::testing`**: a value given to each test that wants it, with `log`,
   `fail` and `skip`, and a test that runs one closure over a `Vec` of cases.
5. **`async fn` tests**, run under an async `main`.

**It must**

- Leave `cobblr run` and `cobblr build` unchanged: `#test` functions are left
  out of a normal build.
- Report a `#test` function with parameters, or one that returns something
  else, as an error at the function.
- Show a failed test's output and why it failed, and hide a passed test's
  output.
- Exit with 0 only when every test passed.

**Tests:** a new `tests/test` folder of files to run with `cobblr test`, each
with its expected report: tests that pass, fail an `assert`, fail an
`assert_eq`, panic, return `Err`, skip, and are async. In `tests/check`, a
`#test` function with a parameter.

**Releases:** all of this adds to the language, so it can come in a 1.x
release. A program with a function named `assert` of its own must keep
working, as one named `print` does (`tests/run/own_print.cblr`).

**To decide**

- Whether checks are written `assert(...)` or `assert!(...)`. If macros may
  come later with `name!(...)`, choosing now keeps a 2.0.0 from breaking every
  test. Plain calls are suggested, kept as built-ins even if macros come.
- Where tests live: in the file they test, as in Rust and Zig, or in files of
  their own, as in Go. In the same file is suggested, since private items can
  then be tested.
- Whether to run tests in parallel, and how to pick some by name.
- Whether `panic` from `std::error`, above, comes first, so that `assert` and
  `fail` can be written with it.

## Networking: `std::net`

Internet addresses, and TCP and UDP sockets. The structs are in
`src/std/net.cblr`, but programs cannot use them yet: their fields are private,
nothing makes one, and `use std::net` does not find the module.

Do the addresses first, since they need nothing from C.

1. **Addresses.** Constructors such as `Ipv4Addr::new`, and parsing that
   returns a `Result` with `AddrParseError`. Then add `net` to `STD` in
   `src/cli/driver.rs`, so that programs can use the module.
2. **Sockets.** C functions in `runtime/cobblr_rt.c` to listen, accept,
   connect, send, receive and close, and the methods that call them.

**It must**

- Check the range of every number, such as 0 to 65535 for a port: there are no
  unsigned types, so each is an `int` that could hold anything.
- Close each socket. Nothing does so yet when its owner goes away.

**Tests:** in `tests/run`, addresses that are made, parsed, compared and
printed, text that is not an address, and numbers just outside each range. For
sockets, a listener and a stream in one program that send to each other.

**To decide**

- Whether `Ipv4Addr` keeps both `addr` and `q1` to `q4`, which could disagree.
  Only `addr`, with a method for the four parts, is suggested.
- What type of error the sockets return. `std::io` returns a `String`, which a
  program can only tell apart by its text. Settle `std::error`, above, first.

## Library projects: `cobblr new <name> -t lib`

A library written in Cobblr that other Cobblr projects import as source. Today
`-t lib` reports that it is not supported yet (`src/cli/project.rs`).

Do these three together: a library that cannot be imported is of little use.

1. **Project format.** `cobblr new mylib -t lib` writes `lib.cblr`, with a
   `pub fn add`, and `config.toml` with `type = "lib"`. No `main.cblr`.
2. **Checking without `main`.** `cobblr check lib.cblr` must accept a file with
   no `main`, which is E0207 now (`src/analysis/type_checker.rs`). Copying generic
   functions starts from `main` (`src/analysis/mono.rs`), so a library stops before it.
   `cobblr build` and `cobblr run` on a library fail, and suggest
   `cobblr check`.
3. **Importing.** In the `config.toml` of the project using it:

   ```toml
   [dependencies]
   mylib = { path = "../mylib" }
   ```

   Its `lib.cblr` is loaded as a public module named `mylib`, much as
   `std_module` in `src/cli/driver.rs` loads the standard library. Only its `pub`
   names can be used.

**It must**

- Report a dependency that is missing, is not a library, or has the name of a
  module of the project or of `std`.
- Point errors in a library at the library's own files.
- Report a library that has dependencies of its own as not supported yet. Two
  libraries may use the same third one, which must then be loaded only once, or
  its types would not match.

**Tests:** in `tests/new.rs`, a new library that passes `check`, fails `build`,
and is used by a second project, including a generic function. Also a use of a
private name, and each of the errors above.

## Compiled libraries

Building a library to a `.a` or `.so` file, for programs in other languages to
call. Much harder than source libraries, and worth doing only once Cobblr must
be called from another language.

**Needs**

- Exported functions: `src/llvm/codegen.rs` makes every one `internal`.
- Symbol names that stay the same between builds.
- A way to pass `String`, `Vec` and other owned values that C can use.
- Starting the runtime without `main`.

**To decide:** what to do with generic functions, which have no code until
their types are known.

## Update alert and `cobblr upgrade`

Tell the user when a newer release is out, and install it when they ask.

**Tutorial, with diagrams, the code and the CI step:**
<https://claude.ai/artifact/WStmHuVg8bdH5fg8x2oe2B> (private to its owner unless
shared)

**It must**

- Never make a command wait for the network: show what the last check found,
  and renew it in the background once a day.
- Print nothing when stderr is not a terminal, or when `CI` or
  `COBBLR_NO_UPDATE_CHECK` is set. Describe the check and how to turn it off in
  `README.md`.
- Check a download against `SHA256SUMS` before replacing anything.
- Leave copies installed by the `.deb` or by cargo alone, and print the command
  that updates them.

**Tests:** the order of versions, with `1.0.2-unstable` before `1.0.2`. In
`release.yml`, on Linux and Windows, a build marked 0.9.0 that upgrades itself
to the latest release. The code was tried on Linux only: replacing the running
`cobblr.exe` on Windows has not been.

**Timing:** 1.0.0 has no check, so its users must install the first release with
this by hand. The sooner it is released, the fewer they are.

## Choosing modules, and building without the standard library

The second and third design philosophies in `README.md`: a program includes only
the modules it needs, down to none, and can build what it lacks itself. Today
every program is parsed and checked with all of `std`, and linked with all of the
runtime.

**Needs**

- `extern` functions outside `std`, which are E0254 now. This matters most:
  without it, a program cannot replace what it leaves out, or use a C library.
- A setting in `config.toml` for the modules to include. `std_module` in
  `src/cli/driver.rs` adds all of them now.
- A minimal core that is always there. The prelude calls `std::text`, so that
  must be part of it, or the prelude must not need it.
- A build without the normal runtime, for programs that bring their own.

**It must**

- Include everything when `config.toml` does not say, so that programs that work
  now still do.
- Say which module is left out when a program uses it, and how to include it.

**Tests:** in `tests/new.rs`, a project with one module, one with none, one that
uses a module it left out, and one that calls a C function of its own.

**To decide**

- What the minimal core holds.
- How a project names its C files and libraries, for clang to link.
- Whether calling an `extern` function must be marked as unsafe, since the
  compiler cannot check what C does.

## Bare-metal programs: a small operating system

**Priority:** very low. Do everything above first.

A kernel that boots and prints, with its logic in Cobblr, to be expanded from
there. An existing bootloader, such as Limine or GRUB, starts it.

A program with only integer arithmetic already compiles for bare-metal x86-64,
from `--emit-llvm` and clang's `--target=x86_64-unknown-none-elf`. It needs only
`cobblr_set_args` and `cobblr_exit` from the runtime. Nothing has been booted.

**Needs**

- A runtime without an operating system: a cut-down `runtime/cobblr_rt.c` with
  its own `cobblr_alloc`, `cobblr_free`, `cobblr_panic` and text output.
- A small C and assembly file for ports, interrupts and memory.
- A way to call it, and a build without the normal runtime: see "Choosing
  modules", above. Until then, a `std::kernel` module could declare the
  `extern` functions.
- Raw memory access. There are no raw pointers or volatile reads and writes, so
  C functions such as `peek` and `poke` stand in at first.
- `u8`, `u16`, `u32` and fixed-size arrays, for tables that hardware reads.
  `std::net` would use these too.

**Steps**

1. Boot in QEMU and print a line over the serial port.
2. Add an allocator, so that `String` and `Vec` work.
3. Handle interrupts and the keyboard, in C to begin with.
4. Write a small shell in Cobblr.
5. Add paging, then tasks, then a file system.

**Tests:** boot in QEMU with no display, and compare what is written to the
serial port.
