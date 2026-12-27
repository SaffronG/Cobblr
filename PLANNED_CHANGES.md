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
