# Changelog

What changed for people using Cobblr, newest first. Bugs found along the way
are described in [incidents](incidents/README.md).

## 1.1.0 - 2026-12-26

Everything since 1.0.0. Versions 1.0.1 and 1.0.2 were only used during
development and never released. Programs that worked with 1.0.0 need no changes.

### Added

- `cobblr new <name>` starts a project: a folder with a `main.cblr` that runs
  and a `config.toml`.
- `cobblr new <name> -t llvm` starts one that `cobblr build` turns into LLVM IR
  instead of an executable. `exe`, also called `bin`, is the default.
- `cobblr new gitignore` writes a `.gitignore` in the current folder.
- `cobblr build` reads `type` under `[build]` in a `config.toml` beside the
  source file. `--emit-llvm` still always writes LLVM IR.
- Errors are in color on a terminal. Set `NO_COLOR=1` to turn that off, or
  `CLICOLOR_FORCE=1` to keep it when the output goes elsewhere.
- Example programs in `examples`, starting with `tour.cblr`.

### Changed

- All syntax errors in a file are reported at once, not only the first, and
  type errors along with them. Where braces do not balance, only the syntax
  errors are.
- Syntax errors say what is missing and where, as in ``missing `;` ``, and
  common mistakes come with help, such as `=` for `==` in a condition.

### Fixed

- Types that contain themselves, such as `enum Tree { Node(Vec<Tree>), Leaf }`,
  overflowed the compiler's stack when printed, compared, passed or returned.
- A pattern such as `Circle(_)`, without its enum's name, crashed the compiler.
- A `match` on a value whose type held an error crashed the compiler.

### Known problems

- A generic type that contains itself with ever larger type arguments, such as
  `struct H<A> { a: A, h: H<(A, A)> }`, makes the compiler run out of memory.
- `None`, `Some`, `Ok` and `Err` cannot be the names of an enum's variants.

### Inside the compiler

- A hand-written parser that builds a concrete syntax tree, with every comment
  and space, replaces the LALRPOP grammar. A formatter and a language server
  can be built on it.
- The source is in folders by stage: `cst`, `ast`, `analysis`, `llvm`, `cli`.
