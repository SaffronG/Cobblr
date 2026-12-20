# Planned changes

Work that is agreed on but not started. Remove an entry once it is done.

## Auto formatter: `cobblr fmt`

Rewrites Cobblr source in a consistent layout.

**Builds on:** the concrete syntax tree (`src/cst.rs`), which keeps every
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

## Full CST Check

Will check all blocks of code even after the initial error: a file with syntax
errors has its names and types checked too, and all the errors are reported
together.

**Already works:** the parser recovers, so every syntax error is reported. The
type checker also carries on after an error, and `Type::Error` is compatible
with every type.

**Missing:** any syntax error stops the type checker from running, in two
places.

- `Parse::into_ast` (`src/cst.rs`) returns either an AST or the errors.
- `compile` (`src/driver.rs`) stops if the main file or a module fails to
  parse.

**What it would take**

1. Lower trees with errors (`src/lower.rs`), which is most of the work. It
   panics where a part is missing, through `need`, `expect` and `two_exprs`.
   Add `Error` variants to the AST's expressions, types, patterns and bindings,
   and use them for missing parts and for literals the lexer rejected.
2. Give those variants `Type::Error` in the type checker, reporting nothing.
3. Return the AST and the errors together. The driver merges the syntax and
   type errors in source order, and never generates code if there are any.
4. Avoid errors that only follow from a syntax error:
   - Keep a declaration that has a name, however broken the rest is, so that
     its uses are not unknown names.
   - Keep what could be parsed of a module with syntax errors.
   - Do not report a missing return or a missing `main` that a syntax error
     may explain.

**Tests:** delete tokens from the `.cblr` files in the repository, and check
that nothing panics and that each file that no longer parses reports an error.
Add snapshots of files with both syntax and type errors.

**Not included:** move and borrow errors. Those passes need a typed program
without errors, so they would still run only once there are no others. Running
them on just the functions without errors would be a separate change.
