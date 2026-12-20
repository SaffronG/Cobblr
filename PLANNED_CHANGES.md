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
