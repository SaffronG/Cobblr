# Changelog

What changed for people using Cobblr, newest first. Bugs found along the way
are described in [incidents](incidents/README.md).

## 1.1.0 - 2026-12-26

### New

- `cobblr new <name>` starts a project with a runnable `main.cblr` and a `config.toml`. Add `-t llvm` for a project that builds to LLVM IR.
- `cobblr new gitignore` writes a `.gitignore`.
- `config.toml` sets what `cobblr build` produces.
- Colored errors in the terminal, which `NO_COLOR=1` turns off.
- Example programs in `examples/`.

### Better errors

- All syntax errors are reported at once, along with type errors. One test file went from 1 reported error to 5.
- Messages say what's missing and where, such as ``missing `;` ``, with help for common mistakes.

### Fixed compiler crashes

- Types that contain themselves, such as `Tree` holding a `Vec<Tree>`.
- Patterns such as `Circle(_)` without the enum's name.
- `match` on a value whose type contains an error.

### Known problems

- Types that grow inside themselves run out of memory.
- `None`, `Some`, `Ok` and `Err` can't be variant names.
