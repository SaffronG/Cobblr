# Cobblr

A multi-paradigm systems language

- Compiles to LLVM IR for performance
- Uses ownership and borrowing like Rust
- Supports functional programming constructs like Haskell
- Offers modern syntactic sugar and tooling like C#

“Safe like Rust, expressive like Haskell, familiar like C#”

## Design philosophy

These guide where Cobblr is going. The second and third are goals, not yet
fully supported.

1. **Major versions mark breaking changes.** Going from 1.x.x to 2.x.x may break
   existing programs. Minor and patch releases should not.
2. **Modular, down to the bare bones.** Pick the modules a program needs and
   leave out the rest, as far as running with none of them.
3. **Tools strong enough to build the kitchen sink.** The language and its
   tooling should let you build whatever you need yourself, even without most of
   the standard library. A minimal core is always there.

## Install

Download an installer for Windows or Linux, or the source code, from the
[latest release](https://github.com/SaffronG/Cobblr/releases/latest). Building programs needs
clang 15 or later. [INSTALL.md](INSTALL.md) has the details, limits and tradeoffs.

## Start a project

```sh
cobblr new hello            # hello/main.cblr and hello/config.toml
cobblr run hello/main.cblr
cobblr new gitignore        # a .gitignore in the current folder
```

`-t` sets what `cobblr build` writes: `exe` (the default, also called `bin`) for
an executable, or `llvm` for LLVM IR. It is kept as `type` in `config.toml`, which
must be beside the file being built. `lib` is not supported yet.

## Release

Set `version` in `Cargo.toml`, run `cargo build` to update `Cargo.lock`, commit
both, then push a matching tag:

```sh
git tag v1.0.0
git push origin v1.0.0
```
