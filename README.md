# Cobblr

A multi-paradigm systems language

- Compiles to LLVM IR for performance
- Uses ownership and borrowing like Rust
- Supports functional programming constructs like Haskell
- Offers modern syntactic sugar and tooling like C#

“Safe like Rust, expressive like Haskell, familiar like C#”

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
