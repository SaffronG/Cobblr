# Cobblr

A multi-paradigm systems language

- Compiles to LLVM IR for performance
- Uses ownership and borrowing like Rust
- Supports functional programming constructs like Haskell
- Offers modern syntactic sugar and tooling like C#

“Safe like Rust, expressive like Haskell, familiar like C#”

## Install

Windows (PowerShell):

```powershell
irm https://github.com/SaffronG/Cobblr/releases/latest/download/install.ps1 | iex
```

Linux (x64) and macOS (Apple silicon):

```sh
curl -fsSL https://github.com/SaffronG/Cobblr/releases/latest/download/install.sh | sh
```

Cobblr needs [clang](https://releases.llvm.org/) to build programs. Set
`COBBLR_VERSION` to a tag such as `v1.0.0` to install that release.

## Release

Set `version` in `Cargo.toml`, run `cargo build` to update `Cargo.lock`, commit
both, then push a matching tag:

```sh
git tag v1.0.0
git push origin v1.0.0
```
