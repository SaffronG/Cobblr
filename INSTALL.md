# Install Cobblr

Choose one:

| | Download from the [latest release](https://github.com/SaffronG/Cobblr/releases/latest) |
|---|---|
| **Windows** 10 or later, x64 | `cobblr-windows-x64-setup.exe` |
| **macOS** 11 or later, Apple silicon or Intel | `cobblr-macos-universal.pkg` |
| **Debian, Ubuntu**, x64 or arm64 | `cobblr-linux-x64.deb`, `cobblr-linux-arm64.deb` |
| **Source code** | `Source code (zip)` or `(tar.gz)`; build it with `cargo build --release` |

The installers contain only the compiler, one file of a few MB with the standard
library inside. Or install from a terminal, on any Linux distribution too:

```powershell
irm https://github.com/SaffronG/Cobblr/releases/latest/download/install.ps1 | iex
```

```sh
curl -fsSL https://github.com/SaffronG/Cobblr/releases/latest/download/install.sh | sh
```

## Required: clang 15 or later

`cobblr check` needs nothing else. `cobblr build` and `cobblr run` use clang to
turn LLVM IR into a program, and clang needs the system's linker and C library:

| | What to install | Done by the installer |
|---|---|---|
| Windows | LLVM, and the Visual Studio C++ Build Tools (several GB) | Offered on its last page |
| macOS | `xcode-select --install` | No |
| Debian, Ubuntu | `clang` | Yes, by the `.deb` |
| Fedora, Arch | `clang` | No |

Ubuntu 22.04 and Debian 12 come with clang 14, which is too old. Install
`clang-15` or later there: Cobblr finds it by that name. To use another clang,
set `COBBLR_CLANG` to its path. Building Cobblr from source needs a stable Rust.

## Bottlenecks

- **clang is the largest download by far**, and the Build Tools on Windows are
  larger still. Cobblr itself is small.
- **clang takes most of the build time.** Every build optimizes the whole program
  and compiles the C runtime again; nothing is cached.
- **LLVM IR is not stable between LLVM versions.** Each new one can break Cobblr
  until it is adapted. Versions 15 to 22 are tested on every push.

## Tradeoffs

- **clang is not bundled.** Bundling would make installing a single step, but
  turn a few MB into hundreds, and Windows and macOS would still need their
  linker and system libraries from Microsoft and Apple.
- **The installers are not signed**, because certificates cost money. Windows
  SmartScreen warns (More info, Run anyway), and macOS blocks the first try
  (System Settings, Privacy & Security, Open Anyway). `SHA256SUMS` lists the
  checksums. The terminal commands avoid both warnings.
- **The Linux binary is static**, so it runs on any distribution. The programs
  it builds use the system's C library, so they may not run on an older system.
- **No cross-compiling**: programs are built for the machine Cobblr runs on.
- **The Intel half of the macOS build is compiled but not tested.**
- **Windows on ARM** has no build of its own.
