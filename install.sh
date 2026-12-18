#!/bin/sh
# Installs Cobblr on Linux or macOS:
#
#     curl -fsSL https://github.com/SaffronG/Cobblr/releases/latest/download/install.sh | sh
#
# COBBLR_VERSION     the release to install, such as v1.0.0 (default: the latest)
# COBBLR_INSTALL_DIR where to put it (default: ~/.local/bin)
set -eu

main() {
    case "$(uname -s)-$(uname -m)" in
        Linux-x86_64) asset=cobblr-linux-x64 ;;
        Linux-aarch64 | Linux-arm64) asset=cobblr-linux-arm64 ;;
        Darwin-*) asset=cobblr-macos-universal ;;
        *)
            echo "error: there is no Cobblr release for $(uname -s) $(uname -m)" >&2
            echo "Build it from source: cargo install --locked --git https://github.com/SaffronG/Cobblr" >&2
            exit 1
            ;;
    esac

    releases=https://github.com/SaffronG/Cobblr/releases
    if [ -n "${COBBLR_VERSION:-}" ]; then
        url=$releases/download/$COBBLR_VERSION/$asset
    else
        url=$releases/latest/download/$asset
    fi
    dir=${COBBLR_INSTALL_DIR:-$HOME/.local/bin}

    echo "Downloading $url"
    mkdir -p "$dir"
    # Downloaded beside the old version, which stays if this fails.
    trap 'rm -f "$dir/cobblr.new"' EXIT
    curl -fSL --progress-bar "$url" -o "$dir/cobblr.new"
    chmod +x "$dir/cobblr.new"
    mv "$dir/cobblr.new" "$dir/cobblr"
    echo "Installed $dir/cobblr"

    case ":$PATH:" in
        *":$dir:"*) ;;
        *) echo "Add it to your PATH: export PATH=\"$dir:\$PATH\"" ;;
    esac
    if ! command -v clang >/dev/null 2>&1; then
        echo "Cobblr needs clang 15 or later to build programs. Install it with your package manager,"
        echo "or with xcode-select --install on macOS."
    fi
}

# Called last, so that a partial download of this script does nothing.
main
