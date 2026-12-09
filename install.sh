#!/usr/bin/env bash
#
# install.sh — one-shot setup for a new machine. Detects the OS, installs
# every package through the per-OS wrapper (install_macos.sh or
# install_ubuntu.sh), sets up git-lfs, and stows the dotfiles into $HOME.
#
# The per-OS wrappers and .config/stow/stow.sh remain usable on their own
# when only one of the steps is wanted.

set -euo pipefail

DOTFILES_DIR=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
cd "$DOTFILES_DIR"

# 1. Packages, per OS.
case "$(uname -s)" in
    Darwin)
        ./install_macos.sh
        ;;
    Linux)
        if command -v apt-get >/dev/null 2>&1; then
            ./install_ubuntu.sh
        else
            echo "error: Linux without apt-get — only Ubuntu/Debian is supported." >&2
            exit 1
        fi
        ;;
    *)
        echo "error: unsupported OS: $(uname -s)" >&2
        exit 1
        ;;
esac

# 2. Git LFS — the repo versions large binaries with it (see .gitattributes).
echo
echo "Setting up git-lfs..."
git lfs install
git lfs pull

# 3. Symlink the dotfiles into $HOME.
echo
echo "Stowing dotfiles into $HOME..."
stow -v --target="$HOME" .

echo
echo "Done. Open a new shell (or re-login) so the rc files take effect."
