#!/usr/bin/env bash
#
# install_macos.sh — meta wrapper that sets up a macOS machine.
# Installs Homebrew if missing, then runs every brew category script.
# Counterpart: install_ubuntu.sh.
#
# Supported: macOS 27 (tested on 27.2). Older releases will probably work —
# Homebrew supports several versions back — but are untested.

set -euo pipefail

SUPPORTED_MACOS_MAJOR=27

if [[ "$(uname -s)" != "Darwin" ]]; then
    echo "This script is for macOS. On Ubuntu run ./install_ubuntu.sh instead." >&2
    exit 1
fi

macos_major=$(sw_vers -productVersion | cut -d. -f1)
if (( macos_major < SUPPORTED_MACOS_MAJOR )); then
    echo "warning: tested on macOS ${SUPPORTED_MACOS_MAJOR}.x; you are on $(sw_vers -productVersion). Continuing anyway." >&2
fi

DOTFILES_DIR=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)

if ! command -v brew >/dev/null 2>&1; then
    echo "Homebrew not found — installing it first..."
    bash "$DOTFILES_DIR/.config/brew/install_brew.sh"
fi

# brew.sh iterates over brew_*.sh in its own directory, so run it from there.
cd "$DOTFILES_DIR/.config/brew/scripts"
bash brew.sh

echo
echo "Packages installed. Next: run .config/stow/stow.sh to symlink the dotfiles."
