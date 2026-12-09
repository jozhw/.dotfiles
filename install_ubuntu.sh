#!/usr/bin/env bash
#
# install_ubuntu.sh — meta wrapper that sets up an Ubuntu machine.
# Runs every apt category script. Counterpart: install_macos.sh.
#
# Supported: Ubuntu 24.04 LTS or newer. The package names in the apt scripts
# assume at least 24.04 (e.g. `7zip` replaced `p7zip-full` there).

set -euo pipefail

SUPPORTED_UBUNTU_MIN=24.04

if ! command -v apt-get >/dev/null 2>&1; then
    echo "apt-get not found — this script is for Ubuntu/Debian." >&2
    echo "On macOS run ./install_macos.sh instead." >&2
    exit 1
fi

if command -v lsb_release >/dev/null 2>&1; then
    ubuntu_version=$(lsb_release -rs)
    if [[ "$(printf '%s\n' "$SUPPORTED_UBUNTU_MIN" "$ubuntu_version" | sort -V | head -1)" != "$SUPPORTED_UBUNTU_MIN" ]]; then
        echo "warning: supported on Ubuntu ${SUPPORTED_UBUNTU_MIN}+; you are on ${ubuntu_version}. Some package names may differ." >&2
    fi
fi

DOTFILES_DIR=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)

# apt.sh iterates over apt_*.sh in its own directory, so run it from there.
cd "$DOTFILES_DIR/.config/apt/scripts"
bash apt.sh

echo
echo "Packages installed. Next: run .config/stow/stow.sh to symlink the dotfiles."
