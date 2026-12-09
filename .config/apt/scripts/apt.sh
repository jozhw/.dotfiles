#!/usr/bin/env bash
#
# apt.sh — wrapper that installs every apt package in this directory.
#
# Linux (Ubuntu/Debian) mirror of .config/brew/scripts/brew.sh. Do NOT rename
# this file: it is the entry point. It updates apt, then sources each
# apt_*.sh script (in filename order) so their installs run in the current
# shell.
#
# Category scripts are named apt_<NN>_<category>.sh and use the same numbering
# as the brew scripts. Ranges in use:
#
#   00-09  system   — base-system packages macOS needed GNU replacements for
#   10-19  cli      — files, search, compression, shell, data pipelines
#   20-29  dev      — languages, LSPs, formatters, version control
#   30-39  media    — audio/video, graphics, documents, fonts
#   40-49  network  — web browsing and downloading
#   50-59  security — CTF / pentest / forensics tooling
#   60-69  apps     — GUI applications (apt/.deb/flatpak — the brew casks)
#   70-79  misc     — everything else (personal information management, etc.)
#
# To add a package, edit the matching apt_<NN>_<category>.sh file (see the
# header in each for what belongs there) — and add the same package to the
# matching brew script if it should also be installed on macOS.
#
# Unlike Homebrew, apt needs no bootstrap install: it ships with the OS.

# Update package lists and upgrade installed packages first.
sudo apt-get update
sudo apt-get upgrade -y

# Run every apt_<NN>_<category>.sh script in this directory, in filename order.
for script in apt_*.sh; do
    echo "Running $script..."
    # shellcheck source=/dev/null
    source "$script"
done

# Remove packages that are no longer needed and clear the download cache.
sudo apt-get autoremove -y
sudo apt-get clean
