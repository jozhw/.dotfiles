#!/usr/bin/env bash
#
# Files — file and text tooling: managing, searching, diffing, transforming.
# Mirrors brew_10_files.sh.

sudo apt-get install -y rename      # Perl-based batch/regex file renamer
sudo apt-get install -y tree        # Print directory contents as an indented tree
sudo apt-get install -y vbindiff    # Interactive visual binary (hex) diff
sudo apt-get install -y stow        # GNU Stow — symlink dotfiles into $HOME
sudo apt-get install -y ack         # grep-like search tool optimized for source code
# gnu-sed: Ubuntu's sed is already GNU sed.
