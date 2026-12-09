#!/usr/bin/env bash
#
# Shell — interactive-shell helpers and conveniences.
# Mirrors brew_12_shell.sh. Ubuntu's bash is current, so the optional
# modern-bash block from the brew script is unnecessary here.

sudo apt-get install -y rlwrap    # Add readline editing/history to any command-line program
# ssh-copy-id ships with openssh-client on Ubuntu.
