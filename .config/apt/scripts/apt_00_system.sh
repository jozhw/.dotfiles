#!/usr/bin/env bash
#
# System — base-system packages. On macOS this bucket exists to replace the
# outdated BSD userland with GNU builds; Ubuntu already ships GNU coreutils,
# findutils, grep, sed, and a current OpenSSH, so most of brew_00_system.sh
# has no Linux counterpart.
#
# Add here: low-level libraries the base system needs and anything that on
# macOS lives in brew_00_system.sh.

# Already part of Ubuntu's base system (brew equivalents in parentheses):
#   coreutils (coreutils + the gsha256sum symlink), findutils, grep,
#   gnu-sed (brew_10), openssh-client (openssh), xz-utils (xz, brew_50)

sudo apt-get install -y moreutils      # Extra Unix tools such as `sponge`, `ts`, and `vidir`
sudo apt-get install -y screen         # Terminal multiplexer
sudo apt-get install -y libgmp-dev     # GNU multiple-precision arithmetic library (gmp)
sudo apt-get install -y pinentry-gnome3 # GNUPG passphrase reader (pinentry-mac on macOS)
sudo apt-get install -y build-essential # gcc/g++/make — assumed by several installs below
