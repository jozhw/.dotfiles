#!/usr/bin/env bash
#
# PIM — personal information management, and other odds and ends.
# Mirrors brew_70_pim.sh.

sudo apt-get install -y ledger    # Double-entry, plain-text accounting from the command line

# Search backend for Emacs' xeft (see the xeft block in Emacs.org). The dev
# package provides the headers xeft's dynamic module compiles against; the
# compile also needs a C++ compiler and make (build-essential, apt_00).
sudo apt-get install -y libxapian-dev    # C++ search engine library (xapian)
