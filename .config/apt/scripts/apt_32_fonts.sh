#!/usr/bin/env bash
#
# Fonts — mirrors brew_32_fonts.sh. There is no apt/cask equivalent of
# font-aporetic, so install the TTFs from the upstream repo into the user
# font directory. GUI Emacs (fontaine presets) expects these families.

aporetic_tmp=$(mktemp -d)
git clone --depth 1 https://github.com/protesilaos/aporetic "$aporetic_tmp"
mkdir -p "$HOME/.local/share/fonts/aporetic"
find "$aporetic_tmp" -name '*.ttf' -exec cp {} "$HOME/.local/share/fonts/aporetic/" \;
rm -rf "$aporetic_tmp"
fc-cache -f "$HOME/.local/share/fonts"
