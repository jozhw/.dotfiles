#!/usr/bin/env bash
#
# Languages — compilers, runtimes, and per-language dev tooling.
# Mirrors brew_20_langs.sh. Like the brew script, this also runs a few
# non-apt installers (rustup, miniconda, npm) where apt has no package.

######################################################################################
### lua

# lua was in brew_20_langs.sh but is not installed on the mac; uncomment if needed.
#sudo apt-get install -y lua5.4    # Lua interpreter

######################################################################################
### r

sudo apt-get install -y r-base       # R statistical computing language
sudo apt-get install -y libgit2-dev  # Git library — lets tooling find the repo root from a subdir

######################################################################################
### latex

# No brew counterpart: macOS gets its TeX distribution outside brew, but on
# Ubuntu apt is the normal way. texlive-full is ~6 GB; the two-package line
# below covers most documents.
#sudo apt-get install -y texlive-full
sudo apt-get install -y texlive texlive-latex-extra   # TeX Live LaTeX distribution

# texlab (LaTeX LSP) has no apt package: grab the linux binary from
# https://github.com/latex-lsp/texlab/releases into ~/.local/bin, or
# `cargo install --locked texlab` after the rustup step below.

######################################################################################
### golang

sudo apt-get install -y golang-go    # Go compiler and toolchain

######################################################################################
### rust

# rustup installs the Rust compiler and cargo (same installer as on macOS).
curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh

# rust-analyzer: on Linux install it as a rustup component instead of a package.
rustup component add rust-analyzer   # Rust language server (LSP)

######################################################################################
### clang / c / c++

sudo apt-get install -y llvm clang   # LLVM/Clang compiler toolchain
sudo apt-get install -y clang-format # C/C++/etc. code formatter

######################################################################################
### markdown

# marksman (Markdown LSP) has no apt package: grab the linux binary from
# https://github.com/artempyanykh/marksman/releases into ~/.local/bin.

######################################################################################
### python

# miniconda has no apt package; use the official installer (lands in ~/miniconda3,
# which the Emacs conda config also looks for).
curl -fsSL https://repo.anaconda.com/miniconda/Miniconda3-latest-Linux-x86_64.sh -o /tmp/miniconda.sh
bash /tmp/miniconda.sh -b -p "$HOME/miniconda3"
rm /tmp/miniconda.sh
"$HOME/miniconda3/bin/conda" init "$(basename "$SHELL")"
conda deactivate
conda activate base
conda install conda-forge::pyright   # Python language server (LSP)
which pyright
sudo apt-get install -y black        # Python code formatter

# uv python package manager (no apt package; official installer)
curl -LsSf https://astral.sh/uv/install.sh | sh

######################################################################################
### misc frameworks

sudo apt-get install -y hugo   # Static site generator

######################################################################################
### typescript / javascript (installed via npm, same as on macOS)

npm install typescript-language-server typescript      # TypeScript LSP + compiler
npm install typescript-eslint-language-service -D      # ESLint integration for the TS server
npm install prettier                                   # Code formatter for JS/TS/etc.
npm i -g @astrojs/language-server                      # Astro language server (LSP)
npm install -g @mdx-js/language-server                 # MDX language server (LSP)
