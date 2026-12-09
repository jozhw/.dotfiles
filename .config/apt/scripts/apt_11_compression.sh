#!/usr/bin/env bash
#
# Compression — archivers and (de)compression utilities.
# Mirrors brew_11_compression.sh.

sudo apt-get install -y 7zip      # 7-Zip archiver (p7zip on macOS; `p7zip-full` before Ubuntu 24.04)
sudo apt-get install -y pigz      # Parallel gzip that uses all CPU cores
sudo apt-get install -y zopfli    # Slow but very strong gzip/zlib compressor (great for web assets)
