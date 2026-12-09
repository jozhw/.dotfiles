#!/usr/bin/env bash
#
# Graphics — still images and documents (PDF/PostScript).
# Mirrors brew_31_graphics.sh.

sudo apt-get install -y ghostscript   # PostScript and PDF interpreter/converter (gs)
sudo apt-get install -y imagemagick   # Convert, resize, and edit images from the command line

# poppler plus the build deps Emacs pdf-tools needs to compile epdfinfo
# (the brew script installs poppler/automake/pkg-config for the same reason).
sudo apt-get install -y poppler-utils libpoppler-glib-dev libpoppler-private-dev \
    libpng-dev zlib1g-dev automake pkg-config
