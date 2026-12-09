#!/usr/bin/env bash
#
# Desktop apps — GUI applications: the Linux counterpart of brew_60_cask.sh.
# Unlike casks these come from three sources: apt, snap, and vendor .deb files.
# The .deb installs are listed as comments because they are one-time, versioned
# downloads; the apt/snap ones run directly.

sudo apt-get install -y emacs          # Emacs text editor (GUI build)
sudo apt-get install -y qbittorrent    # qBittorrent BitTorrent client
sudo apt-get install -y vlc            # VLC media player
sudo apt-get install -y torbrowser-launcher   # Tor Browser (downloads/updates the real bundle)

sudo snap install ghostty --classic    # Ghostty — GPU-accelerated terminal emulator
sudo snap install zen-browser          # Zen web browser

# Proton apps — proton-pass is installed manually from the vendor .deb
# (https://proton.me/pass/download), proton-mail via snap:
sudo snap install proton-mail

# Docker — on Linux use Docker Engine from Docker's apt repo, not Docker Desktop.
# Follow https://docs.docker.com/engine/install/ubuntu/ then:
#   sudo usermod -aG docker "$USER"

# Manual .deb installs (download, then `sudo apt-get install ./<file>.deb`):
# positron:  https://positron.posit.co/download.html     — data-science IDE
# zotero:    https://github.com/retorquere/zotero-deb    — research paper organizer (adds an apt repo)

# No Linux equivalent / not needed on Linux:
# arc        — macOS/Windows only (zen covers browsing)
# macfuse    — Linux has fuse3 built in
# rectangle  — window management is the desktop environment's job
# skim       — use Emacs pdf-tools (the config already selects it off-macOS), evince, or okular
