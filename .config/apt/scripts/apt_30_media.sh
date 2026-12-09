#!/usr/bin/env bash
#
# Media — audio and video: download, conversion, tagging, and playback.
# Mirrors brew_30_media.sh.

sudo apt-get install -y yt-dlp    # Download video/audio from YouTube and 1000+ other sites
sudo apt-get install -y ffmpeg    # Convert and transcode virtually any audio/video format
sudo apt-get install -y flac      # Encode/decode FLAC audio (provides the `metaflac` tagger)
sudo apt-get install -y sox       # Command-line audio processing and playback (provides `play`)
