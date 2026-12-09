#!/usr/bin/env bash
#
# CTF & security — capture-the-flag, pentest, forensics, and reverse-engineering.
# Mirrors brew_50_ctf.sh. See https://github.com/ctfs/write-ups.

sudo apt-get install -y aircrack-ng    # Wi-Fi network security auditing suite
sudo apt-get install -y bfg            # Quickly strip large files/secrets from Git history
sudo apt-get install -y binutils       # GNU binary utilities (objdump, readelf, etc.)
sudo apt-get install -y binwalk        # Analyze and extract firmware images
sudo apt-get install -y cifer          # Automatic classical-cipher cracking tool
sudo apt-get install -y dns2tcp        # Tunnel TCP connections over DNS
sudo apt-get install -y fcrackzip      # Brute-force/dictionary ZIP password cracker
sudo apt-get install -y foremost       # Carve/recover files from disk images by header
sudo apt-get install -y hydra          # Parallelized network login (password) cracker
sudo apt-get install -y john           # John the Ripper password hash cracker
sudo apt-get install -y knockd         # Port-knocking client and server (knock)
sudo apt-get install -y netpbm         # Toolkit for manipulating graphic images
sudo apt-get install -y nmap           # Network discovery and port/security scanner
sudo apt-get install -y pngcheck       # Verify integrity of PNG files
sudo apt-get install -y socat          # Multipurpose socket relay (SOcket CAT)
sudo apt-get install -y sqlmap         # Automatic SQL-injection and DB takeover tool
sudo apt-get install -y tcpflow        # Reconstruct and record TCP session data
sudo apt-get install -y tcpreplay      # Replay captured network traffic
sudo apt-get install -y tcptrace       # Analyze tcpdump capture files
sudo apt-get install -y ucspi-tcp      # Command-line tools for building TCP client/server apps
# xz-utils ships with Ubuntu (xz in the brew script).

# No apt packages — install manually if needed:
# dex2jar:  https://github.com/pxb1988/dex2jar/releases (unzip into ~/.local)
# hashpump: upstream is abandoned; build from a fork or skip
