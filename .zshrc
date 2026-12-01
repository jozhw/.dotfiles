# Defer to .rc
if [ -f ~/.rc ]; then
  source ~/.rc
fi

# bun completions
[ -s "/Users/johnz.wu/.bun/_bun" ] && source "/Users/johnz.wu/.bun/_bun"

# bun
export BUN_INSTALL="$HOME/.bun"
export PATH="$BUN_INSTALL/bin:$PATH"
