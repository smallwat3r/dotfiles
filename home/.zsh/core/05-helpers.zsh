# Shared helper functions for zsh configuration
#
# Common utilities used throughout the zsh config. Loaded early (05-)
# so all other config files can use these helpers.

# Command existence check
# Usage: has git && git status
# Usage: has git fzf jq && echo "all installed"
has() {
  local cmd
  for cmd in "$@"; do
    (( $+commands[$cmd] )) || return 1
  done
}

# Operating system checks
is_macos() { [[ $OSTYPE == darwin* ]] }
is_linux() { [[ $OSTYPE == linux* ]] }

# Clipboard operations
# Usage: echo "text" | clip
clip() {
  if has wl-copy; then
    wl-copy
  elif has pbcopy; then
    pbcopy
  elif has xclip; then
    xclip -selection clipboard
  else
    cat
    echo 'No clipboard tool found, printed to stdout.' >&2
    return 1
  fi
}
