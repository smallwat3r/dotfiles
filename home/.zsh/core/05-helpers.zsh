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

# Clipboard operations
# Usage: echo "text" | clip
clip() {
  if has wl-copy; then
    wl-copy
  elif has pbcopy; then
    pbcopy
  elif has xclip; then
    xclip -selection clipboard
  elif [[ $(uname -r) == *PRoot* && -w /dev/tty ]]; then
    # Termux on Android, the terminal sets the clipboard itself (OSC 52)
    printf '\e]52;c;%s\a' "$(base64 -w0)" > /dev/tty
  else
    cat
    echo 'No clipboard tool found, printed to stdout.' >&2
    return 1
  fi
}
