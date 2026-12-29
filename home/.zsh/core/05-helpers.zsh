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
  if [[ (-n $SSH_CONNECTION || $OSTYPE == linux-android* || $(uname -r) == *PRoot*) &&
        -w /dev/tty ]]; then
    # Over SSH, and in Termux on Android, the terminal sets the clipboard
    # itself (OSC 52). First, as the tools below may be installed there but
    # have no display, or not the one in front of the user.
    # Termux takes 8192 characters, "52;c;" included, and prints the rest.
    local data="$(base64 | tr -d '\n')"  # macOS has no -w0
    if (( $#data > 8187 )); then
      echo 'Too long for the clipboard of Termux, 6 KB at most.' >&2
      return 1
    fi
    printf '\e]52;c;%s\a' "$data" > /dev/tty
  elif has wl-copy; then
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
