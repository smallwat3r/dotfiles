# shellcheck shell=bash
# Shared by the tests of zsh, on top of the common helper

load ../helper

zsh_setup() {
  command -v zsh > /dev/null || skip 'needs zsh'
  common_setup
  ln -s "$ROOT"/home/.zsh{env,rc} "$HOME"
  mkdir -p "$HOME/.config" "$HOME/.cache/zsh"
  ln -s "$ROOT/home/.config/git" "$HOME/.config/git"
  # A completion dump of today, or compinit asks about directories others can
  # write to, which the machines of CI have
  : > "$HOME/.cache/zsh/.zcompdump"
}

# Run code in an interactive zsh with the whole config. It has no terminal, so
# that nothing in it can wait for the user.
# Usage: in_zsh code [args...]
in_zsh() { setsid -w zsh -i -c "$1" zsh "${@:2}" < /dev/null; }
