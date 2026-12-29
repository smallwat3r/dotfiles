# shellcheck shell=bash
# Shared helpers for the sway scripts
# Source this file: . "${HOME}/.local/lib/sway.sh"

# Pick a visible window with the pointer and print its geometry, as grim and
# wf-recorder take it
pick_window() {
  swaymsg -t get_tree \
    | jq -r '.. | select(.pid? and .visible?) | .rect | "\(.x),\(.y) \(.width)x\(.height)"' \
    | slurp
}
