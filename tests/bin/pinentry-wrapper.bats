#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  local name
  # Without input, pinentry-emacs only checks that Emacs is listening
  stub pinentry-emacs 'if [ "$*" ]; then echo "emacs $*"; else [ -e listening ]; fi'
  for name in gnome3 gtk-2 qt curses; do
    stub "pinentry-$name" "echo \"$name \$* \$INSIDE_EMACS\""
  done
  export TMPDIR=$PWD
}

# The socket Emacs leaves behind, listening or not
emacs_socket() {
  mkdir "emacs$(id -u)"
  python3 -c 'import socket, sys; socket.socket(socket.AF_UNIX).bind(sys.argv[1])' \
    "emacs$(id -u)/pinentry"
}

@test "pinentry-wrapper: asks in a window, or else in the terminal" {
  run -0 "$BIN/pinentry-wrapper" --x
  assert_output 'curses --x '
  WAYLAND_DISPLAY=wayland-1 run -0 "$BIN/pinentry-wrapper" --x
  assert_output 'gnome3 --x '
  DISPLAY=:0 run -0 "$BIN/pinentry-wrapper" --x
  assert_output 'gnome3 --x '
}

@test "pinentry-wrapper: asks in the Emacs that listens" {
  emacs_socket
  touch listening
  INSIDE_EMACS=30.1,magit run -0 "$BIN/pinentry-wrapper" --x
  assert_output 'emacs --x'
}

@test "pinentry-wrapper: leaves out an Emacs that is gone" {
  INSIDE_EMACS=30.1,magit run -0 "$BIN/pinentry-wrapper" --x
  assert_output 'curses --x '
  emacs_socket
  INSIDE_EMACS=30.1,magit run -0 "$BIN/pinentry-wrapper" --x
  assert_output 'curses --x '
}

@test "pinentry-wrapper: leaves out Emacs from its terminals" {
  emacs_socket
  touch listening
  local terminal
  for terminal in 30.1,eat vterm 30.1,term:0.96; do
    INSIDE_EMACS=$terminal run -0 "$BIN/pinentry-wrapper" --x
    assert_output 'curses --x '
  done
}
