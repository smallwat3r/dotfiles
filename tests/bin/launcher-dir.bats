#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  mkdir -p "$HOME"/{code,music,'a b'}
  stub fd 'printf "%s/\n" "a b" code music'
  stub gio ':'
}

@test "launcher-dir: opens the directory picked" {
  picks 'a b'
  "$BIN/launcher-dir"
  wait_for test -s "$STUBS/gio.calls"
  assert_equal "$(calls gio)" "open $HOME/a b"
}

@test "launcher-dir: lists the recent ones first, without those that are gone" {
  mkdir "$HOME/.cache"
  printf 'music\ngone\n' > "$HOME/.cache/launcher-dir-history"
  picks
  "$BIN/launcher-dir"
  assert_equal "$(cat offered.1)" $'music\na b\ncode'
}
