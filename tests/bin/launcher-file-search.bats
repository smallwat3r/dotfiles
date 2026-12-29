#!/usr/bin/env bats

load ../helper

@test "launcher-file-search: opens the file picked in Emacs" {
  common_setup
  stub ec ':'
  stub rg 'printf "%s\n" .bashrc "notes/a b.org"'
  picks 'a b'
  "$BIN/launcher-file-search"
  wait_for test -s "$STUBS/ec.calls"
  assert_equal "$(calls ec)" "$HOME/notes/a b.org"
}
