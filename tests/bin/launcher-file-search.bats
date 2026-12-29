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

@test "launcher-file-search: leaves out the .git of every repository" {
  command -v rg > /dev/null || skip 'needs rg'
  common_setup
  mkdir -p "$HOME/code/repo/.git" "$HOME/code/worktree"
  touch "$HOME/code/repo/"{.git/HEAD,.gitignore,a.txt} "$HOME/code/worktree/.git"
  picks
  "$BIN/launcher-file-search"
  assert_equal "$(grep '^code/' offered.1 | sort)" $'code/repo/.gitignore\ncode/repo/a.txt'
}
