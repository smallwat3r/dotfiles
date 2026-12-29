#!/usr/bin/env bats

load ../helper

# Notes with a remote, pushed to by hand once, and a second clone of it
setup() {
  common_setup
  git init -q --bare origin.git
  git clone -q origin.git "$HOME/notes" 2> /dev/null
  echo one > "$HOME/notes/a.org"
  git -C "$HOME/notes" add . && git -C "$HOME/notes" commit -qm first
  git -C "$HOME/notes" push -q
  git clone -q origin.git other
}

subjects() { git --git-dir=origin.git log --format=%s; }

@test "notes-sync: commits and pushes, without the hooks" {
  mkdir hooks
  printf '#!/bin/sh\nexit 1\n' | tee hooks/pre-commit > hooks/pre-push
  chmod +x hooks/*
  git -C "$HOME/notes" config core.hooksPath "$PWD/hooks"
  echo two > "$HOME/notes/b.org"
  "$BIN/notes-sync"
  git -C other pull -q
  assert_equal "$(cat other/b.org)" two
  [[ $(subjects | head -n 1) == 20??-??-??T??:??:??Z ]]
}

@test "notes-sync: commits nothing when nothing changed" {
  "$BIN/notes-sync"
  assert_equal "$(subjects | wc -l)" 1
}

@test "notes-sync: brings in the changes of another machine" {
  echo two > other/b.org
  git -C other add . && git -C other commit -qm other && git -C other push -q
  echo three > "$HOME/notes/c.org"
  "$BIN/notes-sync"
  assert_equal "$(cat "$HOME/notes/b.org")" two
  assert_equal "$(git --git-dir=origin.git ls-tree --name-only HEAD)" $'a.org\nb.org\nc.org'
}

@test "notes-sync: keeps the notes on a conflict, out of the rebase" {
  echo theirs > other/a.org
  git -C other commit -qam theirs && git -C other push -q
  echo mine > "$HOME/notes/a.org"
  run -1 "$BIN/notes-sync"
  assert_output --partial 'notes-sync: pull failed, offline or conflict'
  assert_equal "$(cat "$HOME/notes/a.org")" mine
  assert_equal "$(git -C "$HOME/notes" status --porcelain --branch | head -n 1)" \
    '## main...origin/main [ahead 1, behind 1]'
}

@test "notes-sync: does nothing on a machine without the notes" {
  rm -rf "$HOME/notes"
  run -0 "$BIN/notes-sync"
  assert_output ''
  [ ! -e "$HOME/notes" ]
}

@test "notes-sync: fails without a repository" {
  rm -rf "$HOME/notes/.git"
  run -1 "$BIN/notes-sync"
  assert_output 'notes-sync: ~/notes is not a git repo'
}
