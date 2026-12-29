#!/usr/bin/env bats
# The hooks that new clones get

load ../helper

# In two parts, or the hook would block any commit of this file
MARKER=NO"COMMIT"

setup() {
  common_setup
  git init -q repo
  cd repo || return
  echo a > f
  git add f
  git commit -qm base
  git config core.hooksPath "$ROOT/home/.config/git/templates/hooks"
}

@test "pre-commit: blocks a line with the marker" {
  echo "debug() # $MARKER" >> f
  run -1 git commit -am change
  assert_output --partial "found '$MARKER'"
}

@test "pre-commit: blocks a new file named after the marker" {
  echo x > "$MARKER.txt"
  git add .
  run -1 git commit -m change
}

@test "pre-commit: allows removing the marker" {
  echo "$MARKER" >> f
  git commit -qan --no-verify -m marker
  git checkout -q HEAD~1 -- f
  run -0 git commit -m change
}

@test "post-commit: copies the short hash" {
  export WAYLAND_DISPLAY=wayland-1
  stub wl-copy 'cat > "$BATS_TEST_TMPDIR/board"'
  echo b > f
  git commit -qam change
  assert_equal "$(cat "$BATS_TEST_TMPDIR/board")" "$(git log -1 --format=%h)"
}

@test "post-commit: prints the hash without a clipboard" {
  echo b > f
  run -0 git commit -qam change
  assert_output "$(git log -1 --format=%h)"
}
