#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  stub gtk-launch ':'
  stub my-command ':'
  mkdir -p "$HOME/.local/share/applications"
  touch "$HOME/.local/share/applications/org.test.App.desktop"
}

@test "launcher-bin: launches a desktop application by its file name" {
  picks org.test.App
  "$BIN/launcher-bin"
  wait_for test -s "$STUBS/gtk-launch.calls"
  assert_equal "$(calls gtk-launch)" org.test.App.desktop
}

@test "launcher-bin: runs a command, and lists it first the next time" {
  picks my-command
  "$BIN/launcher-bin"
  wait_for test -e "$STUBS/my-command.calls"
  rm "$STUBS/fzf.calls"
  picks
  "$BIN/launcher-bin"
  assert_equal "$(head -n 1 offered.1)" my-command
}
