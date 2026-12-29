#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  POPUP=$ROOT/macos/.local/bin/launcher-popup
  stub aerospace-ctl 'echo 30'
  # Runs the command of the panel, which starts at bash
  stub kitten 'while [ "$1" != bash ]; do shift; done; exec "$@"'
}

@test "launcher-popup: runs the launcher in a panel below the bar" {
  run -0 "$POPUP" 200 echo 'a b' c
  assert_output 'a b c'
  run -0 calls kitten
  assert_output --partial '--lines=230px --margin-top=30 bash'
}

@test "launcher-popup: keeps the panel up when the launcher fails" {
  run -3 "$POPUP" 200 bash -c 'exit 3' <<< x
  assert_output --partial 'bash exited with status 3, press a key'
}

@test "launcher-popup: needs a height and a command" {
  run -1 "$POPUP" 200
  run -1 "$POPUP" 20x echo
  assert_equal "$(calls kitten)" ''
}
