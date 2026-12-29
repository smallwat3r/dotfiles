#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  with_path "$BIN/sway-session" \
    /usr/lib/systemd/user-environment-generators/30-systemd-environment-d-generator \
    "$PWD/generator" > session
  stub sway 'echo "$1 $XDG_CURRENT_DESKTOP $GREETING"'
}

@test "sway-session: starts sway with the variables of environment.d" {
  printf '%s\n' '#!/bin/sh' "echo 'GREETING=a b=\$(c)'" 'echo junk' > generator
  chmod +x generator
  run -0 bash session --debug
  assert_output '--debug sway a b=$(c)'
}

@test "sway-session: starts sway without systemd" {
  GREETING=none run -0 bash session --debug
  assert_output '--debug sway none'
}
