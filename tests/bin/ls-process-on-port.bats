#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  stub lsof 'exit 1'
}

@test "ls-process-on-port: refuses what is not a port" {
  local port
  for port in 0 65536 http '1 2' '' 'a[$(touch ran)]'; do
    run -1 "$BIN/ls-process-on-port" "$port"
    assert_output 'Error: port must be an integer between 1 and 65535.'
  done
  [ ! -e ran ]
}

@test "ls-process-on-port: says when nothing listens" {
  run -0 "$BIN/ls-process-on-port" 8080
  assert_output 'No process listening on port 8080'
  assert_equal "$(calls lsof)" '-nP -iTCP:8080 -sTCP:LISTEN'
}
