#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  with_path "$BIN/power-profile-ctl" /etc/tuned/active_profile "$PWD/profile" > ctl
  stub tuned-adm '[ "$1" != active ] || echo "Current active profile: balanced"'
}

@test "power-profile-ctl: reads the profile without starting tuned-adm" {
  local profile expected
  while read -r profile expected; do
    echo "$profile" > profile
    run -0 bash ctl status
    assert_output "$expected"
  done <<< $'powersave ECO\nbalanced BAL\nthroughput-performance PERF\nmy-own my-own'
  assert_equal "$(calls tuned-adm)" ''
}

@test "power-profile-ctl: asks tuned-adm when there is no file" {
  run -0 bash ctl status
  assert_output BAL
}

@test "power-profile-ctl: cycles through the profiles" {
  local profile
  for profile in powersave balanced throughput-performance my-own; do
    echo "$profile" > profile
    bash ctl cycle
  done
  assert_equal "$(calls tuned-adm)" 'profile balanced
profile throughput-performance
profile powersave
profile powersave'
}
