#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  export ID=7
  stub swaymsg <<'EOS'
[ "$*" = '-t get_tree' ] || exit 0
echo '{"nodes": [{"id": 1, "pid": 1, "app_id": "a", "name": "one"}, {"id": "'"$ID"'", "pid": 2, "app_id": "b", "name": "two"}]}'
EOS
}

@test "launcher-window: focuses the window picked" {
  picks 'b: two'
  "$BIN/launcher-window"
  assert_equal "$(calls swaymsg | tail -n 1)" '[con_id=7] focus'
}

@test "launcher-window: passes nothing but a number to sway" {
  ID='7] kill; [con_id=1'
  picks 'b: two'
  run -1 "$BIN/launcher-window"
  assert_equal "$(calls swaymsg)" '-t get_tree'
}
