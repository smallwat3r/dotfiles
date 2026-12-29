#!/usr/bin/env bats

load ../helper

@test "sway-move-ws: moves each window of the focused container, then follows" {
  common_setup
  stub swaymsg <<'EOS'
[ "$*" != '-t get_tree' ] || echo '{"focused": false, "nodes": [
  {"id": 1, "focused": false, "pid": 10},
  {"id": 2, "focused": true, "nodes": [
    {"id": 3, "focused": false, "pid": 11}, {"id": 4, "focused": false, "pid": 12}]}]}'
EOS
  "$BIN/sway-move-ws" 5
  assert_equal "$(calls swaymsg)" '-t get_tree
[con_id=3] move container to workspace number 5
[con_id=4] move container to workspace number 5
workspace number 5'
}
