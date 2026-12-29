#!/usr/bin/env bats

load ../helper

# A window of 800x600 on an output of 1920x1080 with a bar of 20
setup() {
  common_setup
  export TITLE_BAR=0
  stub swaymsg <<'EOS'
case "$*" in
  *get_tree) echo '{"focused": false, "nodes": [{"focused": true,
    "rect": {"width": 800, "height": 600}, "deco_rect": {"height": '$TITLE_BAR'}}]}' ;;
  *get_workspaces) echo '[{"focused": false, "rect": {"width": 1, "height": 1}},
    {"focused": true, "rect": {"width": 1920, "height": 1060}}]' ;;
  *) echo "$*" ;;
esac
EOS
}

@test "sway-corner: stays within the workspace, below the bar" {
  local corner position
  while read -r corner position; do
    run -0 "$BIN/sway-corner" "$corner"
    assert_output "move position $position"
  done <<< $'1 0 0\n2 0 460\n3 1120 0\n4 1120 460'
}

@test "sway-corner: counts the title bar of the window" {
  TITLE_BAR=25 run -0 "$BIN/sway-corner" 4
  assert_output 'move position 1120 435'
}

@test "sway-corner: refuses another corner" {
  run -1 "$BIN/sway-corner" 5
  assert_output 'Usage: sway-corner [1-4]'
}
