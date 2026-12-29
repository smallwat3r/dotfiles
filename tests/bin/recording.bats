#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  stub wf-recorder ':'
  stub notify-send ':'
  stub swaymsg <<'EOS'
case "$*" in
  *get_outputs) echo '[{"name": "HDMI-A-1", "focused": false}, {"name": "eDP-1", "focused": true}]' ;;
  *get_tree) echo '{"nodes": [{"pid": 1, "visible": true, "rect": {"x": 1, "y": 2, "width": 3, "height": 4}},
    {"pid": 2, "visible": false, "rect": {"x": 5, "y": 6, "width": 7, "height": 8}}]}' ;;
esac
EOS
}

@test "recording: records the focused output" {
  "$BIN/recording" full
  [[ $(calls wf-recorder) == "-o eDP-1 -f $HOME/Videos/Recordings/"*.mp4 ]]
}

@test "recording: records the region drawn" {
  stub slurp 'echo "10,20 30x40"'
  "$BIN/recording" region
  [[ $(calls wf-recorder) == '-g 10,20 30x40 -f '*.mp4 ]]
}

@test "recording: offers the windows in sight" {
  stub slurp cat
  "$BIN/recording" window
  [[ $(calls wf-recorder) == '-g 1,2 3x4 -f '*.mp4 ]]
}

@test "recording: records nothing when the selection is cancelled" {
  stub slurp 'exit 1'
  run -1 "$BIN/recording" region
  assert_equal "$(calls wf-recorder)" ''
}

@test "recording: tells whether it is running" {
  stub pgrep ':'
  run -0 "$BIN/recording" status
  assert_output REC
  stub pgrep 'exit 1'
  run -0 "$BIN/recording" status
  assert_output ''
}
