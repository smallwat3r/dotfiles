#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  clipboard
  stub notify-send ':'
  stub satty ':'
  stub grim 'printf image'
}

@test "screenshot: saves and copies the image, then opens it" {
  OSTYPE=linux-gnu "$BIN/screenshot" full
  local file
  file=$(echo "$HOME/Pictures/Screenshots/"*.png)
  assert_equal "$(cat "$file")" image
  assert_equal "$(cat "$BOARD")" image
  assert_equal "$(calls satty)" "--filename $file --output-filename $file"
}

@test "screenshot: takes the region drawn" {
  stub slurp 'echo "10,20 30x40"'
  "$BIN/screenshot" region
  assert_equal "$(calls grim)" '-g 10,20 30x40 -'
}

@test "screenshot: takes nothing when the selection is cancelled" {
  stub slurp 'exit 1'
  run -1 "$BIN/screenshot" region
  assert_equal "$(calls grim)" ''
}
