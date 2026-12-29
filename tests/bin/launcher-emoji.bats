#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  clipboard
  export XDG_DATA_HOME=$HOME/data
  mkdir -p "$XDG_DATA_HOME/emoji"
  printf '%s\n' '😀;x;grinning face' '*️⃣;x;keycap: *' > "$XDG_DATA_HOME/emoji/list.txt"
}

@test "launcher-emoji: copies the emoji alone" {
  picks '😀 grinning face'
  "$BIN/launcher-emoji"
  assert_equal "$(cat "$BOARD")" 😀
}

@test "launcher-emoji: lists the recent ones first" {
  picks 'keycap'
  "$BIN/launcher-emoji"
  rm "$STUBS/fzf.calls"
  picks
  "$BIN/launcher-emoji"
  assert_equal "$(cat offered.1)" $'*️⃣ keycap: *\n😀 grinning face'
}
