#!/usr/bin/env bats
# The part that watches the clipboard needs macOS

load ../helper

setup() {
  common_setup
  WATCH=$ROOT/macos/.local/bin/clipboard-watch
  STORE=$HOME/.cache/clipboard-history
}

@test "clipboard-watch: lists and prints the entries" {
  assert_equal "$("$WATCH" list)" ''
  printf 'first,\nin full' > "$STORE/17"
  printf '17\tfirst, in full\n' > "$STORE/index"
  assert_equal "$("$WATCH" list | "$WATCH" decode)" $'first,\nin full'
}

@test "clipboard-watch: keeps the entries to the user" {
  "$WATCH" list
  assert_equal "$(find "$STORE" -prune -perm 700)" "$STORE"
  rmdir "$STORE" && mkdir elsewhere && ln -s "$PWD/elsewhere" "$STORE"
  run -1 "$WATCH" list
  assert_output --partial 'is not a directory of ours'
}

@test "clipboard-watch: prints nothing but entries" {
  "$WATCH" list
  echo secret > "$HOME/.cache/other"
  local id
  for id in ../other index 99 ''; do
    run -1 "$WATCH" decode <<< "$id"
    assert_output "clipboard-watch: no entry for '$id'"
  done
}
