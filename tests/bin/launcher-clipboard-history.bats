#!/usr/bin/env bats

load ../helper

@test "launcher-clipboard-history: copies the whole entry back" {
  common_setup
  clipboard
  stub cliphist <<'EOS'
case $1 in
  list) printf '2\tsecond\n1\tfirst…\n' ;;
  decode) [ "$(cat)" = $'1\tfirst…' ] && printf 'first,\nin full' ;;
esac
EOS
  picks first
  "$BIN/launcher-clipboard-history"
  assert_equal "$(cat "$BOARD")" $'first,\nin full'
}
