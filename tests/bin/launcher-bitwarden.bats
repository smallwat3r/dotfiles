#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  clipboard
  stub rbw <<'EOS'
case "$*" in
  unlocked) [ ! -e "$BATS_TEST_TMPDIR/locked" ] ;;
  unlock) ;;
  'list --fields name,user') printf 'nas\tpi\nweb\tme\nwifi\t\n' ;;
  'get --raw web me') echo '{"data": {"username": "me", "password": "pa  ss", "totp": "x"}, "notes": "two\nlines"}' ;;
  'get --raw wifi') echo '{"data": {"password": "only"}, "notes": null}' ;;
  'code web me') echo 123456 ;;
  *) exit 1 ;;
esac
EOS
}

launch() { "$BIN/launcher-bitwarden" 3>&-; }

@test "launcher-bitwarden: copies the field picked" {
  local field expected
  while IFS=: read -r field expected; do
    picks 'web (me)' "$field"
    launch
    assert_equal "$(cat "$BOARD")" "$(printf '%b' "$expected")"
    rm "$STUBS/fzf.calls"
  done <<< $'password:pa  ss\nusername:me\ntotp:123456\nnotes:two\\nlines'
}

@test "launcher-bitwarden: does not ask for the field when there is one" {
  picks '[note]  wifi'
  launch
  assert_equal "$(cat "$BOARD")" only
}

@test "launcher-bitwarden: lists what was used last first" {
  picks 'web (me)' password
  launch
  rm "$STUBS/fzf.calls"
  picks
  launch
  assert_equal "$(head -n 1 offered.1 | cut -f2)" '[login] web (me)'
}

@test "launcher-bitwarden: copies nothing when it is cancelled" {
  picks 'web (me)'
  launch
  [ ! -e "$BOARD" ]
}

@test "launcher-bitwarden: unlocks the vault first" {
  touch locked
  picks
  launch
  assert_equal "$(calls rbw | head -n 2)" $'unlocked\nunlock'
}
