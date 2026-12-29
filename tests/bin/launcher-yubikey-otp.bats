#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  clipboard
}

@test "launcher-yubikey-otp: copies the code of the account picked" {
  stub ykman <<'EOS'
case "$*" in
  'oath accounts list') printf 'GitHub:me\nAWS:me\n' ;;
  'oath accounts code -s AWS:me') echo 123456 ;;
  *) exit 1 ;;
esac
EOS
  picks AWS
  "$BIN/launcher-yubikey-otp" 3>&-
  assert_equal "$(cat "$BOARD")" 123456
}

@test "launcher-yubikey-otp: says when there is no key" {
  stub ykman 'exit 1'
  run -1 "$BIN/launcher-yubikey-otp"
  assert_output 'No YubiKey detected'
}
