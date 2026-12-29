#!/usr/bin/env bats
# The key file of yubikey-pam-setup, losing it locks its owner out of the key

load helper

# Usage: register [answer]
register() {
  stub lsusb <<< ':'
  stub ykman <<< ':'
  stub pamu2fcfg <<'EOS'
[ ! -e fail ] || exit 1
[ "${1:-}" = -n ] || printf me
printf ':new,key'
EOS
  "$BIN/yubikey-pam-setup" <<< "${1:-}"
}

keys() { cat "$HOME/.config/Yubico/u2f_keys"; }

@test "yubikey-pam-setup: writes, adds to and replaces the keys" {
  register
  [ "$(keys)" = me:new,key ]
  [ "$(stat -c %a "$HOME/.config/Yubico/u2f_keys")" = 600 ]
  register a
  [ "$(keys)" = me:new,key:new,key ]
  register o
  [ "$(keys)" = me:new,key ]
}

@test "yubikey-pam-setup: a failure keeps the keys" {
  mkdir -p "$HOME/.config/Yubico" && printf me:old,key > "$HOME/.config/Yubico/u2f_keys"
  touch fail
  run ! register o
  run ! register a
  [ "$(keys)" = me:old,key ]
}

@test "yubikey-pam-setup: an empty file is not one to add to" {
  mkdir -p "$HOME/.config/Yubico" && : > "$HOME/.config/Yubico/u2f_keys"
  register a
  [ "$(keys)" = me:new,key ]
}
