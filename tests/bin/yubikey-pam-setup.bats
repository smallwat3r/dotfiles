#!/usr/bin/env bats
# Losing the key file or breaking a PAM file locks the owner out

load ../helper

setup() {
  common_setup
  mkdir pam.d
  with_path "$BIN/yubikey-pam-setup" /etc/pam.d "$PWD/pam.d" > setup
  KEYS=$HOME/.config/Yubico/u2f_keys
  stub lsusb ':'
  stub ykman ':'
  stub hostname 'echo laptop'
  stub pamu2fcfg '[ "${1:-}" = -n ] || printf me; printf ":new,key"'
}

# Usage: register [answer]
register() { bash setup <<< "${1:-}"; }

@test "yubikey-pam-setup: writes, adds to and replaces the keys" {
  register
  assert_equal "$(cat "$KEYS")" me:new,key
  assert_equal "$(stat -c %a "$KEYS")" 600
  register a
  assert_equal "$(cat "$KEYS")" me:new,key:new,key
  register o
  assert_equal "$(cat "$KEYS")" me:new,key
}

@test "yubikey-pam-setup: keeps the keys on a failure or another answer" {
  mkdir -p "${KEYS%/*}" && printf me:old,key > "$KEYS"
  run -1 register x
  stub pamu2fcfg 'exit 1'
  run -1 register o
  run -1 register a
  assert_equal "$(cat "$KEYS")" me:old,key
}

@test "yubikey-pam-setup: does not add to an empty file" {
  mkdir -p "${KEYS%/*}" && : > "$KEYS"
  register a
  assert_equal "$(cat "$KEYS")" me:new,key
}

@test "yubikey-pam-setup: needs a key plugged in" {
  stub lsusb 'exit 1'
  run -1 register
  assert_output --partial 'No YubiKey detected'
  [ ! -e "$KEYS" ]
}

@test "yubikey-pam-setup: puts the line right before the password stack" {
  printf '%s\n' '#%PAM-1.0' 'auth required pam_env.so' 'auth substack system-auth' \
    'account include system-auth' > pam.d/sudo
  printf '%s\n' '# Debian' '@include common-auth' '@include common-account' > pam.d/lightdm
  register > out
  # Run the commands it prints, as a user would
  stub sudo '"$@"'
  sed -n 's/\x1b\[[0-9;]*m//g; s/^ *\(sudo sed -i.*\)/\1/p' out > commands
  assert_equal "$(wc -l < commands)" 2
  bash commands
  local line='auth       sufficient   pam_u2f.so cue origin=pam://laptop appid=pam://laptop'
  assert_equal "$(cat pam.d/sudo)" "#%PAM-1.0
auth required pam_env.so
$line
auth substack system-auth
account include system-auth"
  assert_equal "$(cat pam.d/lightdm)" "# Debian
$line
@include common-auth
@include common-account"
}

@test "yubikey-pam-setup: skips a file that is done, or that it cannot read" {
  echo 'auth sufficient pam_u2f.so cue' > pam.d/sudo
  echo 'auth required pam_unix.so' > pam.d/login
  run -0 register
  assert_output --partial 'pam.d/sudo already uses pam_u2f, skipping.'
  assert_output --partial 'No password stack line found in'
  assert_output --partial 'Nothing left to configure.'
  refute_output --partial 'sudo sed -i'
}
