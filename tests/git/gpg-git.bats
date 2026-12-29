#!/usr/bin/env bats
# gpg-git, which signs with the YubiKey when it is there

load ../helper

setup() {
  common_setup
  mkdir "$HOME/.gnupg-card"
  # card: the YubiKey is plugged in, card-key: its home has the key
  stub gpg <<'EOS'
cd "$BATS_TEST_TMPDIR"
case "$*" in
  *--card-status) [ -e card ] ;;
  *--list-secret-keys*) [ -e card-key ] ;;
  *--import) cat > imported; touch card-key ;;
  --export*) echo "public $2" ;;
  *) echo "signed in ${GNUPGHOME:-the default home}" ;;
esac
EOS
}

sign() { "$BIN/gpg-git" --status-fd=2 -bsau KEY; }

@test "gpg-git: signs with the key on disk without a card" {
  run -0 sign
  assert_output 'signed in the default home'
}

@test "gpg-git: signs with the card" {
  touch card card-key
  run -0 sign
  assert_output "signed in $HOME/.gnupg-card"
}

@test "gpg-git: gives the card its public key on the first use" {
  touch card
  run -0 sign
  assert_output "signed in $HOME/.gnupg-card"
  assert_equal "$(cat imported)" 'public KEY'
}

@test "gpg-git: does not look for the card to verify" {
  touch card card-key
  run -0 "$BIN/gpg-git" --verify sig
  assert_output 'signed in the default home'
  assert_equal "$(calls gpg)" '--verify sig'
}
