#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  mkdir "$HOME/.config"
  stub mbsync ':'
  stub notmuch ':'
}

@test "email-sync: gets the emails, then indexes them, with either config" {
  local config
  for config in .config/isyncrc .mbsyncrc; do
    touch "$HOME/$config"
    "$BIN/email-sync"
    rm "$HOME/$config"
  done
  assert_equal "$(calls mbsync)" $'-a\n-a'
  assert_equal "$(calls notmuch)" $'new\nnew'
}

@test "email-sync: does nothing without a config" {
  run -0 "$BIN/email-sync"
  assert_output ''
  assert_equal "$(calls mbsync)$(calls notmuch)" ''
}

@test "email-sync: indexes nothing when mbsync fails" {
  touch "$HOME/.mbsyncrc"
  stub mbsync 'exit 1'
  run -1 "$BIN/email-sync"
  assert_equal "$(calls notmuch)" ''
}
