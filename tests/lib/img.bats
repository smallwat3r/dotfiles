#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  . "$BIN/../lib/img.sh"
}

@test "format_size: prints as numfmt does" {
  local size expected
  while read -r size expected; do
    assert_equal "$size $(format_size "$size")" "$size $expected"
  done <<'EOS'
0 0
1023 1023
1024 1.0K
1025 1.1K
10188 10K
10241 11K
1047552 1023K
1047553 1.0M
5000000 4.8M
1073741824 1.0G
EOS
}

@test "filesize: prints the size alone, or fails" {
  printf 12345 > 'a b'
  assert_equal "$(filesize 'a b')" 5
  run ! filesize missing
}
