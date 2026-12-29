#!/usr/bin/env bats
# With the real cwebp and gif2webp

load ../helper

GIF=R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7
PNG=iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==

setup() {
  command -v cwebp > /dev/null && command -v gif2webp > /dev/null ||
    skip 'needs cwebp and gif2webp'
  common_setup
  base64 -d <<< "$PNG" > good.png
}

assert_webp() { assert_equal "$(head -c 12 "$1" | tail -c 4)" WEBP; }

@test "img-to-webp: converts PNG and GIF" {
  base64 -d <<< "$GIF" > 'b c.GIF'
  run -0 "$BIN/img-to-webp" good.png 'b c.GIF'
  assert_webp good.webp
  assert_webp 'b c.webp'
}

@test "img-to-webp: goes on after a file that fails, and says so" {
  echo junk > bad.png
  run -1 "$BIN/img-to-webp" bad.png missing.png notes.txt good.png
  assert_output --partial 'Could not convert: bad.png'
  assert_output --partial 'File not found: missing.png'
  assert_webp good.webp
}
