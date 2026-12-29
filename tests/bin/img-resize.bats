#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  head -c 4096 /dev/zero > 'a b.png'
  stub magick <<'EOS'
if [ "$1" = identify ]; then
  [ "$(wc -c < "${!#}")" -eq 4096 ] && printf 800x600 || printf 400x300
else
  head -c 1024 /dev/zero > "${!#}"
fi
EOS
}

@test "img-resize: resizes the image in place" {
  run -0 "$BIN/img-resize" 'a b.png' 50%
  assert_output 'Resized: a b.png (800x600 -> 400x300)
Size: 4.0K -> 1.0K'
  assert_equal "$(calls magick | sed -n 2p)" 'a b.png -resize 50% a b.png'
}

@test "img-resize: fails without the image or the size" {
  run -1 "$BIN/img-resize" missing.png 50%
  assert_output 'File not found: missing.png'
  run -1 "$BIN/img-resize" 'a b.png'
  assert_output --partial 'Usage: img-resize'
}
