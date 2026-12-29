#!/usr/bin/env bats
# WebP with the real cwebp, the tools of the other formats are stubs

load ../helper

setup() {
  command -v cwebp > /dev/null || skip 'needs cwebp'
  common_setup
}

# A WebP that is hard to compress
# Usage: noise quality file
noise() {
  { printf 'P5\n200 200\n255\n'; head -c 40000 /dev/urandom; } > noise.pgm
  cwebp -quiet -q "$1" noise.pgm -o "$2"
}

@test "img-optimize: makes a WebP smaller" {
  noise 100 big.webp
  local before
  before=$(wc -c < big.webp)
  "$BIN/img-optimize" big.webp
  [ "$(wc -c < big.webp)" -lt "$before" ]
}

@test "img-optimize: keeps a WebP that would get bigger" {
  noise 5 small.webp
  cp small.webp before
  "$BIN/img-optimize" small.webp
  cmp small.webp before
}

@test "img-optimize: goes on after a file that fails, and leaves it alone" {
  echo junk > bad.webp
  noise 100 big.webp
  run -1 "$BIN/img-optimize" bad.webp big.webp
  assert_output --partial 'Could not optimize: bad.webp'
  assert_output --partial 'WebP: big.webp'
  assert_equal "$(cat bad.webp)" junk
  assert_equal "$(echo *.webp)" 'bad.webp big.webp'
}

@test "img-optimize: takes the size a PNG or a JPEG ends up with" {
  head -c 4000 /dev/zero | tee a.PNG > b.jpeg
  stub pngquant 'exit 99'
  stub optipng 'head -c 1000 /dev/zero > "${!#}"'
  stub jpegoptim 'head -c 3000 /dev/zero > "${!#}"'
  run -0 "$BIN/img-optimize" a.PNG b.jpeg
  assert_output 'PNG: a.PNG (4.0K -> 1000, 75% reduction)
JPEG: b.jpeg (4.0K -> 3.0K, 25% reduction)'
}
