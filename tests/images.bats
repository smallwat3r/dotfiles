#!/usr/bin/env bats
# img-to-webp and img-optimize, with the real cwebp and gif2webp

load helper

GIF=R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7
PNG=iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==

setup_file() {
  command -v cwebp >/dev/null && command -v gif2webp >/dev/null || skip 'needs cwebp and gif2webp'
}

is_webp() { [ "$(head -c 12 "$1" | tail -c 4)" = WEBP ]; }

# Usage: noise quality file
noise() {
  { printf 'P5\n200 200\n255\n'; head -c 40000 /dev/urandom; } > noise.pgm
  cwebp -quiet -q "$1" noise.pgm -o "$2"
}

@test "img-to-webp: converts PNG and GIF" {
  base64 -d <<< "$PNG" > a.png
  base64 -d <<< "$GIF" > 'b c.GIF'
  run -0 "$BIN/img-to-webp" a.png 'b c.GIF'
  is_webp a.webp
  is_webp 'b c.webp'
}

@test "img-to-webp: goes on after a file that fails, and says so" {
  base64 -d <<< "$PNG" > good.png
  echo junk > bad.png
  run -1 "$BIN/img-to-webp" bad.png missing.png good.png
  [[ $output == *'Could not convert: bad.png'* ]]
  is_webp good.webp
}

@test "img-optimize: makes a WebP smaller" {
  noise 100 big.webp
  local before
  before=$(stat -c %s big.webp)
  run -0 "$BIN/img-optimize" big.webp
  [ "$(stat -c %s big.webp)" -lt "$before" ]
}

@test "img-optimize: keeps a WebP that would get bigger" {
  noise 5 small.webp
  cp small.webp before
  run -0 "$BIN/img-optimize" small.webp
  cmp small.webp before
}

@test "img-optimize: goes on after a file that fails, and leaves it alone" {
  echo junk > bad.webp
  noise 100 big.webp
  run -1 "$BIN/img-optimize" bad.webp big.webp
  [[ $output == *'Could not optimize: bad.webp'*'WebP: big.webp'* ]]
  [ "$(cat bad.webp)" = junk ]
  [ ! -e bad.webp.tmp.webp ]
}
