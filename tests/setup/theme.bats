#!/usr/bin/env bats

load ../helper

# A copy, as it writes in the repository
setup() {
  common_setup
  mkdir repo
  cp -r "$ROOT"/{home,macos,termux,theme} repo
}

@test "theme: is up to date with the palette" {
  repo/theme/build.sh
  local directory
  for directory in home macos termux theme; do
    diff -r "$ROOT/$directory" "repo/$directory"
  done
}

@test "theme: takes a colour and a font everywhere they are used" {
  sed -i "s/^term_bg=.*/term_bg=123456/; s/^font=.*/font='Some Font'/" repo/theme/palette
  repo/theme/build.sh
  cd repo
  grep -x 'background=123456' home/.config/foot/theme.ini
  grep -x 'set $term_bg #123456' home/.config/sway/config.d/00-theme.conf
  grep -x "export THEME_TERM_BG='#123456'" home/.zsh/tools/10-palette.zsh
  grep -x '@define-color term_bg #123456;' home/.config/waybar/colors.css
  grep -x 'background #123456' macos/.config/kitty/theme.conf
  grep -x 'COLOR_TERM_BG=0xff123456' macos/.config/sketchybar/theme.sh
  grep -x 'background=#123456' termux/.termux/colors.properties
  grep 'Some Font' home/.config/mako/config
}

@test "theme: fails on a name the palette does not have" {
  echo 'color=#{{missing}}' >> repo/theme/mako.conf.in
  run -1 repo/theme/build.sh
  assert_output 'self-check failed: unresolved placeholder in home/.config/mako/config'
}
