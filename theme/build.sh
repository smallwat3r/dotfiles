#!/bin/sh
# Generate per-app colour and font configs from theme/palette.
# shellcheck disable=SC2154  # assigned by the palette
set -eu
cd "$(dirname "$0")/.."
. ./theme/palette

vars() { grep -E '^[a-z_][a-z0-9_]*=' theme/palette; }
colours() { vars | grep -v '^font'; }
fonts() { vars | grep '^font'; }

# Sway: variables picked up by config.d/*.conf (included in order)
{
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  colours | while IFS='=' read -r k v; do echo "set \$$k #$v"; done
  fonts | while IFS='=' read -r k v; do echo "set \$$k $v"; done
} > home/.config/sway/config.d/00-theme.conf

# Foot: included from foot.ini
{
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  echo '[main]'
  echo "font=$font:size=$font_size_code, Symbols Nerd Font Mono:size=$font_size_code, Twemoji:size=$font_size_code"
  echo '[colors-dark]'
  echo "foreground=$term_fg"
  echo "background=$term_bg"
  echo "selection-foreground=$black"
  echo "selection-background=$face"
  vars | while IFS='=' read -r k v; do
    case $k in
      ansi[0-7]) echo "regular${k#ansi}=$v" ;;
      ansi*) echo "bright$(( ${k#ansi} - 8 ))=$v" ;;
    esac
  done
} > home/.config/foot/theme.ini

# Termux: copied to ~/.termux by make stow, its font is made by theme/termux-font
{
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  echo "foreground=#$term_fg"
  echo "background=#$term_bg"
  echo "cursor=#$term_fg"
  vars | while IFS='=' read -r k v; do
    case $k in
      ansi*) echo "color${k#ansi}=#$v" ;;
    esac
  done
} > termux/.termux/colors.properties

# Tmux: sourced from tmux.conf
{
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  echo "set -g pane-border-style 'fg=#$shadow'"
  echo "set -g pane-active-border-style 'fg=#$face'"
  echo '# Another colour over ssh and mosh, to tell a remote bar from a local one'
  echo "set -g status-style 'bg=#{?SSH_CONNECTION,#$burgundy,#$focus},fg=#{?SSH_CONNECTION,#$white,#$term_fg}'"
} > home/.config/tmux/theme.conf

# Zsh: THEME_* env vars for fzf and anything else shell-side
{
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  colours | while IFS='=' read -r k v; do
    echo "export THEME_$(echo "$k" | tr '[:lower:]' '[:upper:]')='#$v'"
  done
} > home/.zsh/tools/10-palette.zsh

# Waybar: GTK CSS colour definitions, imported from style.css
{
  echo '/* Generated from theme/palette by theme/build.sh - do not edit. */'
  colours | while IFS='=' read -r k v; do echo "@define-color $k #$v;"; done
} > home/.config/waybar/colors.css

# Waybar and GTK: font rules, imported from style.css / gtk.css
{
  echo '/* Generated from theme/palette by theme/build.sh - do not edit. */'
  echo "* { font-family: $font, monospace; font-size: ${font_size}pt; }"
} > home/.config/waybar/font.css
for d in gtk-3.0 gtk-4.0; do
  {
    echo '/* Generated from theme/palette by theme/build.sh - do not edit. */'
    echo "headerbar { font-family: \"$font\", monospace; }"
  } > "home/.config/$d/font.css"
done

# macOS points are logical pixels, where Linux font sizes assume 96 dpi:
# the same text is 4/3 as many points there
mac_pt() { awk -v s="$1" 'BEGIN { printf "%d", s * 4 / 3 + 0.5 }'; }
font_size_mac=$(mac_pt "$font_size")
font_size_code_mac=$(mac_pt "$font_size_code")

# Emacs: loaded by early-init.el when present
mkdir -p home/.config/theme
{
  echo ';; Generated from theme/palette by theme/build.sh - do not edit. -*- lexical-binding: t -*-'
  echo "(setq sw-font-family \"$font\""
  echo "      sw-font-size (if (eq system-type 'darwin) $font_size_code_mac $font_size_code))"
} > home/.config/theme/font.el

# kitty (macOS): included from kitty.conf
{
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  echo "font_family $font"
  echo "font_size $font_size_code_mac"
  echo "foreground #$term_fg"
  echo "background #$term_bg"
  echo "selection_foreground #$black"
  echo "selection_background #$face"
  vars | while IFS='=' read -r k v; do
    case $k in
      ansi*) echo "color${k#ansi} #$v" ;;
    esac
  done
} > macos/.config/kitty/theme.conf

# SketchyBar (macOS): sourced by sketchybarrc and its plugins, colours as
# 0xAARRGGBB, and by the borders' bordersrc
{
  echo '# shellcheck shell=bash disable=SC2034'
  echo '# Generated from theme/palette by theme/build.sh - do not edit.'
  colours | while IFS='=' read -r k v; do
    echo "COLOR_$(echo "$k" | tr '[:lower:]' '[:upper:]')=0xff$v"
  done
  echo "FONT='$font'"
  echo "FONT_SIZE=$font_size_mac"
} > macos/.config/sketchybar/theme.sh

# Mako, swaylock and the launcher profiles: render the whole config from a
# template, substituting {{name}} with the bare hex value.
# {{font_size_code_mac}} holds the macOS size.
subst() {
  sed "$({ vars; echo "font_size_code_mac=$font_size_code_mac"; } |
    sed 's|^\(.*\)=\(.*\)$|s/{{\1}}/\2/g|')" "$1"
}

render() {
  { echo "# Generated from theme/$(basename "$1") by theme/build.sh - edit that file instead."
    subst "$1"
  } > "$2"
  if grep -q '{{' "$2"; then
    echo "self-check failed: unresolved placeholder in $2" >&2
    exit 1
  fi
}
render theme/mako.conf.in home/.config/mako/config
render theme/swaylock.conf.in home/.config/swaylock/config
render theme/foot-launcher.ini.in home/.config/foot/launcher.ini
render theme/kitty-launcher.conf.in macos/.config/kitty/launcher.conf

# Slack: theme string to paste into Preferences -> Themes (no config file exists)
# Order: column bg, menu hover, active item, active item text,
#        hover item, text, active presence, mention badge
echo "#$face,#$shadow,#$navy,#$white,#$shadow,#$black,#$ansi2,#$urgent" \
  > theme/slack.txt

# Apply live: sway's exec_always lines restart mako, waybar and the foot
# launcher server. Open foot windows and emacs keep the old font until relaunched.
if [ -n "${SWAYSOCK:-}" ]; then
  swaymsg reload >/dev/null && echo 'sway reloaded'
fi

# macOS: the bar and the borders take the new colours at once, kitty
# rereads its config on SIGUSR1. Run bordersrc only to update a running
# borders, it would stay in the foreground otherwise.
if [ "$(uname)" = Darwin ]; then
  if pgrep -x sketchybar >/dev/null; then
    sketchybar --reload && echo 'sketchybar reloaded'
  fi
  if pgrep -x borders >/dev/null; then
    macos/.config/borders/bordersrc && echo 'borders updated'
  fi
  pkill -USR1 -x kitty || true
fi
