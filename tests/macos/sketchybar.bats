#!/usr/bin/env bats
# The plugins of the bar

load ../helper

setup() {
  common_setup
  export CONFIG_DIR=$ROOT/macos/.config/sketchybar NAME=item
  stub sketchybar ':'
}

plugin() { "$CONFIG_DIR/plugins/$1.sh"; }

@test "sketchybar: battery shows the charge, and nothing without one" {
  stub pmset "printf '%s\n' \"Now drawing from 'AC Power'\" ' -InternalBattery-0 (id=1) 83%; charging;'"
  plugin battery
  stub pmset "printf '%s\n' \"Now drawing from 'Battery Power'\" ' -InternalBattery-0 (id=1) 82%; discharging;'"
  plugin battery
  stub pmset "echo \"Now drawing from 'AC Power'\""
  plugin battery
  assert_equal "$(calls sketchybar)" '--set item drawing=on label=83%+ --set sep.battery drawing=on
--set item drawing=on label=82% --set sep.battery drawing=on
--set item drawing=off --set sep.battery drawing=off'
}

@test "sketchybar: sysinfo shows the memory in use and the load" {
  stub ps "printf '%s\n' ' 150.0' '  50.0'"
  # (300000 - 40000 + 100000 + 40000) pages of 16 KiB
  stub vm_stat <<'EOS'
cat <<'EOT'
Mach Virtual Memory Statistics: (page size of 16384 bytes)
Pages free:                               10000.
Pages wired down:                        100000.
Pages purgeable:                          40000.
Anonymous pages:                         300000.
Pages occupied by compressor:             40000.
EOT
EOS
  NCPU=8 plugin sysinfo
  assert_equal "$(calls sketchybar)" '--set item label=6.1Gi 25%'
}

@test "sketchybar: aerospace shows the workspaces and the tabs" {
  mkdir "$HOME/.local/bin"
  printf '#!/bin/sh\necho 12\n' > "$HOME/.local/bin/aerospace-ctl"
  chmod +x "$HOME/.local/bin/aerospace-ctl"
  stub aerospace <<'EOS'
case "$*" in
  'list-windows --focused'*) printf '11\t1\n' ;;
  'list-windows --all'*) printf '11\t1\n10\t1\n12\t2\n13\t3\n' ;;
  'list-windows --workspace focused'*) printf '11\tkitty\t~/code\n10\tZed\tmain.rs\n' ;;
  'list-workspaces --monitor all'*) printf '1\n2\n3\n' ;;
  list-modes*) echo session ;;
esac
EOS
  MAX_TABS=3 plugin aerospace
  local items
  items=$(calls sketchybar)
  printf '%s\n' "${items// --set /$'\n'}" > items
  assert_equal "$(grep -c 'space.*drawing=on' items)" 3
  . "$CONFIG_DIR/theme.sh"
  grep "^--set space.1 .*background.color=$COLOR_HIGHLIGHT" items
  grep "^space.2 .*background.color=$COLOR_URGENT" items
  grep '^space.3 .*background.drawing=off' items
  grep '^mode drawing=on label=(l)ock' items
  grep '^tab.1 drawing=on label=Zed :: main.rs .*--window-id 10' items
  grep "^tab.2 drawing=on label=📟 ~/code background.color=$COLOR_FOCUS" items
  grep '^tab.3 drawing=off' items
}
