#!/usr/bin/env bats
# The scripts of the bar, netinfo and power-profile-ctl, and sway-corner

load helper

# A network with the neighbours given, as "address state" lines
network() {
  export NEIGHBOURS=$1
  mkdir -p net/eth0 && echo 00:11:22:33:44:55 > net/eth0/address
  with_path "$BIN/netinfo" /sys/class/net "$PWD/net" > netinfo
  stub ip <<'EOS'
case "$*" in
  *route*) echo '1.1.1.1 via 192.168.1.1 dev eth0 src 192.168.1.50 uid 1000' ;;
  *neigh*)
    while read -r address state; do
      [ "$state" = FAILED ] && echo "$address FAILED" || echo "$address lladdr aa:bb:cc:dd:ee:ff $state"
    done <<< "$NEIGHBOURS"
    ;;
esac
EOS
  stub hostname <<< 'echo laptop'
}

@test "netinfo: lists the devices in order, with their names" {
  network $'192.168.1.20 STALE\n192.168.1.9 REACHABLE\n192.168.1.7 FAILED'
  stub getent <<< '[ "$2" = 192.168.1.9 ] && echo "$2 nas.lan"'
  stub avahi-resolve-address <<< 'printf "%s\tprinter.local\n" "$1"'
  bash netinfo > out
  [ "$(jq -r .text out)" = ' 192.168.1.50 ' ]
  [ "$(jq -r .tooltip out)" = '<tt>LAN (eth0)
----------
192.168.1.50    00:11:22:33:44:55 laptop
192.168.1.9     aa:bb:cc:dd:ee:ff nas.lan
192.168.1.20    aa:bb:cc:dd:ee:ff printer.local</tt>' ]
}

@test "netinfo: escapes the names" {
  network '192.168.1.9 STALE'
  stub getent <<< "printf '%s %s\n' \"\$2\" 'living\032\"<b>&room'"
  bash netinfo > out
  [[ $(jq -r .tooltip out) == *'living\032&quot;&lt;b&gt;&amp;room</tt>' ]]
}

@test "netinfo: looks the names up side by side" {
  network "$(printf '192.168.1.%s STALE\n' {1..20})"
  stub getent <<< 'sleep 5'
  stub avahi-resolve-address <<< 'sleep 5'
  SECONDS=0
  bash netinfo > out
  # 14 seconds when one waits for the other
  [ "$SECONDS" -lt 7 ]
  [ "$(jq -r .tooltip out | wc -l)" -eq 23 ]
}

@test "power-profile-ctl: reads the profile without starting tuned-adm" {
  stub tuned-adm <<< 'touch called'
  with_path "$BIN/power-profile-ctl" /etc/tuned/active_profile "$PWD/profile" > ctl
  local profile expected
  while read -r profile expected; do
    echo "$profile" > profile
    run -0 bash ctl status
    [ "$output" = "$expected" ]
  done <<< $'powersave ECO\nbalanced BAL\nthroughput-performance PERF\nmy-own my-own'
  [ ! -e called ]
}

@test "power-profile-ctl: asks tuned-adm when there is no file" {
  stub tuned-adm <<< 'echo "Current active profile: balanced"'
  with_path "$BIN/power-profile-ctl" /etc/tuned/active_profile "$PWD/none" > ctl
  run -0 bash ctl status
  [ "$output" = BAL ]
}

@test "sway-corner: stays within the workspace, below the bar" {
  export TITLE_BAR=0
  stub swaymsg <<'EOS'
case "$*" in
  *get_tree) echo '{"focused": false, "nodes": [{"focused": true,
    "rect": {"width": 800, "height": 600}, "deco_rect": {"height": '$TITLE_BAR'}}]}' ;;
  *get_workspaces) echo '[{"focused": false, "rect": {"width": 1, "height": 1}},
    {"focused": true, "rect": {"width": 1920, "height": 1060}}]' ;;
  *get_outputs) echo '[{"focused": true, "rect": {"width": 1920, "height": 1080}}]' ;;
  *) echo "$*" ;;
esac
EOS
  [ "$("$BIN/sway-corner" 1)" = 'move position 0 0' ]
  [ "$("$BIN/sway-corner" 2)" = 'move position 0 460' ]
  [ "$("$BIN/sway-corner" 3)" = 'move position 1120 0' ]
  [ "$("$BIN/sway-corner" 4)" = 'move position 1120 460' ]
  TITLE_BAR=25
  [ "$("$BIN/sway-corner" 4)" = 'move position 1120 435' ]
}
