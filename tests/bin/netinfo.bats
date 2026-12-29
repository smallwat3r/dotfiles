#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  mkdir -p net/eth0
  echo 00:11:22:33:44:55 > net/eth0/address
  with_path "$BIN/netinfo" /sys/class/net "$PWD/net" > netinfo
  stub hostname 'echo laptop'
  stub getent ':'
  stub avahi-resolve-address ':'
}

# The neighbours of the machine, as "address state" lines on stdin
neighbours() {
  cat > neighbours
  stub ip <<'EOS'
case "$*" in
  *route*) echo '1.1.1.1 via 192.168.1.1 dev eth0 src 192.168.1.50 uid 1000' ;;
  *neigh*)
    while read -r address state; do
      [ "$state" = FAILED ] && echo "$address FAILED" || echo "$address lladdr aa:bb:cc:dd:ee:ff $state"
    done < neighbours
    ;;
esac
EOS
}

@test "netinfo: lists the devices in order, with their names" {
  neighbours <<< $'192.168.1.20 STALE\n192.168.1.9 REACHABLE\n192.168.1.7 FAILED'
  stub getent '[ "$2" = 192.168.1.9 ] && echo "$2 nas.lan"'
  stub avahi-resolve-address 'printf "%s\tprinter.local\n" "$1"'
  bash netinfo > out
  assert_equal "$(jq -r .text out)" ' 192.168.1.50 '
  assert_equal "$(jq -r .tooltip out)" '<tt>LAN (eth0)
----------
192.168.1.50    00:11:22:33:44:55 laptop
192.168.1.9     aa:bb:cc:dd:ee:ff nas.lan
192.168.1.20    aa:bb:cc:dd:ee:ff printer.local</tt>'
}

@test "netinfo: escapes the names" {
  neighbours <<< '192.168.1.9 STALE'
  stub getent "printf '%s %s\n' \"\$2\" 'living\032\"<b>&room'"
  bash netinfo > out
  run -0 jq -r .tooltip out
  assert_output --partial 'living\032&quot;&lt;b&gt;&amp;room</tt>'
}

@test "netinfo: looks the names up side by side" {
  printf '192.168.1.%s STALE\n' {1..20} | neighbours
  stub getent 'sleep 5'
  stub avahi-resolve-address 'sleep 5'
  SECONDS=0
  bash netinfo > out
  # 14 seconds when one waits for the other
  [ "$SECONDS" -lt 7 ]
  assert_equal "$(jq -r .tooltip out | wc -l)" 23
}

@test "netinfo: is empty without a network" {
  stub ip 'exit 2'
  run -0 bash netinfo
  assert_output '{"text": ""}'
}

@test "netinfo: scan asks the whole subnet, then refreshes the bar" {
  neighbours < /dev/null
  stub ping ':'
  stub pkill ':'
  bash netinfo scan
  assert_equal "$(calls ping | sort -u | wc -l)" 254
  assert_equal "$(calls pkill)" '-RTMIN+8 waybar'
}
