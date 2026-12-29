#!/usr/bin/env bats

load ../helper

# A laptop with Wi-Fi, a bridge, an unplugged port and one with a device
setup() {
  common_setup
  mkdir -p net/{br0,eth0/device,eth1/device,wlan0/{device,wireless}} leases
  echo 1 | tee net/{br0,eth0,eth1,wlan0}/type net/{br0,eth1,wlan0}/carrier > /dev/null
  echo 0 > net/eth0/carrier
  echo '1700000000 aa:bb:cc:dd:ee:ff 192.168.123.7 device *' > leases/dnsmasq-eth1.leases
  with_path "$BIN/eth-ip" /sys/class/net "$PWD/net" /var/lib/NetworkManager "$PWD/leases" > eth-ip
  stub sudo '[ "$1" = -n ] && shift && exec "$@"'
  stub ip "printf '%s lladdr aa:bb:cc:dd:ee:ff STALE\n' 192.168.123.250 192.168.123.30"
}

@test "eth-ip: prints what answers on the wired port, leases first" {
  stub ping '[ "${!#}" != 192.168.123.30 ]'
  run -0 bash eth-ip
  assert_output $'192.168.123.7\n192.168.123.250'
  assert_equal "$(calls ip)" '-4 neigh show dev eth1'
}

@test "eth-ip: fails when nothing answers" {
  stub ping 'exit 1'
  run -1 bash eth-ip
  assert_output 'Error: no device found on eth1'
}

@test "eth-ip: fails when nothing is plugged in" {
  echo 0 > net/eth1/carrier
  run -1 bash eth-ip
  assert_output 'Error: no wired port with carrier'
}
