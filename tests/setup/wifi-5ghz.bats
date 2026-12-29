#!/usr/bin/env bats
# The hook of NetworkManager that keeps some networks off 6 GHz

load ../helper

setup() {
  common_setup
  with_path "$ROOT/root/etc/NetworkManager/dispatcher.d/50-wifi-5ghz" \
    /usr/sbin:/usr/bin "$PATH" /etc/NetworkManager/wifi-5ghz-ssids "$PWD/ssids" > hook
  printf 'Office\nOther\n' > ssids
  export CONNECTION_UUID=uuid-1 CONNECTION_ID='Office 1'
  export SSID=Office FREQUENCY=6135.0 BAND=
  stub logger ':'
  stub iw 'printf "Connected\n\tfreq: %s\n" "$FREQUENCY"'
  stub nmcli <<'EOS'
case "$*" in
  *GENERAL.TYPE*) echo wifi ;;
  *802-11-wireless.ssid*) echo "$SSID" ;;
  *'-g 802-11-wireless.band'*) echo "$BAND" ;;
esac
EOS
}

changes() { calls nmcli | grep -E 'connection (modify|up)' || true; }

@test "wifi-5ghz: locks a listed network to 5 GHz, and reconnects" {
  sh hook wlan0 up
  wait_for grep -q 'connection up' "$STUBS/nmcli.calls"
  assert_equal "$(changes)" 'connection modify uuid uuid-1 802-11-wireless.band a 802-11-wireless-security.key-mgmt wpa-psk
--wait 30 connection up uuid uuid-1 ifname wlan0'
}

@test "wifi-5ghz: leaves the rest alone" {
  sh hook wlan0 down
  SSID=Off sh hook wlan0 up
  SSID='.*' sh hook wlan0 up
  FREQUENCY=5180.0 sh hook wlan0 up
  # Once locked, or it would reconnect for ever
  BAND=a sh hook wlan0 up
  rm ssids
  sh hook wlan0 up
  assert_equal "$(changes)" ''
}
