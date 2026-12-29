#!/usr/bin/env bats

load ../helper

@test "ls-hosts: prints a row per host, with or without a name" {
  common_setup
  stub sudo <<'EOS'
cat <<'EOT'
Nmap scan report for nas.lan (192.168.1.9)
Host is up (0.0010s latency).
MAC Address: AA:BB:CC:DD:EE:FF (Synology Incorporated)
Nmap scan report for 192.168.1.20
Host is up.
MAC Address: 11:22:33:44:55:66 (Unknown)
EOT
EOS
  run -0 "$BIN/ls-hosts" 192.168.1.0/28
  assert_equal "$(calls sudo)" 'nmap -sn 192.168.1.0/28'
  assert_equal "$(tail -n 2 <<< "$output" | tr -s ' \t' ' ')" \
    '192.168.1.9 nas.lan AA:BB:CC:DD:EE:FF (Synology Incorporated)
192.168.1.20 N/A 11:22:33:44:55:66 (Unknown)'
}
