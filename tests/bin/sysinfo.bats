#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  mkdir -p sys/class/{drm,hwmon,thermal}
  with_path "$BIN/sysinfo" /sys/class "$PWD/sys/class" /proc/stat "$PWD/stat" > sysinfo
  # Of 100 ticks between the two samples, 25 are busy
  echo 'cpu 100 0 100 800 0 0 0 0 0 0' > stat
  stub sleep "echo 'cpu 120 0 105 870 5 0 0 0 0 0' > stat"
  stub free "printf '%s\n' '      total  used' 'Mem:   30Gi  9.5Gi'"
  stub df "printf '%s\n' 'Filesystem Size Used' '/dev/sda1 500G 120G'"
}

@test "sysinfo: prints the load and the memory, with the sensors" {
  mkdir -p sys/class/{drm/card1/device,hwmon/hwmon{0,1},thermal/thermal_zone0}
  echo 1073741824 > sys/class/drm/card1/device/mem_info_vram_used
  echo 8589934592 > sys/class/drm/card1/device/mem_info_vram_total
  echo nvme > sys/class/hwmon/hwmon0/name
  echo k10temp > sys/class/hwmon/hwmon1/name
  echo 61400 > sys/class/hwmon/hwmon1/temp1_input
  echo acpitz > sys/class/thermal/thermal_zone0/type
  echo 45000 > sys/class/thermal/thermal_zone0/temp
  bash sysinfo > out
  assert_equal "$(jq -r .text out)" ' 9.5Gi 25% '
  assert_equal "$(jq -r .tooltip out)" 'System Info
----------
cpu: 25% (61°C)
mem: 9.5Gi / 30Gi
gpu: 1.0Gi / 8.0Gi
dsk: 120G / 500G

Temperature
----------
acpitz: 45°C'
}

@test "sysinfo: finds the CPU of a Raspberry Pi" {
  mkdir -p sys/class/hwmon/hwmon0
  echo cpu_thermal > sys/class/hwmon/hwmon0/name
  echo 48900 > sys/class/hwmon/hwmon0/temp1_input
  bash sysinfo > out
  run -0 jq -r .tooltip out
  assert_output --partial 'cpu: 25% (49°C)'
}

@test "sysinfo: is valid without any sensor" {
  bash sysinfo > out
  run -0 jq -r .tooltip out
  assert_output --partial 'cpu: 25% (N/A)'
  assert_output --partial 'gpu: N/A'
}
