#!/bin/sh
# waybar's sysinfo: memory in use (app, wired and compressed, as Activity
# Monitor counts it) and CPU load across all cores
cpus=$(sysctl -n hw.ncpu)
cpu=$(ps -A -o %cpu= | awk -v n="$cpus" '{ s += $1 } END { printf "%d", s / n }')

mem=$(vm_stat | awk '
    /page size of/ { size = $8 }
    /Anonymous pages/ { anon = $3 }
    /Pages purgeable/ { purge = $3 }
    /Pages wired down/ { wired = $4 }
    /occupied by compressor/ { comp = $5 }
    END { printf "%.1fGi", (anon - purge + wired + comp) * size / 1073741824 }
')

sketchybar --set "$NAME" label="$mem $cpu%"
