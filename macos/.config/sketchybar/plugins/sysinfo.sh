#!/bin/sh
# waybar's sysinfo: memory in use (app, wired and compressed, as Activity
# Monitor counts it) and CPU load across all cores, NCPU from sketchybarrc
label=$({ ps -A -o %cpu=; vm_stat; } | awk -v n="${NCPU:?}" '
    /^ *[0-9.]+$/ { cpu += $1; next }
    /page size of/ { size = $8 }
    /Anonymous pages/ { anon = $3 }
    /Pages purgeable/ { purge = $3 }
    /Pages wired down/ { wired = $4 }
    /occupied by compressor/ { comp = $5 }
    END { printf "%.1fGi %d%%", (anon - purge + wired + comp) * size / 1073741824, cpu / n }
')

sketchybar --set "$NAME" label="$label"
