#!/bin/sh
# waybar's netinfo: the address on the interface of the default route
dev=$(route -n get default 2>/dev/null | awk '$1 == "interface:" { print $2 }')
ip=
[ -z "$dev" ] || ip=$(ipconfig getifaddr "$dev" 2>/dev/null)

if [ -n "$ip" ]; then
    sketchybar --set "$NAME" drawing=on label="$ip"
else
    sketchybar --set "$NAME" drawing=off
fi
