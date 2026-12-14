#!/bin/sh
# waybar's battery: the charge, "+" on mains power. Hidden, with its
# separator, on a Mac without a battery.
batt=$(pmset -g batt)
percent=$(printf '%s\n' "$batt" | grep -Eo '[0-9]+%' | head -n 1)

if [ -z "$percent" ]; then
    sketchybar --set "$NAME" drawing=off --set sep.battery drawing=off
    exit 0
fi

case $batt in
    *"'AC Power'"*) percent="$percent+" ;;
esac
sketchybar --set "$NAME" drawing=on label="$percent" --set sep.battery drawing=on
