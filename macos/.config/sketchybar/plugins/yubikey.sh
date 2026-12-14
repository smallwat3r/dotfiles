#!/bin/sh
# waybar's custom/yubikey: a key while a YubiKey (USB vendor 0x1050) is
# plugged in, with its separator
if ioreg -p IOUSB -l -w 0 | grep -q '"idVendor" = 4176$'; then
    sketchybar --set "$NAME" drawing=on label='🔑' --set sep.yubikey drawing=on
else
    sketchybar --set "$NAME" drawing=off --set sep.yubikey drawing=off
fi
