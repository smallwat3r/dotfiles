#!/usr/bin/env bash
#
# Workspaces, binding mode and tabs, from AeroSpace: sway/workspaces,
# sway/mode and the tab bar of sway's tabbed layout. Runs on aerospace_refresh
# (focus, workspace and mode changes, see aerospace.toml) and every few
# seconds for the window titles. MAX_TABS comes from sketchybarrc.
#
# The tabs list the windows of the focused workspace in the order they
# opened, AeroSpace does not tell the order of its tree.
#
set -u

. "$CONFIG_DIR/theme.sh"

SESSION_HELP='(l)ock, (e)xit, (r)eboot, (s)hutdown'

# The focused window and its workspace, or the focused workspace when empty
focused_id='' focused_ws=''
IFS=$'\t' read -r focused_id focused_ws < <(aerospace list-windows --focused \
    --format '%{window-id}%{tab}%{workspace}' 2>/dev/null)
[[ -n $focused_ws ]] || focused_ws=$(aerospace list-workspaces --focused 2>/dev/null) || exit 0
mode=$(aerospace list-modes --current)

declare -A occupied=() urgent=()
while read -r ws; do
    occupied[$ws]=1
done < <(aerospace list-workspaces --monitor all --empty no)

# The workspaces of the urgent windows, the windows looked up only when some
# are flagged
urgent_ids=$("$HOME/.local/bin/aerospace-ctl" urgent 2>/dev/null)
if [[ -n $urgent_ids ]]; then
    declare -A flagged=()
    for id in $urgent_ids; do flagged[$id]=1; done
    while IFS=$'\t' read -r id ws; do
        [[ -z ${flagged[$id]:-} ]] || urgent[$ws]=1
    done < <(aerospace list-windows --all --format '%{window-id}%{tab}%{workspace}')
fi

# sway's title_format rules
# Usage: tab_label var app title
tab_label() {
    local icon
    case $2 in
        Firefox) icon='🦊' ;;
        Emacs) icon='🐃' ;;
        Slack) icon='💬' ;;
        kitty) icon='📟' ;;
        Bitwarden) icon='🔐' ;;
        Calendar) icon='📅' ;;
        'Yubico Authenticator') icon='🔑' ;;
        Finder) icon='📁' ;;
        *) printf -v "$1" '%s :: %s' "$2" "$3"; return ;;
    esac
    printf -v "$1" '%s %s' "$icon" "$3"
}

args=()

for ws in 1 2 3 4 5 6 7 8 9 10; do
    if [[ $ws == "$focused_ws" ]]; then
        # The sunken button of waybar
        args+=(--set "space.$ws" drawing=on label.color="$COLOR_BLACK"
            background.drawing=on background.color="$COLOR_HIGHLIGHT"
            background.border_color="$COLOR_SHADOW")
    elif [[ -n ${urgent[$ws]:-} ]]; then
        args+=(--set "space.$ws" drawing=on label.color="$COLOR_WHITE"
            background.drawing=on background.color="$COLOR_URGENT"
            background.border_color="$COLOR_URGENT")
    elif [[ -n ${occupied[$ws]:-} ]]; then
        args+=(--set "space.$ws" drawing=on label.color="$COLOR_BLACK"
            background.drawing=off)
    else
        args+=(--set "space.$ws" drawing=off)
    fi
done

case $mode in
    main) args+=(--set mode drawing=off) ;;
    session) args+=(--set mode drawing=on label="$SESSION_HELP") ;;
    *) args+=(--set mode drawing=on label="$mode") ;;
esac

# sway's client.focused and client.unfocused title bar colours
i=0
label=  # set by tab_label
while IFS=$'\t' read -r id app title; do
    [[ -n $id ]] || continue
    ((++i > MAX_TABS)) && break
    if [[ $id == "$focused_id" ]]; then
        colours=(background.color="$COLOR_FOCUS" label.color="$COLOR_WHITE")
    else
        colours=(background.color="$COLOR_SHADOW" label.color="$COLOR_FACE")
    fi
    tab_label label "$app" "$title"
    args+=(--set "tab.$i" drawing=on label="$label"
        "${colours[@]}" click_script="aerospace focus --window-id $id")
done < <(aerospace list-windows --workspace focused \
    --format '%{window-id}%{tab}%{app-name}%{tab}%{window-title}' | sort -n)

for ((i = i + 1; i <= MAX_TABS; i++)); do
    args+=(--set "tab.$i" drawing=off)
done

sketchybar "${args[@]}"
