#!/usr/bin/env bash
#
# Workspaces, binding mode and tabs, from AeroSpace: sway/workspaces,
# sway/mode and the tab bar of sway's tabbed layout. Runs on aerospace_refresh
# (workspace, focus and mode changes, see aerospace.toml) and every few
# seconds for the window titles.
#
# The tabs list the windows of the focused workspace in the order they
# opened, AeroSpace does not tell the order of its tree.
#
set -u

. "$CONFIG_DIR/theme.sh"

MAX_TABS=${MAX_TABS:-12}
SESSION_HELP='(l)ock, (e)xit, (r)eboot, (s)hutdown'

focused_ws=$(aerospace list-workspaces --focused 2>/dev/null) || exit 0
occupied=$(aerospace list-workspaces --monitor all --empty no)
mode=$(aerospace list-modes --current)
focused_id=$(aerospace list-windows --focused --format '%{window-id}' 2>/dev/null)
urgent_ws=$(
    aerospace list-windows --all --format '%{window-id}%{tab}%{workspace}' |
        awk -F '\t' 'NR == FNR { u[$0]; next } $1 in u { print $2 }' \
            <("$HOME/.local/bin/aerospace-ctl" urgent 2>/dev/null) -
)

# sway's title_format rules
tab_label() {
    local app=$1 title=$2 icon
    case $app in
        Firefox) icon='🦊' ;;
        Emacs) icon='🐃' ;;
        Slack) icon='💬' ;;
        kitty) icon='📟' ;;
        Bitwarden) icon='🔐' ;;
        Calendar) icon='📅' ;;
        'Yubico Authenticator') icon='🔑' ;;
        Finder) icon='📁' ;;
        *) printf '%s :: %s' "$app" "$title"; return ;;
    esac
    printf '%s %s' "$icon" "$title"
}

in_list() { grep -qxF -- "$1" <<<"$2"; }

args=()

for ws in 1 2 3 4 5 6 7 8 9 10; do
    if [[ $ws == "$focused_ws" ]]; then
        # The sunken button of waybar
        args+=(--set "space.$ws" drawing=on label.color="$COLOR_BLACK"
            background.drawing=on background.color="$COLOR_HIGHLIGHT"
            background.border_color="$COLOR_SHADOW")
    elif in_list "$ws" "$urgent_ws"; then
        args+=(--set "space.$ws" drawing=on label.color="$COLOR_WHITE"
            background.drawing=on background.color="$COLOR_URGENT"
            background.border_color="$COLOR_URGENT")
    elif in_list "$ws" "$occupied"; then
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
while IFS=$'\t' read -r id app title; do
    [[ -n $id ]] || continue
    ((++i > MAX_TABS)) && break
    if [[ $id == "$focused_id" ]]; then
        colours=(background.color="$COLOR_FOCUS" label.color="$COLOR_WHITE")
    else
        colours=(background.color="$COLOR_SHADOW" label.color="$COLOR_FACE")
    fi
    args+=(--set "tab.$i" drawing=on label="$(tab_label "$app" "$title")"
        "${colours[@]}" click_script="aerospace focus --window-id $id")
done < <(aerospace list-windows --workspace focused \
    --format '%{window-id}%{tab}%{app-name}%{tab}%{window-title}' | sort -n)

for ((i = i + 1; i <= MAX_TABS; i++)); do
    args+=(--set "tab.$i" drawing=off)
done

sketchybar "${args[@]}"
