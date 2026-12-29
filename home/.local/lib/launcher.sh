# shellcheck shell=bash
# Shared library for launcher scripts
# Source this file: . "${HOME}/.local/lib/launcher.sh"

# Helpers

die() { echo "$1" >&2; exit 1; }

has() { command -v "$1" >/dev/null 2>&1; }

require() { for cmd in "$@"; do has "$cmd" || die "$cmd is required"; done; }

# Start a program outside of the launcher's session, which ends with the
# launcher window, SIGHUP with it
# Usage: detach command [args...]
detach() {
    if has setsid; then
        setsid -f "$@" >/dev/null 2>&1
    else
        (trap '' HUP; exec "$@") </dev/null >/dev/null 2>&1 &
    fi
}

# FZF configuration

FZF_BIND="ctrl-left:backward-word,ctrl-right:forward-word,ctrl-bs:backward-kill-word,home:first,end:last"
FZF_COLORS="bg:#222222,fg:#bbbbbb,bg+:#005577,fg+:#eeeeee,hl:#eeeeee,hl+:#eeeeee,pointer:#eeeeee,prompt:#eeeeee,info:#eeeeee,gutter:#222222"

# The desktop palette (THEME_* from theme/palette) in place of the dark one
use_palette() {
    . "${HOME}/.zsh/tools/10-palette.zsh"
    FZF_COLORS="bg:$THEME_FACE,fg:$THEME_BLACK,bg+:$THEME_NAVY,fg+:$THEME_WHITE,hl:$THEME_NAVY:bold,hl+:$THEME_GOLD,pointer:$THEME_BLACK,prompt:$THEME_BLACK,info:$THEME_BLACK,gutter:$THEME_FACE,query:$THEME_BLACK"
}

[[ -z "${SWAYSOCK:-}" ]] || use_palette

# FZF picker with standard options
# Usage: fzf_pick [prompt] [extra fzf options...]
fzf_pick() {
    local prompt="${1:-}"
    (( $# )) && shift
    fzf --reverse --wrap --tiebreak=index \
        --pointer='' --prompt="$prompt" \
        --highlight-line --no-separator --no-scrollbar --info=inline-right \
        --bind="$FZF_BIND" --color="$FZF_COLORS" "$@"
}

# FZF picker for tab-delimited input where first column is an ID to hide
# Usage: fzf_pick_id [prompt] [extra fzf options...]
fzf_pick_id() {
    local prompt="${1:-}"
    (( $# )) && shift
    fzf_pick "$prompt" --delimiter=$'\t' --with-nth=2.. "$@"
}

# Desktop operations, for sway. launcher-macos.sh, from the macos package,
# redefines them on a Mac.

# Open a file or directory in its default application
open_path() {
    require gio
    detach gio open "$1"
}

clip() { wl-copy; }

# Empty the clipboard, given the content of a copy only if it still holds it
# Usage: clip_wipe [content]
clip_wipe() {
    [[ -z ${1:-} || $(wl-paste --no-newline --type text) == "$1" ]] || return 0
    wl-copy --clear
}

# Drop a copy from the history of cliphist, after a pause for it to be stored.
# It is among the newest entries, and compared in full: the list only has the
# start of each, with the spaces squeezed. The content goes through pipes, so
# that it never appears in argv.
# Usage: clip_forget content
clip_forget() {
    has cliphist || return 0
    sleep 0.5
    local entry
    while IFS= read -r entry; do
        if [[ $(printf '%s\n' "$entry" | cliphist decode) == "$1" ]]; then
            printf '%s\n' "$entry" | cliphist delete
            return
        fi
    done < <(cliphist list | head -n 5) 2>/dev/null
}

# Copy a secret, keep it out of the clipboard history, and clear it after a
# delay, unless something else was copied since. cliphist does not store what
# wl-copy 2.3 or later marks as sensitive. With an older one it does, and traces
# stay in its file even once clip_forget has dropped the entry.
# Usage: echo "secret" | clip_secure [delay]
clip_secure() {
    local content sensitive=()
    content=$(cat)
    [[ $(wl-copy --help 2>&1) != *--sensitive* ]] || sensitive=(--sensitive)
    printf '%s' "$content" | wl-copy "${sensitive[@]}"
    clip_clear "${1:-45}" "$content"
    clip_forget "$content" || true
}

# Clipboard history manager, with cliphist's list and decode
# shellcheck disable=SC2034
CLIPHIST=cliphist

# Windows as "id<TAB>app: title" lines, most recently focused first. Sway
# keeps a focus order per container, not a global one, so this walks the
# tree in that order. The launcher's own window is left out and the window
# under it goes last, so the first line is the previous window. .pid marks
# a window, tiled ("con") or floating ("floating_con"). Newlines in a title
# would split it over two lines.
window_list() {
    require swaymsg jq
    swaymsg -t get_tree | jq -r '
        def windows:
            if .pid then .
            else (.focus // []) as $f
                | [.nodes[]?, .floating_nodes[]?]
                | sort_by(.id as $id | $f | index($id) // infinite)[]
                | windows
            end;
        [windows | select(.app_id != "launcher")]
        | (.[1:] + .[:1])[]
        | "\(.id)\t\(.app_id // .window_properties.class // "unknown"): \(.name // "" | split("\n") | join(" "))"
    '
}

window_focus() { swaymsg "[con_id=$1] focus"; }

# Desktop applications, by the name of their entry. Flatpak export dirs
# included so flatpaks list and launch as desktop apps.
APP_EXT=desktop
APP_DIRS=(
    /usr/share/applications
    "$HOME/.local/share/applications"
    /var/lib/flatpak/exports/share/applications
    "$HOME/.local/share/flatpak/exports/share/applications"
)

# Pass the full file name: gtk-launch only appends ".desktop" when the name
# lacks it, so an ID like com.bitwarden.desktop would otherwise be looked up
# verbatim and not found.
app_launch() { detach gtk-launch "$1.desktop"; }

# Run a command in a new terminal window
# Usage: terminal_run command [args...]
terminal_run() {
    local term="${TERMINAL:-foot}"
    if [[ -n "${SWAYSOCK:-}" ]]; then
        swaymsg exec "$term -e $*"
    else
        "$term" -e "$@" &
        disown
    fi
}

# Built on the desktop operations, for both

# Empty the clipboard after a delay, in the background. Ignores SIGHUP,
# the launcher window closes long before.
# Usage: clip_clear [delay] [argument of clip_wipe]
clip_clear() {
    (trap '' HUP; sleep "${1:-45}"; clip_wipe "${2:-}") </dev/null >/dev/null 2>&1 &
}

app_list() {
    local dir f base
    for dir in "${APP_DIRS[@]}"; do
        [[ -d $dir ]] || continue
        for f in "$dir"/*."$APP_EXT"; do
            [[ -e $f ]] || continue
            base="${f##*/}"
            echo "${base%."$APP_EXT"}"
        done
    done
}

# -e as app bundles are directories
is_app() {
    local dir
    for dir in "${APP_DIRS[@]}"; do
        [[ -e "$dir/$1.$APP_EXT" ]] && return 0
    done
    return 1
}

# History files: most recent first, deduplicated, capped

# Usage: history_push file entry [max]
history_push() {
    local file=$1 entry=$2 max=${3:-50} tmp="$1.$$"
    mkdir -p "${file%/*}"
    {
        printf '%s\n' "$entry"
        [[ -f $file ]] && cat "$file"
    } | awk '!seen[$0]++' | head -n "$max" > "$tmp" || true
    mv -f "$tmp" "$file"
}

# Print the history entries first, then stdin minus those entries
# Usage: list_things | history_merge file
history_merge() {
    [[ -f $1 ]] || { cat; return; }
    # Dedupe the history too, files written by older versions hold repeats
    awk '!seen[$0]++' "$1" -
}

if [[ -r "${HOME}/.local/lib/launcher-macos.sh" ]]; then
    . "${HOME}/.local/lib/launcher-macos.sh"
fi
