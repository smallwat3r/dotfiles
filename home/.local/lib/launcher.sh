# shellcheck shell=bash
# Shared library for launcher scripts
# Source this file: . "${HOME}/.local/lib/launcher.sh"

# Helpers

die() { echo "$1" >&2; exit 1; }

has() { command -v "$1" >/dev/null 2>&1; }

require() { for cmd in "$@"; do has "$cmd" || die "$cmd is required"; done; }

is_macos() { [[ $OSTYPE == darwin* ]]; }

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

# Open a file or directory in its default application
open_path() {
    if is_macos; then open "$1"; else detach gio open "$1"; fi
}

# FZF configuration

FZF_BIND="ctrl-left:backward-word,ctrl-right:forward-word,ctrl-bs:backward-kill-word,home:first,end:last"

# Desktop palette on sway and macOS (THEME_* from theme/palette), dark
# elsewhere
if [[ -n "${SWAYSOCK:-}" ]] || is_macos; then
    . "${HOME}/.zsh/tools/10-palette.zsh"
    FZF_COLORS="bg:$THEME_FACE,fg:$THEME_BLACK,bg+:$THEME_NAVY,fg+:$THEME_WHITE,hl:$THEME_NAVY:bold,hl+:$THEME_GOLD,pointer:$THEME_BLACK,prompt:$THEME_BLACK,info:$THEME_BLACK,gutter:$THEME_FACE,query:$THEME_BLACK"
else
    FZF_COLORS="bg:#222222,fg:#bbbbbb,bg+:#005577,fg+:#eeeeee,hl:#eeeeee,hl+:#eeeeee,pointer:#eeeeee,prompt:#eeeeee,info:#eeeeee,gutter:#222222"
fi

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
# Usage: fzf_pick_id [prompt]
fzf_pick_id() {
    fzf_pick "${1:-}" --delimiter=$'\t' --with-nth=2..
}

# Clipboard operations: wl-copy on sway, the pasteboard on macOS

# pbcopy reads text in the encoding of the locale, which apps started by
# AeroSpace do not have
clip() {
    if is_macos; then LC_CTYPE=UTF-8 pbcopy; else wl-copy; fi
}

# Empty the clipboard. On macOS, given the change count of a copy, only if
# nothing was copied since.
# Usage: clip_wipe [change count]
clip_wipe() {
    if is_macos; then
        osascript -l JavaScript -e '
            ObjC.import("AppKit");
            function run(argv) {
                const pb = $.NSPasteboard.generalPasteboard;
                if (!argv[0] || pb.changeCount === Number(argv[0])) pb.clearContents;
            }' "${1:-}" >/dev/null
    else
        wl-copy --clear
    fi
}

# Empty the clipboard after a delay, in the background. Ignores SIGHUP,
# the launcher window closes long before.
# Usage: clip_clear [delay] [change count]
clip_clear() {
    local delay="${1:-45}" count="${2:-}"
    (trap '' HUP; sleep "$delay"; clip_wipe "$count") </dev/null >/dev/null 2>&1 &
}

# Copy content and auto-clear after delay. On macOS the copy is marked
# concealed (nspasteboard.org) before it holds the secret, clipboard
# managers such as clipboard-watch leave it out.
# Usage: echo "secret" | clip_secure [delay]
clip_secure() {
    local delay="${1:-45}" count=""
    if is_macos; then
        count=$(osascript -l JavaScript -e '
            ObjC.import("AppKit");
            const data = $.NSFileHandle.fileHandleWithStandardInput.readDataToEndOfFile;
            const text = $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding);
            const pb = $.NSPasteboard.generalPasteboard;
            pb.clearContents;
            pb.setStringForType("", "org.nspasteboard.ConcealedType");
            pb.setStringForType(text, $.NSPasteboardTypeString);
            pb.changeCount;')
    else
        clip
    fi
    clip_clear "$delay" "$count"
}

# Clipboard history, newest first as "id<TAB>preview" lines: cliphist on
# sway, the store of clipboard-watch on macOS

CLIP_HISTORY="${XDG_CACHE_HOME:-$HOME/.cache}/clipboard-history"

clip_history_list() {
    if is_macos; then
        [[ ! -f $CLIP_HISTORY/index ]] || cat "$CLIP_HISTORY/index"
    else
        cliphist list
    fi
}

# Print the entry of a line of clip_history_list
clip_history_decode() {
    if is_macos; then
        local id="${1%%$'\t'*}"
        [[ $id =~ ^[0-9]+$ && -f $CLIP_HISTORY/$id ]] || return 1
        cat "$CLIP_HISTORY/$id"
    else
        printf '%s' "$1" | cliphist decode
    fi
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
