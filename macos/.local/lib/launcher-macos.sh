# shellcheck shell=bash disable=SC2034
# macOS desktop operations for the launchers, sourced at the end of
# launcher.sh in place of its sway ones. The variables are read there and
# by the launchers.

use_palette

open_path() { open "$1"; }

clip() { pbcopy; }

# Empty the clipboard, given the change count of a copy only if nothing was
# copied since
# Usage: clip_wipe [change count]
clip_wipe() {
    osascript -l JavaScript -e '
        ObjC.import("AppKit");
        function run(argv) {
            const pb = $.NSPasteboard.generalPasteboard;
            if (!argv[0] || pb.changeCount === Number(argv[0])) pb.clearContents;
        }' "${1:-}" >/dev/null
}

# The copy is marked concealed (nspasteboard.org) before it holds the
# secret, clipboard managers such as clipboard-watch leave it out
clip_secure() {
    local count
    count=$(osascript -l JavaScript -e '
        ObjC.import("AppKit");
        const data = $.NSFileHandle.fileHandleWithStandardInput.readDataToEndOfFile;
        const text = $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding);
        const pb = $.NSPasteboard.generalPasteboard;
        pb.clearContents;
        pb.setStringForType("", "org.nspasteboard.ConcealedType");
        pb.setStringForType(text, $.NSPasteboardTypeString);
        pb.changeCount;')
    clip_clear "${1:-45}" "$count"
}

CLIPHIST=clipboard-watch

window_list() {
    require aerospace
    aerospace list-windows --all --format '%{window-id}%{tab}%{app-name}: %{window-title}'
}

window_focus() { aerospace focus --window-id "$1"; }

APP_EXT=app
APP_DIRS=(
    /Applications
    /Applications/Utilities
    /System/Applications
    /System/Applications/Utilities
    "$HOME/Applications"
)

app_launch() { open -a "$1"; }

# A new window of the running kitty, AeroSpace puts it on workspace 10
terminal_run() { detach kitty --single-instance "$@"; }
