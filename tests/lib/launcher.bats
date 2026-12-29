#!/usr/bin/env bats
# launcher.sh, the library of the launchers

load ../helper

setup() { common_setup; }

# Run a function of the library as a script does. Without fd 3, bats would wait
# for what it leaves in the background.
# Usage: lib function [args...]
lib() {
  bash -c 'set -euo pipefail; . "$HOME/.local/lib/launcher.sh"; "$@"' lib "$@" 3>&-
}

# History files

@test "history_push: puts the last entry first, once, up to the maximum" {
  local entry
  for entry in a b a c d; do lib history_push cache/history "$entry" 3; done
  assert_equal "$(cat cache/history)" $'d\nc\na'
}

@test "history_merge: lists the history before the rest, without repeats" {
  printf 'c\na\nc\n' > history
  run -0 lib history_merge history <<< $'a\nb\nc'
  assert_output $'c\na\nb'
}

@test "history_merge: passes the list on without a history" {
  run -0 lib history_merge missing <<< $'b\na'
  assert_output $'b\na'
}

# Windows and applications

@test "window_list: starts with the previous window, and leaves the launcher out" {
  stub swaymsg <<'EOS'
echo '{"focus": [1], "nodes": [{"id": 1, "focus": [12, 10, 11],
  "nodes": [
    {"id": 11, "pid": 3, "app_id": null, "window_properties": {"class": "Emacs"}, "name": "two\nlines"},
    {"id": 10, "pid": 2, "app_id": "foot", "name": "current"}],
  "floating_nodes": [{"id": 12, "pid": 4, "app_id": "launcher", "name": "launcher"}]}]}'
EOS
  run -0 lib window_list
  assert_output $'11\tEmacs: two lines\n10\tfoot: current'
}

@test "app_list, is_app: find the desktop entries" {
  mkdir -p "$HOME/.local/share/applications"
  touch "$HOME/.local/share/applications/org.test.App.desktop"
  lib app_list | grep -qx org.test.App
  lib is_app org.test.App
  run ! lib is_app org.test.Other
}

@test "terminal_run: opens the terminal through sway" {
  stub swaymsg ':'
  SWAYSOCK=1 TERMINAL=foot lib terminal_run ssh nas
  assert_equal "$(calls swaymsg)" 'exec foot -e ssh nas'
}

# Secrets in the clipboard

# A clipboard in a file, with a cliphist that has an entry per file and lists
# them as the real one does: 100 characters, and spaces squeezed
# Usage: desktop [an option that wl-copy has besides --clear]
desktop() {
  export WL_COPY_OPTIONS=${1:-} BOARD=$PWD/board HISTORY=$PWD/history
  mkdir "$HISTORY"
  stub wl-copy <<'EOS'
case ${1:-} in
  --help) echo "Options: --clear $WL_COPY_OPTIONS"; exit ;;
  --clear) : > "$BOARD"; exit ;;
  --sensitive) [[ $WL_COPY_OPTIONS == *--sensitive* ]] || exit 1 ;;
esac
cat > "$BOARD"
[ "${1:-}" = --sensitive ] || cliphist store < "$BOARD"
EOS
  stub wl-paste 'cat "$BOARD"'
  stub cliphist <<'EOS'
cd "$HISTORY"
case $1 in
  store) cat > "$((100 + $(find . -type f | wc -l)))" ;;
  list)
    for f in $(printf '%s\n' * | sort -r); do
      printf '%s\t%s\n' "$f" "$(tr -s '[:space:]' ' ' < "$f" | cut -c1-100)"
    done
    ;;
  decode) read -r id _; cat "$id" ;;
  delete) while read -r id _; do rm "$id"; done ;;
esac
EOS
}

copy_secret() { printf '%s' "$1" | lib clip_secure 1; }

@test "clip_secure: takes any secret out of the history, and nothing else" {
  desktop
  printf 'a copy that mentions matt' | wl-copy
  local secret long
  long=$(printf 'long%.0s' {1..40})
  for secret in matt 'two  spaces' "$long" $'-----KEY\tA-----\nb  c\n\nd' '\n%s*$(x)'; do
    copy_secret "$secret"
    assert_equal "$(cat "$BOARD")" "$secret"
    assert_equal "$(cat "$HISTORY"/*)" 'a copy that mentions matt'
  done
}

@test "clip_secure: never gives a secret to the history when wl-copy can mark it" {
  desktop --sensitive
  copy_secret hunter2
  assert_equal "$(cat "$BOARD")" hunter2
  run ! grep -x store <<< "$(calls cliphist)"
}

@test "clip_secure: keeps the secret out of the arguments of commands" {
  desktop
  copy_secret hunter2
  run ! grep -r hunter2 "$STUBS" --include '*.calls'
}

@test "clip_secure: clears the clipboard after the delay" {
  desktop
  copy_secret hunter2
  assert_equal "$(cat "$BOARD")" hunter2
  wait_for test ! -s "$BOARD"
}

@test "clip_secure: leaves what was copied since" {
  desktop
  copy_secret hunter2
  printf 'copied since' | wl-copy
  # The timer reads the clipboard once it is over
  wait_for test -s "$STUBS/wl-paste.calls"
  sleep 0.2
  assert_equal "$(cat "$BOARD")" 'copied since'
}
