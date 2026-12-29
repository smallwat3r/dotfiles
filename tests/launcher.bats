#!/usr/bin/env bats
# The clipboard of launcher.sh, which holds passwords

load helper

# A clipboard in a file, with a cliphist that has an entry per file and shows
# them as the real one does: 100 characters, and spaces squeezed
# Usage: desktop [option that wl-copy has besides --clear]
desktop() {
  export WL_COPY_OPTIONS=${1:-}
  export BOARD=$BATS_TEST_TMPDIR/board HISTORY=$BATS_TEST_TMPDIR/history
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
  stub wl-paste <<'EOS'
cat "$BOARD"
EOS
  stub cliphist <<'EOS'
case $1 in
  store) touch "$HISTORY.stored"; cat > "$HISTORY/$(( $(find "$HISTORY" -type f | wc -l) + 100 ))" ;;
  list)
    for f in $(ls -r "$HISTORY"); do
      printf '%s\t%s\n' "$f" "$(tr -s '[:space:]' ' ' < "$HISTORY/$f" | cut -c1-100)"
    done
    ;;
  decode) read -r id _; cat "$HISTORY/$id" ;;
  delete) while read -r id _; do rm "$HISTORY/$id"; done ;;
esac
EOS
}

# Copy a secret as the launchers do. Without fd 3, bats would wait for the timer.
copy_secret() {
  printf '%s' "$1" |
    bash -c 'set -euo pipefail; . "$HOME/.local/lib/launcher.sh"; clip_secure 1' 3>&-
}

@test "clip_secure: takes any secret out of the history, and nothing else" {
  desktop
  printf 'a copy that mentions matt' | wl-copy
  local secret
  for secret in matt 'two  spaces' "$(printf 'long%.0s' {1..40})" $'-----KEY\tA-----\nb  c\n\nd' '\n%s*$(x)'; do
    copy_secret "$secret"
    [ "$(cat "$BOARD")" = "$secret" ]
    [ "$(cat "$HISTORY"/*)" = 'a copy that mentions matt' ]
  done
}

@test "clip_secure: never gives a secret to the history when wl-copy can mark it" {
  desktop --sensitive
  copy_secret hunter2
  [ "$(cat "$BOARD")" = hunter2 ]
  [ ! -e "$HISTORY.stored" ]
}

@test "clip_secure: clears the clipboard after the delay" {
  desktop
  copy_secret hunter2
  sleep 1.5
  [ ! -s "$BOARD" ]
}

@test "clip_secure: leaves what was copied since" {
  desktop
  copy_secret hunter2
  printf 'copied since' | wl-copy
  sleep 1.5
  [ "$(cat "$BOARD")" = 'copied since' ]
}
