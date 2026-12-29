# shellcheck shell=bash
# Shared by the tests. Each file loads it and calls common_setup from its setup.
#
# There is a file per script, in directories that follow those of the
# repository. A test gets a home and directories of its own to work in, and never
# reaches the desktop, the network, a device or root: what would is a stub, and
# fails the test when it is called without one.

bats_require_minimum_version 1.5.0

ROOT=$(cd "${BASH_SOURCE[0]%/*}/.." && pwd)
# shellcheck disable=SC2034  # for the tests
BIN=$ROOT/home/.local/bin
# The real one, clipboard has a stub of it
SLEEP=$(command -v sleep)

OFF_LIMITS=(cliphist curl docker emacs emacsclient fzf gpg notify-send pass
  ping pkill rbw slurp ssh sudo swaymsg systemctl wl-copy wl-paste ykman)

common_setup() {
  export HOME=$BATS_TEST_TMPDIR/home STUBS=$BATS_TEST_TMPDIR/stubs
  export TMPDIR=$BATS_TEST_TMPDIR/tmp
  mkdir -p "$HOME/.local" "$STUBS" "$TMPDIR"
  ln -s "$ROOT/home/.local/lib" "$HOME/.local/lib"
  ln -s "$ROOT/home/.zsh" "$HOME/.zsh"

  export PATH=$STUBS:$PATH
  local name
  for name in "${OFF_LIMITS[@]}"; do
    stub "$name" 'echo "not stubbed: ${0##*/} $*" >&2; exit 97'
  done

  # Nothing of the session the tests are run from
  unset DISPLAY WAYLAND_DISPLAY SWAYSOCK SSH_CONNECTION TMUX INSIDE_EMACS TERMINAL
  unset XDG_CACHE_HOME XDG_CONFIG_HOME XDG_DATA_HOME VIRTUAL_ENV GNUPGHOME

  # The git config of this repository, without what needs a key or ~/dotfiles
  export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=$ROOT/home/.config/git/config
  export GIT_CONFIG_COUNT=3
  export GIT_CONFIG_KEY_0=commit.gpgsign GIT_CONFIG_VALUE_0=false
  export GIT_CONFIG_KEY_1=init.templateDir GIT_CONFIG_VALUE_1=
  export GIT_CONFIG_KEY_2=core.editor GIT_CONFIG_VALUE_2=true

  cd "$BATS_TEST_TMPDIR" || return
}

# Stubs

# Put a command first on PATH. Its script is the second argument or stdin, and
# its calls are recorded.
# Usage: stub name [script]
stub() {
  {
    printf '%s\n' '#!/usr/bin/env bash' 'printf "%s\n" "$*" >> "$0.calls"'
    if (($# > 1)); then printf '%s\n' "$2"; else cat; fi
  } > "$STUBS/$1"
  chmod +x "$STUBS/$1"
}

# The arguments a stub was called with, a line per call
# Usage: calls name
calls() { [ ! -e "$STUBS/$1.calls" ] || cat "$STUBS/$1.calls"; }

# An fzf that picks, on each call, the line that has the next of these texts. It
# is cancelled when there is none left. What it was offered is in offered.1, ...
# Usage: picks [text...]
picks() {
  printf '%s\n' "$@" > "$BATS_TEST_TMPDIR/picks"
  stub fzf <<'EOS'
n=$(wc -l < "$0.calls")
cat > "$BATS_TEST_TMPDIR/offered.$n"
text=$(sed -n "${n}p" "$BATS_TEST_TMPDIR/picks")
[ -n "$text" ] || exit 130
grep -m1 -xF -e "$text" "$BATS_TEST_TMPDIR/offered.$n" ||
  grep -m1 -F -e "$text" "$BATS_TEST_TMPDIR/offered.$n"
EOS
}

# A clipboard in a file, whose timer never ends
clipboard() {
  export BOARD=$BATS_TEST_TMPDIR/board
  stub wl-copy '[ "${1:-}" = --help ] || cat > "$BOARD"'
  stub sleep 'exit 1'
  rm -f "$STUBS/cliphist"
}

# Scripts

# Print a script with paths it has fixed replaced
# Usage: with_path script from to [from to...]
with_path() {
  local text from
  text=$(< "$1")
  shift
  while (($#)); do
    from=$1
    [[ $text == *"$from"* ]] || { echo "$from is not in the script" >&2; return 1; }
    text=${text//"$from"/"$2"}
    shift 2
  done
  printf '%s\n' "$text"
}

# Wait for what a script leaves running behind it
# Usage: wait_for command [args...]
wait_for() {
  local _
  for _ in {1..50}; do
    if "$@"; then return; fi
    "$SLEEP" 0.1
  done
  echo "gave up waiting for: $*" >&2
  return 1
}

# Assertions, named as those of bats-assert

# Usage: assert_equal actual expected
assert_equal() {
  [ "$1" = "$2" ] || { printf 'expected: %s\nactual:   %s\n' "${2@Q}" "${1@Q}" >&2; return 1; }
}

# The output of run, in full or a part of it, and its errors with
# --separate-stderr
# Usage: assert_output|assert_stderr [--partial] expected
# shellcheck disable=SC2154  # set by run
assert_output() { assert_text "$output" "$@"; }
# shellcheck disable=SC2154
assert_stderr() { assert_text "$stderr" "$@"; }

# Usage: assert_text actual [--partial] expected
assert_text() {
  if [ "$2" != --partial ]; then
    assert_equal "$1" "$2"
  elif [[ $1 != *"$3"* ]]; then
    printf 'expected in the output: %s\noutput: %s\n' "$3" "$1" >&2
    return 1
  fi
}

# Usage: refute_output --partial unexpected
refute_output() {
  [[ $output != *"$2"* ]] || {
    printf 'not expected in the output: %s\noutput: %s\n' "$2" "$output" >&2
    return 1
  }
}
