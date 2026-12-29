# shellcheck shell=bash
# Shared by the tests. Each one gets a home of its own, and stand-ins for the
# commands that need a desktop, a device, the network or root.

bats_require_minimum_version 1.5.0

ROOT=$(cd "${BATS_TEST_DIRNAME}/.." && pwd)
# shellcheck disable=SC2034  # for the tests
BIN=$ROOT/home/.local/bin

setup() {
  export HOME=$BATS_TEST_TMPDIR/home STUBS=$BATS_TEST_TMPDIR/stubs
  mkdir -p "$HOME/.local" "$STUBS"
  ln -s "$ROOT/home/.local/lib" "$HOME/.local/lib"
  export PATH=$STUBS:$PATH
  unset SWAYSOCK XDG_CACHE_HOME XDG_CONFIG_HOME XDG_DATA_HOME

  # The git config of this repository, without what needs a key or ~/dotfiles
  export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=$ROOT/home/.config/git/config
  export GIT_CONFIG_COUNT=3
  export GIT_CONFIG_KEY_0=commit.gpgsign GIT_CONFIG_VALUE_0=false
  export GIT_CONFIG_KEY_1=init.templateDir GIT_CONFIG_VALUE_1=
  export GIT_CONFIG_KEY_2=core.editor GIT_CONFIG_VALUE_2=true

  cd "$BATS_TEST_TMPDIR" || return
}

# Put a command first on PATH, its script comes on stdin
# Usage: stub name <<'EOS'
stub() {
  { echo '#!/usr/bin/env bash'; cat; } > "$STUBS/$1"
  chmod +x "$STUBS/$1"
}

# Print a script with one of the paths it has fixed replaced
# Usage: with_path script from to
with_path() {
  grep -qF "$2" "$1" || { echo "$2 is not in $1" >&2; return 1; }
  sed "s#$2#$3#g" "$1"
}

# Print a function of bootstrap.sh, which runs as soon as it is sourced
# Usage: bootstrap_function name
bootstrap_function() {
  grep -q "^$1() {" "$ROOT/bootstrap.sh" || { echo "no $1 in bootstrap.sh" >&2; return 1; }
  sed -n "/^$1() {/,/^}/p" "$ROOT/bootstrap.sh"
}
