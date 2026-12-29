#!/usr/bin/env bats

load helper

setup() { zsh_setup; }

# Run code with the functions, which are loaded as .zshrc does
# Usage: with_functions code [args...]
with_functions() {
  zsh -f -c 'fpath=(~/.zsh/functions $fpath); autoload -U ~/.zsh/functions/*(:t)
    source ~/.zsh/core/05-helpers.zsh
    '"$1" zsh "${@:2}"
}

@test "take, cdf: go to a new directory, and to the one of a file" {
  run -0 with_functions 'take "a b/c" && print $PWD; cd ../..; cdf "a b/f" && print $PWD'
  assert_output "$PWD/a b/c
$PWD/a b"
}

@test "cr: goes to the root of the repository" {
  git init -q 'my repo' && mkdir -p 'my repo/a/b' && cd 'my repo/a/b'
  run -0 with_functions 'cr && print $PWD'
  assert_output "$BATS_TEST_TMPDIR/my repo"
}

@test "countchar: counts the characters, the most frequent first" {
  echo abbccc > file
  run -0 with_functions 'countchar file'
  assert_equal "$(tr -d ' ' <<< "$output")" $'3c\n2b\n1a'
  run -1 with_functions 'countchar missing'
  assert_output 'Usage: countchar <file>'
}

@test "pubkey: copies the public key" {
  clipboard
  run -1 with_functions pubkey
  assert_output 'No public key found in ~/.ssh'
  mkdir "$HOME/.ssh"
  echo private > "$HOME/.ssh/id_ed25519"
  echo public > "$HOME/.ssh/id_ed25519.pub"
  run -0 with_functions pubkey
  assert_equal "$(cat "$BOARD")" public
}

@test "timezsh: leaves no variable behind" {
  run -0 with_functions 'zsh() { :; }
    timezsh 2 >/dev/null
    for v in runs total_ms i start end delta_ms; do
      (( ${(P)+v} )) && print "$v"
    done; true'
  assert_output ''
}
