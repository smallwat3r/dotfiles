#!/usr/bin/env bats

load helper

setup() {
  zsh_setup
  mkdir -p "$HOME/code"
}

# What is highlighted in a command line
highlight() {
  in_zsh 'BUFFER=$1; __syntax_hl; print -rl -- $region_highlight' "$1" 2> /dev/null
}

@test "syntax highlighting: marks a command that does not exist" {
  assert_equal "$(highlight 'nope -x')" '0 4 fg=red,bold'
  assert_equal "$(highlight '  A=1 B=2 nope')" '10 14 fg=red,bold'
  assert_equal "$(highlight './nope')" '0 6 fg=red,bold'
  assert_equal "$(highlight '~nope')" '0 5 fg=red,bold'
}

@test "syntax highlighting: leaves what can run, or cannot be judged" {
  local line
  # shellcheck disable=SC2088  # as typed
  for line in 'cat -n' 'g st' 'if true' "$HOME" '~/code' code '$EDITOR f' '(cat)' 'cat|wc'; do
    assert_equal "$(highlight "$line")" ''
  done
}

@test "syntax highlighting: marks the strings, once closed" {
  assert_equal "$(highlight "echo 'a \" b' \"c ' d\" 'e")" '5 12 fg=yellow
13 20 fg=yellow'
}

@test "syntax highlighting: marks sudo and rm" {
  assert_equal "$(highlight ' sudo ls')" '1 5 fg=164,bold'
  assert_equal "$(highlight 'rm -r x')" '0 7 fg=90,bold'
}
