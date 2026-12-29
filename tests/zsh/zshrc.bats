#!/usr/bin/env bats

load helper

setup() { zsh_setup; }

@test ".zshrc: loads without a message" {
  # The scripts of fzf set the options back, one of which needs a terminal
  run -0 in_zsh "echo loaded"
  assert_equal "$(grep -v "can't change option: zle" <<< "$output")" loaded
}

@test ".zshrc: has every function of the functions directory" {
  local names
  names=$(ls "$ROOT/home/.zsh/functions")
  # shellcheck disable=SC2086  # a word per name
  run -0 --separate-stderr in_zsh 'whence -w "$@"' $names
  # shellcheck disable=SC2086
  assert_output "$(printf '%s: function\n' $names)"
}

@test ".zshrc: has a g<alias> for each alias of git, and no other" {
  in_zsh 'for name in ${(k)aliases}; do print -r -- "$name=$aliases[$name]"; done' |
    grep -x 'g\(..*\)=git \1' | sort > aliases
  git config --file "$ROOT/home/.config/git/config" --name-only --get-regexp '^alias\.' |
    sed 's/^alias\.\(.*\)/g\1=git \1/' | sort > expected
  [ -s expected ]
  diff expected aliases
}

@test ".zshrc: turns three dots into ../.." {
  run -0 --separate-stderr in_zsh 'LBUFFER="cd "
    repeat 4 __rationalise-dot
    print -r -- $LBUFFER'
  assert_output 'cd ../../..'
}
