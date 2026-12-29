#!/usr/bin/env bats

load helper

setup() {
  zsh_setup
  mkdir -p "$HOME"/{.local/bin,go/bin,code/claude-airlock/bin}
}

@test ".zshenv: puts the directories of the user first, those that exist" {
  run -0 zsh -c 'print -l ${(M)path:#$HOME/*}'
  assert_output "$HOME/.local/bin
$HOME/code/claude-airlock/bin
$HOME/go/bin"
}

@test ".zshenv: keeps the order of the parent, such as a venv" {
  PATH=$PWD/venv/bin:$HOME/.local/bin:$HOME/go/bin:$PATH run -0 zsh -c 'print -l $path'
  assert_output --partial "$PWD/venv/bin
$HOME/.local/bin
$HOME/go/bin"
  assert_equal "$(sort <<< "$output" | uniq -d)" ''
}

@test ".zshenv: keeps a setting of claude-airlock given for one run" {
  CLAUDE_AIRLOCK_DOCKER_SOCKET=full run -0 zsh -c 'print $CLAUDE_AIRLOCK_DOCKER_SOCKET'
  assert_output full
}
