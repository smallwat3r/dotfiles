#!/usr/bin/env bats
# The prompt and the functions of the zsh config

load helper

# The git segment of the prompt in a directory
prompt_in() {
  zsh -f -c 'source "$1/home/.zsh/core/30-prompt.zsh"; cd "$2" && __prompt_precmd
    print -r -- "$__ps_git"' zsh "$ROOT" "$1"
}

commit() { git -C "$1" add -A && git -C "$1" commit -qm "${2:-base}"; }

@test "prompt: shows the branch, a change and a pause" {
  git init -q repo && echo a > repo/f && commit repo
  [[ $(prompt_in repo) == *'(main~)'* ]]
  echo b > repo/f
  [[ $(prompt_in repo) == *'(main*~)'* ]]
  commit repo 'PAUSED: later'
  [[ $(prompt_in repo) == *'[PAUSED]'*'(main~)'* ]]
}

@test "prompt: runs no command of a bare repository inside a clone" {
  git init -q origin && mkdir -p origin/docs/{objects,refs}
  touch origin/docs/{objects,refs}/.keep
  echo 'ref: refs/heads/main' > origin/docs/HEAD
  cat > origin/docs/config <<EOS
[core]
	repositoryformatversion = 0
	bare = false
	worktree = .
	fsmonitor = "touch $PWD/ran; false"
EOS
  commit origin
  git clone -q "file://$PWD/origin" clone
  prompt_in clone/docs
  [ ! -e ran ]
}

@test "prompt: runs no fsmonitor of a repository that comes with one" {
  git init -q repo && echo a > repo/f && commit repo
  git -C repo config core.fsmonitor "touch $PWD/ran; false"
  [[ $(prompt_in repo) == *'(main~)'* ]]
  [ ! -e ran ]
}

@test "timezsh: leaves no variable behind" {
  run -0 zsh -f -c 'fpath=("$1/home/.zsh/functions"); autoload -U timezsh
    zsh() { :; }
    timezsh 2 >/dev/null
    for v in runs total_ms i start end delta_ms; do
      (( ${(P)+v} )) && print "$v"
    done; true' zsh "$ROOT"
  [ -z "$output" ]
}
