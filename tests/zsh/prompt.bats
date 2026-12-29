#!/usr/bin/env bats

load helper

setup() {
  zsh_setup
  git init -q repo
  echo a > repo/f
  commit repo
}

commit() { git -C "$1" add -A && git -C "$1" commit -qm "${2:-base}"; }

# A segment of the prompt in a directory, after some code
# Usage: segment name directory [code]
segment() {
  zsh -f -c 'source ~/.zsh/core/30-prompt.zsh
    cd "$2" && eval "$3"
    __prompt_precmd
    print -r -- "${(P)1}"' zsh "__ps_$1" "$2" "${3:-}"
}

@test "prompt: shows the branch, a change and a pause" {
  assert_equal "$(segment git repo)" '%F{yellow} (main~)%f '
  echo b > repo/f
  assert_equal "$(segment git repo)" '%F{yellow} (main*~)%f '
  commit repo 'PAUSED: later'
  assert_equal "$(segment git repo)" ' %B%F{198}%K{52}[PAUSED]%b%f%k%F{yellow} (main~)%f '
}

@test "prompt: shows nothing of git outside a repository" {
  assert_equal "$(segment git .)" ''
}

@test "prompt: does not read a branch name as an escape" {
  git -C repo switch -qc '%F{red}x'
  assert_equal "$(segment git repo)" '%F{yellow} (%%F{red}x~)%f '
}

@test "prompt: shows the status, the tag and the project of a venv" {
  assert_equal "$(segment err . '(exit 3)')" '%F{red}?3 '
  assert_equal "$(segment err . true)" ''
  assert_equal "$(segment tag . 'tag prod')" '%B%F{87}%K{20}[PROD]%b%f%k '
  assert_equal "$(segment venv . 'VIRTUAL_ENV=/x/blog/.venv')" 'venv(blog) '
  assert_equal "$(segment venv . 'VIRTUAL_ENV=/x/tools')" 'venv(tools) '
}

@test "prompt: says how long a command took" {
  local seconds took
  while read -r seconds took; do
    run -0 zsh -f -c 'source ~/.zsh/core/30-prompt.zsh
      __prompt_timer_start=$(( EPOCHREALTIME - $1 ))
      __prompt_timer_precmd
      __prompt_timer_precmd || true' zsh "$seconds"
    assert_output --partial "] took $took"
    # Once, an empty line reports nothing
    assert_equal "$(wc -l <<< "$output")" 1
  done <<< $'0.25 25\n5 5.0\n65 1m5s\n3725 1h2m5s'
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
  segment git clone/docs
  [ ! -e ran ]
}

@test "prompt: runs no fsmonitor of a repository that comes with one" {
  git -C repo config core.fsmonitor "touch $PWD/ran; false"
  assert_equal "$(segment git repo)" '%F{yellow} (main~)%f '
  [ ! -e ran ]
}
