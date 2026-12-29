#!/usr/bin/env bats
# The aliases of the git config

load ../helper

setup() { common_setup; }

# Leave a merge in conflict on top, sub/f and "sub/a b", in repo or in wt, a
# linked worktree of it, and go there
# Usage: conflict repo|wt
conflict() {
  local f files=(top sub/f 'sub/a b')
  git init -q repo
  cd repo || return
  mkdir sub
  for f in "${files[@]}"; do echo base > "$f"; done
  git add -A
  git commit -qm base
  git checkout -qb other
  for f in "${files[@]}"; do echo theirs > "$f"; done
  git commit -qam other
  git checkout -q main
  for f in "${files[@]}"; do echo ours > "$f"; done
  git commit -qam main
  git worktree add -q ../wt -b wt
  cd "../$1" || return
  run ! git merge other
}

unmerged() { git diff --name-only --diff-filter=U; }

# Usage: repo_with_commit message
repo_with_commit() {
  git init -q repo
  cd repo || return
  echo a > f
  git add f
  git commit -qm "$1"
}

@test "git ours, theirs: take the paths that git conflicts prints" {
  conflict repo
  cd sub
  assert_equal "$(git conflicts)" $'a b\nf'
  git ours f
  git theirs 'a b'
  assert_equal "$(cat f 'a b')" $'ours\ntheirs'
  assert_equal "$(unmerged)" top
}

@test "git ours, theirs: work in a linked worktree" {
  conflict wt
  cd sub
  git theirs f 'a b' ../top
  assert_equal "$(cat f 'a b' ../top)" $'theirs\ntheirs\ntheirs'
  assert_equal "$(unmerged)" ''
}

@test "git ours: fails on a path that is not there" {
  conflict repo
  run ! git ours nope
}

@test "git pause, resume: put the changes away and back" {
  repo_with_commit base
  echo b > f
  git pause
  assert_equal "$(git last-commit-msg)" "PAUSED: Use 'git resume' to continue working."
  git resume
  assert_equal "$(git last-commit-msg)" base
  assert_equal "$(git status --short)" ' M f'
}

@test "git resume: leaves another commit alone" {
  repo_with_commit base
  echo b > f
  git commit -qam work
  run -1 git resume
  assert_equal "$(git last-commit-msg)" work
}

@test "git cob: creates a branch, or goes to it" {
  repo_with_commit base
  git cob topic
  git checkout -q main
  git cob topic
  assert_equal "$(git branch --show-current)" topic
}
