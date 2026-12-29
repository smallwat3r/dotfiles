#!/usr/bin/env bats
# git-credential-pass and the aliases of the git config

load helper

credential() {
  stub pass <<'EOS'
[ "$*" = "show git/example.com" ] || exit 1
printf 's3cret\nusername: me\n'
EOS
  printf 'protocol=%s\nhost=%s\n\n' "$1" "$2" | "$BIN/git-credential-pass" get
}

@test "git-credential-pass: answers for https" {
  run -0 credential https example.com
  [ "$output" = $'username=me\npassword=s3cret' ]
}

@test "git-credential-pass: never answers for http" {
  run -1 credential http example.com
  [[ $output != *s3cret* ]]
}

@test "git-credential-pass: refuses a host that is a path" {
  run -1 credential https ../example.com
  run -1 credential https a/b
}

# A merge that left top, sub/f and "sub/a b" in conflict, in repo/ or in wt/, a
# linked worktree of it
conflict() {
  local f files=(top sub/f 'sub/a b')
  git init -q repo && cd repo && mkdir sub
  for f in "${files[@]}"; do echo base > "$f"; done
  git add -A && git commit -qm base
  git checkout -qb other
  for f in "${files[@]}"; do echo theirs > "$f"; done
  git commit -qam other
  git checkout -q main
  for f in "${files[@]}"; do echo ours > "$f"; done
  git commit -qam main
  git worktree add -q ../wt -b wt
  cd "../$1" || return
  run git merge other
}

unmerged() { git diff --name-only --diff-filter=U; }

@test "git ours and theirs: take the paths of a subdirectory, with spaces" {
  conflict repo
  cd sub
  git ours f
  git theirs 'a b'
  [ "$(cat f)" = ours ]
  [ "$(cat 'a b')" = theirs ]
  [ "$(unmerged)" = top ]
}

@test "git ours and theirs: work in a linked worktree" {
  conflict wt
  cd sub
  git theirs f 'a b' ../top
  [ "$(cat f 'a b' ../top | sort -u)" = theirs ]
  [ -z "$(unmerged)" ]
}

@test "git ours: fails on a path that is not there" {
  conflict repo
  run ! git ours nope
}
