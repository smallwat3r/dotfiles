#!/usr/bin/env bats
# git-sign-unpushed, which rewrites the commits that are not pushed

load ../helper

setup() {
  common_setup
  git init -q repo
  cd repo || return
  git commit -q --allow-empty -m pushed
  git branch pushed
  git commit -q --allow-empty -m one
  git commit -q --allow-empty -m two
  stub gpg-git <<'EOS'
cat >/dev/null
[ ! -e "$BATS_TEST_TMPDIR/no-key" ] || exit 1
echo '[GNUPG:] SIG_CREATED ' >&2
printf -- '-----BEGIN PGP SIGNATURE-----\n\nx\n-----END PGP SIGNATURE-----\n'
EOS
}

signed() { git cat-file commit "$1" | grep -c '^gpgsig'; }

@test "git-sign-unpushed: signs each commit after the base once" {
  run -0 "$BIN/git-sign-unpushed" pushed
  assert_output --partial 'Signed 2 commit(s)'
  assert_equal "$(git log --format=%s pushed..)" $'two\none'
  assert_equal "$(signed HEAD) $(signed HEAD~1)" '1 1'
  assert_equal "$(calls gpg-git | wc -l)" 2
}

@test "git-sign-unpushed: puts the branch back when signing fails" {
  local before
  before=$(git rev-parse HEAD)
  touch "$BATS_TEST_TMPDIR/no-key"
  run -1 "$BIN/git-sign-unpushed" pushed
  assert_equal "$(git rev-parse HEAD) $(git branch --show-current)" "$before main"
  [ ! -d .git/rebase-merge ]
}

@test "git-sign-unpushed: has nothing to do when all is pushed" {
  run -0 "$BIN/git-sign-unpushed" HEAD
  assert_output --partial 'Nothing to sign'
}

@test "git-sign-unpushed: asks for a base without an upstream" {
  run -1 "$BIN/git-sign-unpushed"
  assert_output --partial 'pass a base explicitly'
}
