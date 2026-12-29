#!/usr/bin/env bats
# git-credential-pass, which hands the passwords of pass to git

load ../helper

setup() {
  common_setup
  stub pass <<'EOS'
case $2 in
  git/example.com) printf 's3cret\nusername: me\n' ;;
  git/example.com:8443) printf 'username: me\n\ntoken\n' ;;
  git/no-user) echo s3cret ;;
  *) exit 1 ;;
esac
EOS
}

# Usage: credential protocol host [operation]
credential() {
  printf 'protocol=%s\nhost=%s\n\n' "$1" "$2" | "$BIN/git-credential-pass" "${3:-get}"
}

@test "git-credential-pass: answers for https" {
  run -0 credential https example.com
  assert_output $'username=me\npassword=s3cret'
}

@test "git-credential-pass: takes a port, and the lines in any order" {
  run -0 credential https example.com:8443
  assert_output $'username=me\npassword=token'
}

@test "git-credential-pass: gives a password without a user name" {
  run -0 credential https no-user
  assert_output password=s3cret
}

@test "git-credential-pass: never answers for http" {
  run -1 credential http example.com
  assert_output --partial 'not sending the password of example.com over http'
  assert_equal "$(calls pass)" ''
}

@test "git-credential-pass: refuses a host that is a path" {
  local host
  for host in ../example.com a/b 'a\b' ..; do
    run -1 credential https "$host"
  done
  assert_equal "$(calls pass)" ''
}

@test "git-credential-pass: fails without an entry" {
  run -1 credential https unknown
  assert_output ''
}

@test "git-credential-pass: ignores store and erase" {
  run -0 credential https example.com store
  run -0 credential https example.com erase
  assert_equal "$(calls pass)" ''
}
