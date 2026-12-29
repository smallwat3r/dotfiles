#!/usr/bin/env bats
# The helpers for Python, GPG, tmux and Docker

load helper

setup() { zsh_setup; }

@test "avenv: activates the nearest venv up the tree" {
  mkdir -p project/{.venv/bin,src/pkg}
  echo 'VIRTUAL_ENV=active' > project/.venv/bin/activate
  run -0 --separate-stderr in_zsh 'cd project/src/pkg && avenv && print $VIRTUAL_ENV'
  assert_output "Activating virtualenv from $PWD/project/.venv
active"
}

@test "vrun: runs nothing without a venv" {
  run -1 --separate-stderr in_zsh 'vrun touch ran'
  assert_stderr --partial 'No .venv found'
  [ ! -e ran ]
}

@test "with-pypi: gives the token to the command alone" {
  stub pass 'printf "%s\n" token user'
  stub publish 'echo "$UV_PUBLISH_TOKEN"'
  run -0 --separate-stderr in_zsh 'with-pypi publish; print "after:$UV_PUBLISH_TOKEN"'
  assert_output $'token\nafter:'
}

@test "gpg-send-subkeys: sends the keys within the tailnet only" {
  stub gpg 'echo "$*"'
  stub ssh 'cat >> received'
  local host
  for host in nas nas.example.com ts.smallwat3r.com nas.ts.smallwat3r.com.evil.com; do
    run -1 in_zsh 'gpg-send-subkeys "$1" me' "$host"
  done
  assert_equal "$(calls gpg)" ''
  in_zsh 'gpg-send-subkeys nas.ts.smallwat3r.com me'
  assert_equal "$(cat received)" '--armor --export-secret-subkeys me
--export-ownertrust'
}

@test "ta: attaches, or switches from inside tmux" {
  stub tmux '[ "$1" != has-session ]'
  in_zsh 'ta; TMUX=1 ta work'
  assert_equal "$(calls tmux)" 'new-session -A -s main
has-session -t =work
new-session -d -s work
switch-client -t =work'
}

@test "dstop: stops all the containers, when there are some" {
  stub docker '[ "$1" != ps ] || cat ids'
  touch ids
  run -0 --separate-stderr in_zsh dstop
  assert_output 'No running containers'
  printf 'a1\nb2\n' > ids
  in_zsh dstop
  assert_equal "$(calls docker | tail -n 1)" 'stop a1 b2'
}
