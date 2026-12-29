#!/usr/bin/env bats

load helper

setup() { zsh_setup; }

@test "ssh: passes the output, the errors and the status on" {
  stub ssh 'echo out; echo err >&2; exit 3'
  run -3 --separate-stderr in_zsh 'ssh nas uptime'
  assert_output out
  assert_stderr --partial err
  assert_equal "$(calls ssh)" 'nas uptime'
}

@test "ssh: leaves no temporary file" {
  stub ssh 'echo err >&2'
  run -0 in_zsh 'ssh nas'
  assert_equal "$(ls "$TMPDIR")" ''
}

@test "ssh: forgets the key of a host that changed only when told to" {
  stub ssh 'echo "Host key for [nas]:2222 has changed and you have requested strict checking." >&2; exit 255'
  stub ssh-keygen ':'
  run -255 in_zsh 'read() { return 1 }; ssh nas'
  assert_equal "$(calls ssh-keygen)" ''
  run -255 in_zsh 'read() { return 0 }; ssh nas'
  assert_equal "$(calls ssh-keygen)" '-R [nas]:2222'
}

@test "fwd: opens the ports of the host and of its containers" {
  stub ssh '[[ $* != *"docker inspect"* ]] || printf "\n172.17.0.2\n"'
  run -0 --separate-stderr in_zsh 'fwd me@nas 8000 blog:5173'
  assert_output 'http://localhost:8000
http://localhost:5173
Ctrl-C to stop'
  assert_equal "$(calls ssh | tail -n 1)" '-N -o ControlPath=none -o ExitOnForwardFailure=yes -L 8000:localhost:8000 -L 5173:172.17.0.2:5173 me@nas'
}

@test "fwd: sends no name to the host that is more than one" {
  local spec
  for spec in 'a;reboot:80' '$(reboot):80' 'a b:80' blog:http blog; do
    run -1 --separate-stderr in_zsh 'fwd nas "$1"' "$spec"
    assert_stderr --partial 'Usage: fwd [user@]host [name:]port...'
  done
  assert_equal "$(calls ssh)" ''
}

@test "fwd: says when there is no such container" {
  stub ssh 'exit 1'
  run -1 --separate-stderr in_zsh 'fwd nas blog:80'
  assert_stderr --partial 'Could not find blog on nas'
}

@test "msh: opens the session on the host" {
  # Run what mosh would run there
  stub mosh 'while [ "$1" != -- ]; do shift; done; shift; exec "$@"'
  stub tmux ':'
  in_zsh 'msh nas; msh nas "my work"'
  assert_equal "$(calls tmux)" 'new-session -A -D -s main
new-session -A -D -s my work'
}
