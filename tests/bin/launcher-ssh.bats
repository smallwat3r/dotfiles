#!/usr/bin/env bats

load ../helper

setup() {
  common_setup
  export SWAYSOCK=1
  stub swaymsg ':'
  stub tmux ':'
  mkdir "$HOME/.ssh"
  cat > "$HOME/.ssh/config" <<'EOS'
Host github.com
  User git
Host pocket3 pocket4
  Hostname %h-fedora
Host nas *.lan !x
  User pi
host nas
  HostName nas.local
Host nas
  Hostname late.local
Match user me
  Hostname match.local
EOS
}

@test "launcher-ssh: lists each host once, with its first host name" {
  picks
  "$BIN/launcher-ssh"
  assert_equal "$(cut -f2 offered.1)" 'github.com
pocket3 (pocket3-fedora)
pocket4 (pocket4-fedora)
nas (nas.local)'
}

@test "launcher-ssh: connects to the host in tmux" {
  picks 'nas (nas.local)'
  "$BIN/launcher-ssh"
  assert_equal "$(calls swaymsg)" 'exec foot -e tmux new-session ssh nas'
}

@test "launcher-ssh: fails without a config" {
  rm "$HOME/.ssh/config"
  run -1 "$BIN/launcher-ssh"
  assert_output 'No SSH config files found'
}
