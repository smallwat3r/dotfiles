#!/usr/bin/env bats

load ../helper

# A daemon that runs, and has a window when the file "window" is there
setup() {
  common_setup
  touch running
  stub uname 'echo Linux'
  stub tty 'echo /dev/null'
  stub emacs 'touch running'
  stub emacsclient <<'EOS'
case "$*" in
  "-e (progn)") [ -e running ] ;;
  -e*) [ -e window ] && echo t || echo nil ;;
esac
EOS
}

# What emacsclient was started with last
opened() { calls emacsclient | tail -n 1; }

@test "ec: opens a window, or uses the one there is" {
  "$BIN/ec" a.txt
  assert_equal "$(opened)" '-c -n a.txt'
  touch window
  "$BIN/ec" a.txt 'b c.txt'
  assert_equal "$(opened)" '-n a.txt b c.txt'
}

@test "ec: stays in the terminal with -nw, over SSH and in PRoot" {
  "$BIN/ec" -nw a.txt
  assert_equal "$(opened)" '-nw a.txt'
  SSH_CONNECTION=1 "$BIN/ec" b.txt
  assert_equal "$(opened)" '-nw b.txt'
  stub uname 'echo 6.1-PRoot-Distro'
  "$BIN/ec" c.txt
  assert_equal "$(opened)" '-nw c.txt'
}

@test "ec: goes through tmux when the terminal belongs to another user" {
  stub tty 'echo /missing'
  stub tmux ':'
  "$BIN/ec" -nw a.txt
  assert_equal "$(calls tmux)" 'new-session emacsclient -nw a.txt'
}

@test "ec: shows the file in the current frame from a terminal of Emacs" {
  export INSIDE_EMACS=30.1,eat
  "$BIN/ec" a.txt
  assert_equal "$(opened)" '-n a.txt'
  "$BIN/ec" -nw a.txt
  assert_equal "$(opened)" a.txt
}

@test "ec: starts the daemon first" {
  rm running
  "$BIN/ec" a.txt
  assert_equal "$(calls emacs)" --daemon
  assert_equal "$(opened)" '-c -n a.txt'
}
