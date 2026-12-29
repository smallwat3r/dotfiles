# SSH helpers

has ssh || return

# A tmux on the host puts its cursor in the title, by which the local one knows
# that it is there (see tmux.conf). It stays when the connection ends, clear it
# to get the local cursor and prefix back.
_ssh_clear_title() {
  [[ -n $TMUX && -t 1 ]] && print -n '\e]2;\a'
}

# When a host legitimately regenerates its key, ssh refuses with
# "REMOTE HOST IDENTIFICATION HAS CHANGED". This catches that, and
# on confirmation drops the stale known_hosts entry and reconnects,
# where ssh prompts for the new fingerprint as usual. Any other
# failure is passed through untouched.
ssh() {
  # nomultios, or zsh would copy stdout into the pipe as well as fd 3.
  # localtraps so the cleanup trap does not leak into the shell.
  setopt localoptions nomultios localtraps
  local err host rc
  # Remote hosts have no terminfo for Emacs's Eat terminal
  [[ $TERM == eat-* ]] && local -x TERM=xterm-256color
  err=$(mktemp)
  trap 'rm -f "$err"' EXIT
  { command ssh "$@" 2>&1 >&3 | tee "$err" >&2; } 3>&1
  rc=${pipestatus[1]}
  _ssh_clear_title
  host=$(awk '/^Host key for .* has changed/ {print $4}' "$err")
  if [[ -n $host ]] && read -q "?Forget stored key for $host and reconnect? [y/N] "; then
    echo
    ssh-keygen -R "$host" && command ssh "$@"
    rc=$?
    _ssh_clear_title
  fi
  return $rc
}

# Open tmux on a remote host over mosh, in the session given or in main, made
# when missing. -D detaches its other clients, as mosh keeps the one of a closed
# Termux on the host forever.
# Usage: msh nas [session]
if has mosh; then
  msh() {
    [[ -n $1 ]] || { echo 'Usage: msh [user@]host [session]' >&2; return 1; }
    # The terminal of mosh has no size in pixels. tmux asks for it, and holds
    # Escape for 500ms until the answer, which mosh never gives. With any size
    # set beforehand it does not ask, and mosh keeps it when the window resizes.
    # TIOCGWINSZ and TIOCSWINSZ of Linux, elsewhere or without perl Escape is
    # just slow
    local set_pixels='
      $size = pack("S4", (0) x 4);
      ioctl(STDIN, 0x5413, $size) or exit;
      ioctl(STDIN, 0x5414, pack("S4", (unpack("S4", $size))[0, 1], (10000) x 2));
    '
    # mosh draws what is typed before the host answers, but only on a slow link:
    # on a fast one each key waits for the answer. Always do it, over what is
    # there, as inserting it moves what is on the right, such as another window.
    # Not with --predict-overwrite, the mosh of Termux does not have it
    MOSH_PREDICTION_OVERWRITE=yes mosh --predict=always "$1" -- sh -c \
      'perl -e "$1" 2>/dev/null; exec tmux new-session -A -D -s "$2"' \
      sh "$set_pixels" "${2:-main}"
    local rc=$?
    _ssh_clear_title
    return $rc
  }
  compdef _ssh_hosts msh
fi
