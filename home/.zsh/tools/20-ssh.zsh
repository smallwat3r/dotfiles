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
  # The path is put in now, zsh runs the trap once the locals are gone
  trap "rm -f ${(q)err}" EXIT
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

# The address on a remote host of a container, or of the claude-airlock session of
# a project, which ends in -default when Emacs started it. The .capture container
# of a session holds its network, when it has one.
_ssh_container_ip() {
  local -a names=({claude-$2,claude-$2-default,$2}{,.capture})
  ssh "$1" "docker inspect -f \
    '{{range .NetworkSettings.Networks}}{{println .IPAddress}}{{end}}' \
    $names 2>/dev/null" | grep -m1 '^[0-9]'
}

# Open ports of a remote host on localhost, to see its dev servers in the browser
# here, as mosh forwards none. NAME:PORT is a port inside a container, or in the
# claude-airlock session of a project, where the server listens on 0.0.0.0.
# Not with tailscale serve: the browser sends the cookies of the claude-airlock
# dashboard to every port of the name it is served at.
# Usage: fwd pocket4 8000 [5173 ...]
#        fwd pocket4 blog:8000
fwd() {
  local usage='Usage: fwd [user@]host [name:]port...'
  (( $# > 1 )) || { echo $usage >&2; return 1; }
  local host=$1 spec name port target
  local -a forwards urls
  shift
  for spec; do
    port=${spec##*:}
    name=${${spec%$port}%:}
    target=localhost
    # The name ends up in a command on the host
    [[ $port == <-> && $name != *[^[:alnum:]_.-]* ]] \
      || { echo $usage >&2; return 1; }
    if [[ -n $name ]]; then
      target=$(_ssh_container_ip "$host" "$name") \
        || { echo "Could not find $name on $host" >&2; return 1; }
    fi
    forwards+=(-L "$port:$target:$port")
    urls+=("http://localhost:$port")
  done
  print -l $urls 'Ctrl-C to stop'
  # On a connection of its own, a shared one keeps the ports open after Ctrl-C
  ssh -N -o ControlPath=none -o ExitOnForwardFailure=yes $forwards "$host"
}
compdef _ssh_hosts fwd
