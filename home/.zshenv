# ~/.zshenv

# Skip /etc/zsh* system configs
setopt no_global_rcs

: "${XDG_CONFIG_HOME:=$HOME/.config}"
export XDG_CONFIG_HOME

# Tailscale SSH leaves it unset, and without it emacsclient does not find the
# running Emacs, nor systemctl --user the services
if [[ -z $XDG_RUNTIME_DIR && -O /run/user/$UID ]]; then
  export XDG_RUNTIME_DIR=/run/user/$UID
fi

# use unique arrays for paths
typeset -U path

# Add directory to PATH if it exists and isn't already there
# Usage: path_add ~/.local/bin
path_add() {
  [[ -d $1 ]] && (( ${path[(Ie)$1]} == 0 )) && path+=("$1")
}

# Prepend directory to PATH (for overriding system commands)
# Usage: path_prepend ~/.npm-global/bin
path_prepend() {
  [[ -d $1 ]] && (( ${path[(Ie)$1]} == 0 )) && path=("$1" $path)
}

# Homebrew on macOS, Apple silicon then Intel. no_global_rcs skips
# /etc/zprofile, whose path_helper would put it there.
if [[ $OSTYPE == darwin* ]]; then
  for __dir in /usr/local/bin /opt/homebrew/sbin /opt/homebrew/bin; do
    path_prepend "$__dir"
  done
fi

# User bin dirs, the last one ends up first, as in 10-path.conf. Only added
# when missing so a parent shell's PATH keeps its order (an activated venv,
# sshd's environment). The session PATH itself comes from
# environment.d/10-path.conf on Linux, and from the exec settings of
# aerospace.toml for what AeroSpace starts on macOS. claude-airlock runs from
# its second clone, no session can change that one, or from ~/code where there
# is none, as on macOS.
for __dir in "$HOME/.npm-global/bin" "$HOME/.cargo/bin" "$HOME/go/bin" "$HOME/code/claude-airlock/bin" "$HOME/.local/share/claude-airlock/bin" "$HOME/.emacs.d/bin" "$HOME/.local/bin"; do
  path_prepend "$__dir"
done
unset __dir
export PATH  # syncs with $path

export EDITOR="ec"
[[ $OSTYPE == linux-android* ]] && export EDITOR="vim"  # no Emacs in Termux
export LANG="en_US.UTF-8"
export LANGUAGE="en_US.UTF-8"
export CLICOLOR=1

# claude-airlock defaults, mirrors environment.d/claude-airlock.conf for
# shells started outside the sway session. The := form keeps a value set
# for one run, e.g. CLAUDE_AIRLOCK_DOCKER_SOCKET=full claude-airlock. The runtime
# uses = so that an empty value is kept too, CLAUDE_AIRLOCK_RUNTIME=
# claude-airlock runs a session under Docker's own runtime, not gVisor.
# gVisor is Linux only, Docker Desktop on macOS runs its own runtime.
export CLAUDE_AIRLOCK_DOCKER_SOCKET="${CLAUDE_AIRLOCK_DOCKER_SOCKET:=1}"
export CLAUDE_AIRLOCK_NET_FILTER="${CLAUDE_AIRLOCK_NET_FILTER:=0}"
export CLAUDE_AIRLOCK_CACHE="${CLAUDE_AIRLOCK_CACHE:=1}"
export CLAUDE_AIRLOCK_LINE_MODE="${CLAUDE_AIRLOCK_LINE_MODE:=1}"
export CLAUDE_AIRLOCK_TMUX="${CLAUDE_AIRLOCK_TMUX:=1}"
if [[ $OSTYPE == darwin* ]]; then
  export CLAUDE_AIRLOCK_RUNTIME="${CLAUDE_AIRLOCK_RUNTIME=}"
else
  export CLAUDE_AIRLOCK_RUNTIME="${CLAUDE_AIRLOCK_RUNTIME=runsc-hostnet}"
fi
export CLAUDE_AIRLOCK_EFFORT="${CLAUDE_AIRLOCK_EFFORT:=xhigh}"
export CLAUDE_AIRLOCK_KEEP_DAYS="${CLAUDE_AIRLOCK_KEEP_DAYS:=90}"
export CLAUDE_AIRLOCK_DASHBOARD="${CLAUDE_AIRLOCK_DASHBOARD:=always}"

# private environment overrides
[[ -f "$HOME/.zshenv.private" ]] && source "$HOME/.zshenv.private"
