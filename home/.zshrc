# smallwat3r's ZSH config entrypoint

# optional profiling (enable by setting DEBUG_ZSH_PERF in env)
# DEBUG_ZSH_PERF=1 zsh -i
if (( ${+DEBUG_ZSH_PERF} )); then
  zmodload zsh/zprof
fi

# enable extended glob qualifiers (N, [1], ~, etc.)
setopt extended_glob

: "${ZSH_ROOT:=$HOME/.zsh}"

# in a function to keep its variables out of the shell
() {
  [[ $XDG_CURRENT_DESKTOP == sway ]] || return 0
  local rundir=/run/user/$UID
  if [[ -z $SWAYSOCK ]]; then
    local sock=($rundir/sway-ipc.*.sock(N[1]))
    [[ -S $sock ]] && export SWAYSOCK=$sock
  fi
  if [[ -z $WAYLAND_DISPLAY ]]; then
    local wl=($rundir/wayland-*~*lock*(N[1]))
    [[ -S $wl ]] && export WAYLAND_DISPLAY=${wl:t}
  fi
}

: "${TERM:=xterm-256color}"
export TERM

# SSH does not pass COLORTERM on. Without it Emacs rounds its theme to 256
# colours, where the selection is the same as the background.
if [[ -n $SSH_CONNECTION && $TERM == (foot|tmux|xterm)* ]]; then
  export COLORTERM="${COLORTERM:-truecolor}"
fi

load_zsh_dir() {
  local dir=$1 file
  [[ -d $dir && -r $dir ]] || return 0
  for file in "$dir"/*.zsh(N); do
    [[ -r $file ]] && source "$file"
  done
}

load_zsh_functions() {
  local fn_dir=${1}/functions
  [[ -d $fn_dir ]] || return 0

  fpath=("$fn_dir" $fpath)
  autoload -U "$fn_dir"/*(:tN)
}

load_zsh_config() {
  local dir
  if [[ -d $ZSH_ROOT ]]; then
    for dir in core tools; do
      load_zsh_dir "$ZSH_ROOT/$dir"
    done
    load_zsh_functions "$ZSH_ROOT"
  else
    printf 'ZSH_ROOT not found at %s\n' "$ZSH_ROOT" >&2
  fi

  # private configs
  [[ -f $HOME/.zshrc.private ]] && source "$HOME/.zshrc.private"
}

load_zsh_config

if (( ${+DEBUG_ZSH_PERF} )); then
  zprof
fi
