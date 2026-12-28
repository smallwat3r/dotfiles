# Start tmux in Termux
#
# Termux opens a login shell, where sway starts tmux directly. Loaded first, as
# the rest of the config is for the shells inside tmux. Takes back a session
# left behind, by a detach or a closed app, before opening a new one.

[[ -o login && -t 0 && -z $TMUX && -z $SSH_CONNECTION ]] || return 0
(( $+commands[tmux] )) || return 0

() {
  local -a detached
  detached=(${(f)"$(tmux list-sessions -f '#{?session_attached,0,1}' \
    -F '#{session_id}' 2>/dev/null)"})

  # Not exec, so that a tmux that fails to start leaves a shell to fix it from
  if (( $#detached )); then
    tmux attach-session -t "$detached[1]" && exit
  else
    tmux new-session && exit
  fi
}
