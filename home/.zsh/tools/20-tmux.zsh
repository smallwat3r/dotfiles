# Tmux session management
#
# Quick shortcuts for session control: ta (attach), td (detach),
# tks (kill), tksa (kill all), tls (list), sp/vs (split panes).
# Terminals opened from sway start tmux directly ($term in sway/config),
# Termux from core/00-tmux.zsh.

has tmux || return

# Attach to the session given or to main, made when missing. tmux does not
# attach from inside itself, so switch to the session there.
# Usage: ta [session]
ta() {
  local session=${1:-main}
  if [[ -z $TMUX ]]; then
    tmux new-session -A -s "$session"
  else
    tmux has-session -t "=$session" 2>/dev/null ||
      tmux new-session -d -s "$session" || return
    tmux switch-client -t "=$session"
  fi
}

td() { tmux detach-client }      # Detach from the current session
tksa() { tmux kill-session -a }  # Kill all sessions except current
tks() { tmux kill-session }      # Kill current session
tls() { tmux list-sessions }     # List all sessions
sp() { tmux split-window -v }    # Split pane horizontally
vs() { tmux split-window -h }    # Split pane vertically
