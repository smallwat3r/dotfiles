# Tmux session management
#
# Quick shortcuts for session control: tks (kill), tksa (kill all),
# tls (list), sp/vs (split panes). Terminals opened from sway start
# tmux directly ($term in sway/config), Termux from core/00-tmux.zsh.

has tmux || return

tksa() { tmux kill-session -a }  # Kill all sessions except current
tks() { tmux kill-session }      # Kill current session
tls() { tmux list-sessions }     # List all sessions
sp() { tmux split-window -v }    # Split pane horizontally
vs() { tmux split-window -h }    # Split pane vertically
