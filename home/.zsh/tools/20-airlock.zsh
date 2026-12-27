# claude-airlock helpers
#
# On Linux it runs from a clone no session can change, which only takes
# what is pushed. airlock-update pulls that clone, showing what changed,
# and restarts the dashboard on it. Sessions that run keep the version
# they started with.

[[ -d $HOME/.local/share/claude-airlock ]] || return 0

alias airlock-update='git -C ~/.local/share/claude-airlock pull --ff-only && systemctl --user restart airlock-dashboard'
