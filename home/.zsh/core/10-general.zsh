# General zsh configuration
#
# Shell options, history settings, and key bindings for a comfortable
# interactive experience. Includes Ctrl+E to edit command line and
# smart history search with arrow keys.

unsetopt BEEP               # do no beep on errors
unsetopt LIST_BEEP          # do not beep on anbiguous completion
unsetopt COMPLETE_ALIASES   # do not prevent aliases from being substituted before completion is attempted

setopt AUTO_CD              # auto cd into typed directory
setopt CHASE_LINKS          # resolve symlinks to their true values when changing directory
setopt GLOB_DOTS            # do not require a leading '.' in a filename to be matched explicitly
setopt INTERACTIVE_COMMENTS # allow comments in interactive shell
setopt LIST_PACKED          # make the completion list occupying less lines

# cd into the directories of $HOME from anywhere. Interactive shells only, in
# .zshenv a script's cd would fall back to $HOME too.
cdpath=("$HOME")

# history configs
setopt APPEND_HISTORY       # keep history of commands
setopt EXTENDED_HISTORY     # add timestamp and duration to the history
setopt SHARE_HISTORY        # share history across all sessions in real-time
setopt HIST_REDUCE_BLANKS   # get rid of superfluous blank lines
setopt HIST_VERIFY          # perform history expansion and reload the line into the editing buffer
setopt HISTIGNORESPACE      # do not save in history commands that starts by a space

# Explicitly unset to keep duplicate entries, allowing to audit commands ran on
# this machine in the right order
unsetopt HIST_IGNORE_ALL_DUPS

HISTFILE="${HOME}/.zsh_history"
HISTSIZE=1000000
SAVEHIST="${HISTSIZE}"

# ensure keys are mapped correctly
bindkey "^[[1;5C" forward-word
bindkey "^[[1;5D" backward-word

# home, end and delete, which only the system zshrc would bind and
# no_global_rcs skips. The first two depend on the terminal: foot and
# kitty, tmux, then application mode.
bindkey "^[[H" beginning-of-line
bindkey "^[[1~" beginning-of-line
bindkey "^[OH" beginning-of-line
bindkey "^[[F" end-of-line
bindkey "^[[4~" end-of-line
bindkey "^[OF" end-of-line
bindkey "^[[3~" delete-char

# ctrl + backspace to delete whole word
bindkey "^H" backward-kill-word

# ctrl + e to edit command line
autoload -U edit-command-line
zle -N edit-command-line
bindkey '^e' edit-command-line

# ctrl + d to exit shells
__exit_zsh() { exit }
zle -N __exit_zsh
bindkey '^D' __exit_zsh

# up and down to go through history
bindkey "^[[A" history-beginning-search-backward
bindkey "^[[B" history-beginning-search-forward

