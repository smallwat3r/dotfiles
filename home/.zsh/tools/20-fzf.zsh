# FZF fuzzy finder
#
# Configures fzf with custom colors, key bindings, and ripgrep integration.
# Ctrl+W for history search.

has fzf || return

__fzf_source_first() {
  local f
  for f in "$@"; do
    [[ -r $f ]] && { source "$f"; return 0 }
  done
  return 1
}

# Arch, Fedora, then Homebrew on Apple silicon and Intel. Elsewhere, such as
# Debian, which files them under its documentation, fzf prints both scripts
# itself, at the cost of a fork.
__fzf_source_first \
  /usr/share/fzf/key-bindings.zsh \
  /usr/share/fzf/shell/key-bindings.zsh \
  /opt/homebrew/opt/fzf/shell/key-bindings.zsh \
  /usr/local/opt/fzf/shell/key-bindings.zsh &&
__fzf_source_first \
  /usr/share/fzf/completion.zsh \
  /usr/share/fzf/shell/completion.zsh \
  /opt/homebrew/opt/fzf/shell/completion.zsh \
  /usr/local/opt/fzf/shell/completion.zsh ||
source <(fzf --zsh 2>/dev/null)

# Ease access of history binding by remapping it. Must run after the
# key bindings are sourced, which bind ^R and define the widget. Without
# them zsh's own history search stays on ^R.
if (( $+widgets[fzf-history-widget] )); then
  bindkey -r '^R'
  bindkey '^W' fzf-history-widget
fi

export FZF_DEFAULT_OPTS="
  --reverse
  --pointer=''
  --prompt=
  --highlight-line
  --no-separator
  --no-scrollbar
  --info=inline-right
  --color=bg:-1,fg:-1,bg+:$THEME_FOCUS,fg+:$THEME_WHITE,hl:$THEME_ACCENT,hl+:$THEME_ACCENT,pointer:-1,prompt:-1,info:-1,gutter:-1
  --bind=ctrl-left:backward-word,ctrl-right:forward-word,ctrl-bs:backward-kill-word,home:first,end:last"
if has rg; then
  export FZF_DEFAULT_COMMAND='rg --smart-case --files --hidden --glob "!.git/*"'
  export FZF_CTRL_T_COMMAND="$FZF_DEFAULT_COMMAND"
fi
