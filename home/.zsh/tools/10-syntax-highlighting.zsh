# Minimal syntax highlighting using region_highlight
#
# Highlights unknown commands (red), quoted strings (yellow),
# sudo (purple), and rm (dim bold on entire line).
# No external dependencies.

# Whether the first word can run: a command, or a directory to auto cd
# into. Words made of more than a plain name or path, such as (ls), $EDITOR
# or ls|wc, cannot be judged here and get the benefit of the doubt.
__syntax_hl_known() {
  emulate -L zsh
  setopt no_nomatch no_equals  # an unknown ~name is not an error
  whence -- "$1" >/dev/null 2>&1 && return
  [[ $1 == *[\$\`\'\"\\\(\)\<\>\|\;\&\*\?]* ]] && return

  local word=${~1} base  # expands ~ and named directories
  [[ -d $word ]] && return
  [[ $word == */* ]] && whence -- "$word" >/dev/null 2>&1 && return
  [[ $word == (/|./|../)* ]] && return 1  # cd does not search cdpath for these
  for base in $cdpath; do
    [[ -d $base/$word ]] && return
  done
  return 1
}

__syntax_hl() {
  emulate -L zsh
  setopt extended_glob  # for the # that repeats [[:space:]]

  # Skip if buffer unchanged (redraws without edits).
  [[ $BUFFER == "${__syntax_hl_prev-}" ]] && return
  __syntax_hl_prev=$BUFFER
  region_highlight=()

  (( $#BUFFER )) || return

  # first word (skip leading whitespace and VAR=val prefixes)
  local cmd=${BUFFER##[[:space:]]#}
  local -i offset=$(( $#BUFFER - $#cmd ))
  cmd=${cmd%%[[:space:]]*}
  [[ -n $cmd ]] || return
  while [[ $cmd == *=* ]]; do
    local rest=${BUFFER:$(( offset + $#cmd ))}
    rest=${rest##[[:space:]]#}
    offset=$(( $#BUFFER - $#rest ))
    cmd=${rest%%[[:space:]]*}
    [[ -n $cmd ]] || return
  done

  local -i cmd_end=$(( offset + $#cmd ))

  # rm: dim bold on the whole line
  if [[ $cmd == rm ]]; then
    region_highlight+=("0 $#BUFFER fg=90,bold")
    return
  fi

  # sudo: purple bold
  if [[ $cmd == sudo ]]; then
    region_highlight+=("$offset $cmd_end fg=164,bold")
    return
  fi

  # unknown command: red bold
  if ! __syntax_hl_known "$cmd"; then
    region_highlight+=("$offset $cmd_end fg=red,bold")
  fi

  # quoted strings - jump between quotes via (ib:n:)
  local QS="'" QD='"'
  local -i pos=1 sq dq next close
  while (( pos <= $#BUFFER )); do
    sq=${BUFFER[(ib:pos:)$QS]}
    dq=${BUFFER[(ib:pos:)$QD]}
    if (( sq < dq )); then
      next=$sq
      close=${BUFFER[(ib:next+1:)$QS]}
    elif (( dq <= $#BUFFER )); then
      next=$dq
      close=${BUFFER[(ib:next+1:)$QD]}
    else
      break
    fi
    if (( close <= $#BUFFER )); then
      region_highlight+=(
        "$(( next - 1 )) $close fg=yellow"
      )
      pos=$(( close + 1 ))
    else
      break
    fi
  done
}

zle -N zle-line-pre-redraw __syntax_hl
