# Prompt configuration
#
# Minimal prompt with git status, virtualenv indicator, optional
# session tags, and a timer reporting when and how long each command ran.
#
# All dynamic segments are computed in a precmd hook and stored in
# variables, avoiding subshell forks on each prompt render.

# Disable the default virtualenv prompt modification. Python's venv
# activation script prepends "(venv)" to PS1, but we handle this
# ourselves for consistent styling.
VIRTUAL_ENV_DISABLE_PROMPT=1

setopt PROMPT_SUBST

# Session tags for prompt labeling. Set via `tag "label"`, clear
# with `tag`.
tag() { _PROMPT_TAG="$1" }

# Remote shell (over ssh): the usual user@host, in green
__ps_host=
[[ -n $SSH_CONNECTION ]] && __ps_host='%F{green}%n@%m%f '

__prompt_precmd() {
  local last_status=$?

  __ps_err='' __ps_tag='' __ps_venv='' __ps_git=''

  # exit status
  (( last_status )) && __ps_err="%F{red}?${last_status} "

  # session tag
  [[ -n $_PROMPT_TAG ]] && \
    __ps_tag="%B%F{87}%K{20}[${(U)_PROMPT_TAG}]%b%f%k "

  # virtualenv, show the project dir when the venv is an in-project .venv
  if (( ${+VIRTUAL_ENV} )); then
    local venv=${VIRTUAL_ENV:t}
    [[ $venv == .venv ]] && venv=${VIRTUAL_ENV:h:t}
    __ps_venv="venv(${venv}) "
  fi

  # git
  local gstatus branch dirty root paused

  # untracked files are not scanned, that walk dominates in big repos,
  # so dirty only reflects tracked changes. fsmonitor is a command that the
  # config of the repo can set, never run it for a mere cd
  gstatus=$(
    GIT_OPTIONAL_LOCKS=0 \
    git -c core.fsmonitor=false status --porcelain=v2 -b --untracked-files=no \
      --no-ahead-behind 2>/dev/null
  ) || return

  branch=${gstatus#*branch.head }
  branch=${branch%%$'\n'*}
  [[ -z $branch || $branch == "# "* ]] && return

  [[ $gstatus == *$'\n'[^#]* ]] && dirty='*'
  [[ -e .git ]] && root='~'

  # Cache PAUSED check by OID (porcelain v2 includes branch.oid).
  # Skips the git log fork when HEAD hasn't changed.
  local oid=${gstatus#*branch.oid }
  oid=${oid%%$'\n'*}
  if [[ $oid != "${__git_prev_oid-}" ]]; then
    __git_prev_oid=$oid
    __git_prev_subject=$(
      git log -1 --format=%s 2>/dev/null
    )
  fi
  [[ $__git_prev_subject == PAUSED* ]] && \
    paused=' %B%F{198}%K{52}[PAUSED]%b%f%k'

  # a % in the branch name would be read as a prompt escape
  __ps_git="${paused}%F{yellow} (${branch//\%/%%}${dirty}${root})%f "
}

# Command timer, preexec stamps the start and precmd reports the finish
# time and duration. Neither runs for an empty line.
zmodload zsh/datetime

__prompt_timer_preexec() {
  __prompt_timer_start=$EPOCHREALTIME
}

__prompt_timer_precmd() {
  (( ${+__prompt_timer_start} )) || return

  local -F elapsed=$(( EPOCHREALTIME - __prompt_timer_start ))
  unset __prompt_timer_start

  local took
  if (( elapsed < 1 )); then
    local -i ms=$(( elapsed * 1000 ))
    took="${ms}ms"
  elif (( elapsed < 60 )); then
    local -F 2 secs=$elapsed
    took="${secs}s"
  else
    local -i total=$elapsed
    local -i h=$(( total / 3600 )) m=$(( total % 3600 / 60 )) s=$(( total % 60 ))
    if (( h )); then took="${h}h${m}m${s}s"; else took="${m}m${s}s"; fi
  fi

  print -P "%F{244}[%D{%H:%M:%S}] took ${took}%f"
}

# __prompt_precmd goes first so it reads the exit status of the command
autoload -Uz add-zsh-hook
add-zsh-hook preexec __prompt_timer_preexec
add-zsh-hook precmd __prompt_precmd
add-zsh-hook precmd __prompt_timer_precmd

PROMPT='${__ps_err}${__ps_host}${__ps_tag}${__ps_venv}%f%3~%f${__ps_git}%# '
