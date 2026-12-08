######################
# Prompt
# more details on https://zsh.sourceforge.io/Doc/Release/Prompt-Expansion.html
######################
# {{{
#     __ __    _            _    __   _
#    / //_/   (_)  _____   (_)  / /  (_)  ____     ___
#   / ,<     / /  / ___/  / /  / /  / /  / __ \   / _ \
#  / /| |   / /  / /     / /  / /  / /  / / / /  /  __/
# /_/ |_|  /_/  /_/     /_/  /_/  /_/  /_/ /_/   \___/
#
#
# modified from gitstaus
# {{{
zmodload zsh/datetime
zmodload -F zsh/stat b:zstat
# Source gitstatus.plugin.zsh from $GITSTATUS_DIR or from the same directory
# in which the current script resides if the variable isn't set.

if [[ $SYSTEM == Linux && -r /proc/version && "$(</proc/version)" == *[Mm]icrosoft* ]]; then
  # wsl
  export GITSTATUS_DIR=${GITSTATUS_DIR:-"/home/linuxbrew/.linuxbrew/opt/gitstatus"}
  # ip
  export LOCAL_IP=$(cat /etc/resolv.conf | grep nameserver | awk '{print $2}')
  # x-server
  # export DISPLAY="$LOCAL_IP:0"
  # https://github.com/microsoft/wslg/wiki/Diagnosing-%22cannot-open-display%22-type-issues-with-WSLg
  # WSLg's X server is running on display 0 by default, which is used for GUI apps to connect the right display.
  export DISPLAY=":0"
  # zig lang
  # export PATH="$HOME/zig-linux-x86_64-0.10.0-dev.3685+dae7aeb33/:$PATH"
else
  # macOS
  export GITSTATUS_DIR=${GITSTATUS_DIR:-"/opt/homebrew/opt/gitstatus"}
fi

if [ -d $GITSTATUS_DIR ]; then
  source "${GITSTATUS_DIR:-${${(%):-%x}:h}}/gitstatus.plugin.zsh" || return
else
  echo "gitstatus not found"
fi



# Sets GITSTATUS_PROMPT to reflect the state of the current git repository. Empty if not
# in a git repository. In addition, sets GITSTATUS_PROMPT_LEN to the number of columns
# $GITSTATUS_PROMPT will occupy when printed.
#
# Example:
#
#   GITSTATUS_PROMPT='master ⇣42⇡42 ⇠42⇢42 *42 merge ~42 +42 !42 ?42'
#   GITSTATUS_PROMPT_LEN=39
#
#   master  current branch
#      ⇣42  local branch is 42 commits behind the remote
#      ⇡42  local branch is 42 commits ahead of the remote
#      ⇠42  local branch is 42 commits behind the push remote
#      ⇢42  local branch is 42 commits ahead of the push remote
#      *42  42 stashes
#    merge  merge in progress
#      ~42  42 merge conflicts
#      +42  42 staged changes
#      !42  42 unstaged changes
#      ?42  42 untracked files

# Dracula color scheme
# Background  59
# Current Line  60
# Foreground  231
# Comment  103
# Cyan  159
# Green  120
# Orange  222
# Pink  212
# Purple  183
# Red  210
# Yellow  229

#use extended color palette if available
if [[ $TERM = *256color* || $TERM = *rxvt* ]]; then
   local bg_color="%F{59}"
   local current_color="%F{60}"
   local fg_color="%F{231}"
   local comment_color="%F{103}"
   local turquoise="%F{81}"
   local cyan="%F{159}"
   local orange="%F{172}"
   local yellow="%F{229}"
   local purple="%F{183}"
   local red="%F{210}"
   local pink="%F{212}"
   local limegreen="%F{120}"
else
   local turquoise="$fg[cyan]"
   local orange="$fg[yellow]"
   local purple="$fg[magenta]"
   local pink="$fg[pink]"
   local limegreen="$fg[green]"
   local grey="$fg[grey]"
fi

# Declare the variable
typeset -A ZSH_HIGHLIGHT_STYLES

#ZSH_HIGHLIGHT_STYLES["unknown-token"]='fg=red,bold'

# To differentiate aliases from other command types
ZSH_HIGHLIGHT_STYLES[alias]='fg=magenta,bold'

# To have paths colored instead of underlined
ZSH_HIGHLIGHT_STYLES[path]='fg=cyan,underline'

# To disable highlighting of globbing expressions
# ZSH_HIGHLIGHT_STYLES[globbing]='none'

# Git line-level addition/deletion stats with a file-based cache.
# gitstatusd only tracks file counts, not line counts — so we fall back to
# git diff --numstat (same approach as llms/statusline.sh). The caller uses
# VCS_STATUS_HAS_STAGED / VCS_STATUS_HAS_UNSTAGED / VCS_STATUS_NUM_UNTRACKED
# as a fast guard to skip this entirely when the repo is clean.
GIT_LINE_STATS_CACHE_DIR="/tmp/zsh_git_stats_cache"
GIT_LINE_STATS_CACHE_TTL=20

function __git_line_stats_compute() {
  local repo_root="$1" cache_file="$2"
  local staged_added=0 staged_removed=0 unstaged_added=0 unstaged_removed=0
  local staged_stats unstaged_stats

  staged_stats=$(git -C "$repo_root" diff --numstat --cached 2>/dev/null | awk '{a+=$1; d+=$2} END {print a+0, d+0}')
  staged_added=${staged_stats%% *}
  staged_removed=${staged_stats##* }

  unstaged_stats=$(git -C "$repo_root" diff --numstat 2>/dev/null | awk '{a+=$1; d+=$2} END {print a+0, d+0}')
  unstaged_added=${unstaged_stats%% *}
  unstaged_removed=${unstaged_stats##* }

  local untracked_lines=0
  local -a untracked_files
  untracked_files=(${(0)"$(git -C "$repo_root" ls-files -z --others --exclude-standard 2>/dev/null)"})
  if (( ${#untracked_files} > 0 )); then
    local -a existing_files=()
    local f
    for f in "${untracked_files[@]}"; do
      [[ -f "$repo_root/$f" ]] && existing_files+=("$repo_root/$f")
    done
    if (( ${#existing_files} > 0 )); then
      untracked_lines=$(awk 'END {print NR+0}' "${existing_files[@]}" 2>/dev/null)
      untracked_lines=${untracked_lines:-0}
    fi
  fi

  local total_added=$(( staged_added + unstaged_added + untracked_lines ))
  local total_removed=$(( staged_removed + unstaged_removed ))

  [[ -d "$GIT_LINE_STATS_CACHE_DIR" ]] || mkdir -p "$GIT_LINE_STATS_CACHE_DIR" 2>/dev/null
  local tmp_file="${cache_file}.tmp.$$"
  printf '%d\n%d\n' "$total_added" "$total_removed" > "$tmp_file" && mv -f "$tmp_file" "$cache_file"
}

function __git_line_stats_async_done() {
  local fd=$1
  zle -F "$fd"
  exec {fd}<&-
  unset _GIT_LINE_STATS_ASYNC_FD _GIT_LINE_STATS_ASYNC_REPO

  # Re-render prompt using the freshly written cache (0 forks, no re-trigger)
  if [[ -n "$VCS_STATUS_WORKDIR" ]]; then
    _GIT_LINE_STATS_NO_REFRESH=1 gitstatus_prompt_update
    __update_tz_prompt
    zle && zle reset-prompt
  fi
}

function __git_line_stats() {
  typeset -g _GIT_LINE_ADDED=0
  typeset -g _GIT_LINE_REMOVED=0

  local repo_root="$1"
  if [[ -z "$repo_root" ]]; then
    repo_root=$(git rev-parse --show-toplevel 2>/dev/null) || return 1
  fi

  local cache_key="${repo_root//[^a-zA-Z0-9._-]/_}"
  (( $#cache_key > 200 )) && cache_key="${cache_key[-200,-1]}"
  local cache_file="${GIT_LINE_STATS_CACHE_DIR}/${cache_key}.cache"

  local -a st
  local cache_fresh=0
  if [[ -r "$cache_file" ]]; then
    { read -r _GIT_LINE_ADDED; read -r _GIT_LINE_REMOVED } < "$cache_file"
    if zstat -A st +mtime -- "$cache_file" 2>/dev/null; then
      (( EPOCHSECONDS - st[1] < GIT_LINE_STATS_CACHE_TTL )) && cache_fresh=1
    fi
  fi
  (( cache_fresh || _GIT_LINE_STATS_NO_REFRESH )) && return 0

  # Refresh stale/missing cache asynchronously so the prompt never blocks
  if [[ -o zle && -t 0 ]]; then
    # Avoid duplicate concurrent refreshes for the same repo
    if (( ${+_GIT_LINE_STATS_ASYNC_FD} )); then
      [[ "$_GIT_LINE_STATS_ASYNC_REPO" == "$repo_root" ]] && return 0
      zle -F "$_GIT_LINE_STATS_ASYNC_FD" 2>/dev/null
      exec {_GIT_LINE_STATS_ASYNC_FD}<&- 2>/dev/null
    fi
    typeset -g _GIT_LINE_STATS_ASYNC_REPO="$repo_root"
    local fd
    exec {fd}< <(__git_line_stats_compute "$repo_root" "$cache_file")
    typeset -gi _GIT_LINE_STATS_ASYNC_FD=$fd
    zle -F "$fd" __git_line_stats_async_done
  else
    __git_line_stats_compute "$repo_root" "$cache_file"
    [[ -r "$cache_file" ]] && { read -r _GIT_LINE_ADDED; read -r _GIT_LINE_REMOVED } < "$cache_file"
  fi
}

function gitstatus_prompt_update() {
  setopt localoptions noshwordsplit
  # emulate -L zsh
  typeset -g  GITSTATUS_PROMPT=''
  typeset -gi GITSTATUS_PROMPT_LEN=0

  # Complete async gitstatusd handshake started in tizee-prompt.zsh (no-op once ready)
  if (( _GITSTATUS_STATE_MY != 2 )); then
    gitstatus_start -s -1 -u -1 -c -1 -d -1 'MY' || return 1
  fi

  # Call gitstatus_query synchronously. Note that gitstatus_query can also be called
  # asynchronously; see documentation in gitstatus.plugin.zsh.
  gitstatus_query 'MY'                  || return 1  # error
  [[ $VCS_STATUS_RESULT == 'ok-sync' ]] || return 0  # not a git repo

  local        add=$limegreen
  local      clean=$purple
  local   modified=$yellow
  local  untracked=$orange
  local conflicted=$pink
  local      stash=$fg_color

  local p

  local where  # branch name, tag or commit
  if [[ -n $VCS_STATUS_LOCAL_BRANCH ]]; then
    where=$VCS_STATUS_LOCAL_BRANCH
  elif [[ -n $VCS_STATUS_TAG ]]; then
    p+='%f#'
    where=$VCS_STATUS_TAG
  else
    p+='%f@'
    where=${VCS_STATUS_COMMIT[1,8]}
  fi

  (( $#where > 32 )) && where[13,-13]="…"  # truncate long branch names and tags
  p+="${clean}${where//\%/%%}"             # escape %

  # ⇣42 if behind the remote.
  (( VCS_STATUS_COMMITS_BEHIND )) && p+=" ${add}⇣${VCS_STATUS_COMMITS_BEHIND}"
  # ⇡42 if ahead of the remote; no leading space if also behind the remote: ⇣42⇡42.
  (( VCS_STATUS_COMMITS_AHEAD && !VCS_STATUS_COMMITS_BEHIND )) && p+=" "
  (( VCS_STATUS_COMMITS_AHEAD  )) && p+="${add}⇡${VCS_STATUS_COMMITS_AHEAD}"
  # ⇠42 if behind the push remote.
  (( VCS_STATUS_PUSH_COMMITS_BEHIND )) && p+=" ${add}⇠${VCS_STATUS_PUSH_COMMITS_BEHIND}"
  (( VCS_STATUS_PUSH_COMMITS_AHEAD && !VCS_STATUS_PUSH_COMMITS_BEHIND )) && p+=" "
  # ⇢42 if ahead of the push remote; no leading space if also behind: ⇠42⇢42.
  (( VCS_STATUS_PUSH_COMMITS_AHEAD  )) && p+="${add}⇢${VCS_STATUS_PUSH_COMMITS_AHEAD}"
  # *42 if have stashes.
  (( VCS_STATUS_STASHES        )) && p+=" ${stash}*${VCS_STATUS_STASHES}"
  # 'merge' if the repo is in an unusual state.
  [[ -n $VCS_STATUS_ACTION     ]] && p+=" ${conflicted}${VCS_STATUS_ACTION}"
  # ~42 if have merge conflicts.
  (( VCS_STATUS_NUM_CONFLICTED )) && p+=" ${conflicted}~${VCS_STATUS_NUM_CONFLICTED}"
  # +42 if have staged changes.
  # use ✓
  (( VCS_STATUS_NUM_STAGED     )) && p+=" ${add}✓${VCS_STATUS_NUM_STAGED}"
  # !42 if have unstaged changes.
  (( VCS_STATUS_NUM_UNSTAGED   )) && p+=" ${modified}!${VCS_STATUS_NUM_UNSTAGED}"
  # ?42 if have untracked files. It's really a question mark, your font isn't broken.
  (( VCS_STATUS_NUM_UNTRACKED  )) && p+=" ${untracked}?${VCS_STATUS_NUM_UNTRACKED}"

  GITSTATUS_PROMPT="${p}%f"

  # Line-level addition/deletion stats (e.g., " +45 -12").
  # gitstatusd tracks file counts but not line counts, so we fall back to
  # git diff --numstat. Use VCS_STATUS_* as a fast guard: clean repo → skip.
  if (( VCS_STATUS_HAS_STAGED || VCS_STATUS_HAS_UNSTAGED || VCS_STATUS_NUM_UNTRACKED )); then
    __git_line_stats "$VCS_STATUS_WORKDIR"
    if (( _GIT_LINE_ADDED > 0 || _GIT_LINE_REMOVED > 0 )); then
      GITSTATUS_PROMPT+=" "
      (( _GIT_LINE_ADDED > 0 )) && GITSTATUS_PROMPT+="${limegreen}+${_GIT_LINE_ADDED}"
      (( _GIT_LINE_ADDED > 0 && _GIT_LINE_REMOVED > 0 )) && GITSTATUS_PROMPT+=" "
      (( _GIT_LINE_REMOVED > 0 )) && GITSTATUS_PROMPT+="${red}-${_GIT_LINE_REMOVED}"
    fi
  fi

  # The length of GITSTATUS_PROMPT after removing %f and %F.
  local invisible='%([BSUbfksu]|([FBK]|){*})'
  local visible_git_prompt=${(S)GITSTATUS_PROMPT//$~invisible}
  # GITSTATUS_PROMPT_LEN="${(m)#${${GITSTATUS_PROMPT//\%\%/x}//\%(f|<->F)}}"
  GITSTATUS_PROMPT_LEN="${(m)#visible_git_prompt}"
}

# Start gitstatusd asynchronously so it boots in parallel with plugins and compinit.
# Skip when stdin is not a TTY (e.g., `zsh -i -c exit` where `setopt monitor` fails).
if [[ -o interactive && -t 0 ]]; then
  gitstatus_stop 'MY' && gitstatus_start -a -s -1 -u -1 -c -1 -d -1 'MY'
fi
# }}}
# On every prompt, fetch git status and set GITSTATUS_PROMPT.
autoload -Uz add-zsh-hook
add-zsh-hook precmd gitstatus_prompt_update

# command time of execution {{{
function prompt_preexec() {
  typeset -g prompt_cmd_timestamp=$EPOCHREALTIME
}

add-zsh-hook preexec prompt_preexec


function __compress_path() {
  local path="$1"
  local compressed=""
  local dir="${path%/*}"  # Extract directory (dirname)
  local last="${path##*/}"  # Extract basename

  # Handle root path case
  if [[ "$dir" == "$path" ]]; then
    dir=""
  fi

  # Compress parent directories (pure zsh, no external tr fork)
  if [[ -n "$dir" ]]; then
    local part
    for part in "${(@s:/:)dir}"; do
      [[ -n "$part" ]] && compressed+="/${part:0:1}"
    done
  fi

  # Append the last component
  compressed+="/$last"

  echo "$compressed"
}

function human_time() {
  local human total_seconds=$1 var=$2
  local -ri days=$(( total_seconds / 60 / 60 / 24 ))
  local -ri hours=$(( total_seconds / 60 / 60 % 24 ))
  local -ri minutes=$(( total_seconds / 60 % 60 ))
  local -rF seconds=$(( total_seconds % 60 ))
  (( days > 0 )) && human+="${days}d "
  (( hours > 0 )) && human+="${hours}h "
  (( minutes > 0 )) && human+="${minutes}m "
  if (( seconds >= 1 )); then
    local human_sec
    printf -v human_sec '%.3fs' ${seconds}
    human+="$human_sec"
  else
    local human_ms
    printf -v human_ms '%ims' $(( seconds * 1000 ))
    human+="$human_ms"
  fi
  # Store human readable time in a variable as specified by the caller
  typeset -g "${var}"="${human}"
}

function prompt_check_cmd_exec_time() {
  local -F elapsed
  (( elapsed = EPOCHREALTIME - ${prompt_cmd_timestamp:-$EPOCHREALTIME} ))
  typeset -g prompt_cmd_exec_time=
  # show execution time when larger than 50ms
  (( elapsed * 1000 > ${CMD_MAX_EXEC_TIME:-50} )) && {
    human_time $elapsed "prompt_cmd_exec_time"
  }
}

# Execution time
function cmd_exec_time_helper() {
  prompt_check_cmd_exec_time
  unset prompt_cmd_timestamp
}

add-zsh-hook precmd cmd_exec_time_helper
# }}}

# Enable/disable the right prompt options.
setopt no_prompt_bang prompt_percent prompt_subst

# The current directory gets truncated from the left if the whole prompt doesn't fit on the line.

local err_color="%(?.${limegreen}.${red})"
local return_code="%(?..%?)"
local shell_symbol='➜'
local prompt_symbol="%(!.${shell_symbol}#.${shell_symbol})"
local NEWLINE=$'\n'
local invisible='%([BSUbfksu]|([FBK]|){*})'
# only run once
case $SYSTEM_DISTRO in
  Darwin)
    local sys_icon=' '
    # sys_icon+=$(sw_vers -productVersion)
    ;;
  Arch)
    local sys_icon='󰣇 '
    ;;
  Ubuntu)
    local sys_icon=' '
    ;;
  Dock)
    local sys_icon='󰡨 '
    ;;
  Linux)
    local sys_icon=' '
    # sys_icon+=$(uname -r)
    ;;
  *)
    local sys_icon=' '
    ;;
esac

# source "${${(%):-%x}:h}/fish_like_collapsed.zsh"

# $COLUMNS terminal width
function __update_tz_prompt() {
  typeset -g PROMPT_ZLE_MODE="%{%F{159}%}[insert]%f"

  # Get current directory
  local current_dir="${PWD/#$HOME/~}"

  # Calculate space available for path
  # Other prompt elements (estimate their length without formatting)
  local sys_part="%(!,[ROOT],)"
  # Only include sys_icon if not in TMUX
  [[ -z "$TMUX" ]] && sys_part+=" ${sys_icon}"
  local sys_part_len=${#${(S)sys_part//$~invisible}}

  local git_part="${GITSTATUS_PROMPT:+ $GITSTATUS_PROMPT}"
  local git_part_len=${#${(S)git_part//$~invisible}}

  local mode_part="[insert] "
  local mode_part_len=${#mode_part}

  local time_part=""
  [[ -n $prompt_cmd_exec_time ]] && time_part=" ${prompt_cmd_exec_time} "
  local time_part_len=${#time_part}

  # Calculate available space for path
  local available_width=$(( COLUMNS - sys_part_len - git_part_len - mode_part_len - time_part_len - 5 )) # 5 for safety margin

  # Decide whether to compress path
  local path_display
  if (( ${#current_dir} > available_width )); then
    path_display="$(__compress_path "$current_dir")"
  else
    path_display="$current_dir"
  fi

  # Escape spaces in path for easy copying
  path_display="${path_display// /\\ }"

  # Build the prompt components
  prompt_top_left="%(!,[ROOT],)"
  # Only add sys_icon when not in TMUX
  if [[ -z "$TMUX" ]]; then
    prompt_top_left+="%{$grey%}% ${sys_icon}%f "
  else
    prompt_top_left+="%{$grey%}% %f "
  fi
  prompt_top_left+="%{$cyan%}${path_display}%f"

  prompt_top_right="%B${GITSTATUS_PROMPT:+ $GITSTATUS_PROMPT}%f "

  # Include command time at the end of the prompt line
  [[ -n $prompt_cmd_exec_time ]] && prompt_top_right+="%F{229} ${prompt_cmd_exec_time}%f "

  left=${(S)prompt_top_left//$~invisible}
  right=${(S)prompt_top_right//$~invisible}
  (( prompt_top_len=${#left}+${#right}))

  prompt_input_line="$NEWLINE%b$err_color$prompt_symbol%f "

  PROMPT='${prompt_top_left} ${PROMPT_ZLE_MODE}${prompt_top_right}${prompt_input_line}'
  RPROMPT="$err_color${return_code}%f "
}

# trick from 2007!
# http://www.zsh.org/mla/users/2007/msg00944.html
# TMOUT=1
# TRAPALRM() {
    # zle reset-prompt
# }

add-zsh-hook precmd __update_tz_prompt
# }}}
