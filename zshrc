#!/usr/bin/env zsh
# vim:fmr={{{,}}}:ft=zsh:fdm=marker

# only run in zsh
[ ! -n "$ZSH_VERSION" ] && return

# profiling zsh
#zmodload zsh/zprof

# Debug shell loading function
function debug_shell_loading() {
    local log_file="${1:-/tmp/shell_debug.log}"
    echo "Debug: Loading .zshrc, SHLVL=$SHLVL, PPID=$PPID, PID=$$" >> "$log_file"
    echo "Debug: SHELL=$SHELL, TERM_PROGRAM=$TERM_PROGRAM" >> "$log_file"
    echo "Debug: Date=$(date)" >> "$log_file"
    echo "---" >> "$log_file"
    echo "Debug info logged to $log_file"
}

######################
# Prompt
# more details on https://zsh.sourceforge.io/Doc/Release/Prompt-Expansion.html
######################
# Resolve the directory of this file (follow symlinks) and load the prompt config from zsh/prompt.zsh.
prompt_config_file="${${(%):-%N}:A:h}/zsh/tizee-prompt.zsh"
[[ -f $prompt_config_file ]] && source "$prompt_config_file"

export ZSHDIR=$HOME/.config/zsh
# man 1 zmodules

######################
# Options
######################
# zsh default options
# emulate -lLR zsh
# {{{

setopt CORRECT
#setopt CORRECT_ALL
setopt auto_cd # automatic cd to a directory without leading cd
setopt multios
# setopt prompt_subst
# enhanced glob
setopt extendedglob

## History file configuration {{{
[ -z "$HISTFILE" ] && HISTFILE="$HOME/.zsh_history"
[ "$HISTSIZE" -lt 50000 ] && HISTSIZE=50000
[ "$SAVEHIST" -lt 10000 ] && SAVEHIST=10000

## History command configuration
setopt extended_history       # record timestamp and elapsed time of command in HISTFILE
setopt hist_expire_dups_first # delete duplicates first when HISTFILE size exceeds HISTSIZE
setopt hist_ignore_dups       # ignore duplicated commands history list
setopt hist_ignore_space      # ignore commands that start with space
setopt hist_reduce_blanks     # remove blank lines from history list
setopt hist_find_no_dups      # ignore duplicates when searching
setopt hist_verify            # show command with history expansion to user before running it
setopt share_history          # share command history data across zsh sessions
setopt append_history         # append to history rather than overwrite
# setopt inc_append_history # adds commands while typing commands instead of at shell exit.

# use CTRL-R to search command history reversely in vim mode
# bindkey -v '^R' history-incremental-search-backward
# }}}

# enable diff color if possible.
# if command diff --color . . &>/dev/null; then
#   alias diff='diff --color'
# fi
# }}}

#}}}

######################
# plugins
######################
# could get some ideas from famous Zsh frameworks
# {{{
# cost about 9ms
# Load autosuggestions immediately (lightweight)
[ -e $ZSHDIR/vendor/zsh-autosuggestions/zsh-autosuggestions.zsh ] && source "$ZSHDIR/vendor/zsh-autosuggestions/zsh-autosuggestions.zsh"

# Defer syntax highlighting until after the first prompt renders (saves ~8ms on startup)
if [[ -e $ZSHDIR/vendor/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh ]]; then
  function _load_syntax_highlighting_deferred() {
    local fd=$1
    zle -F "$fd"
    exec {fd}<&-
    unfunction _load_syntax_highlighting_deferred _schedule_syntax_highlighting 2>/dev/null
    source "$ZSHDIR/vendor/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh"
  }
  function _schedule_syntax_highlighting() {
    add-zsh-hook -d precmd _schedule_syntax_highlighting
    if [[ -o zle ]]; then
      local fd
      exec {fd}</dev/null
      zle -F "$fd" _load_syntax_highlighting_deferred
    else
      unfunction _load_syntax_highlighting_deferred _schedule_syntax_highlighting 2>/dev/null
      source "$ZSHDIR/vendor/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh"
    fi
  }
  add-zsh-hook precmd _schedule_syntax_highlighting
fi
if [ -d $ZSHDIR/vendor/zsh-completions/src ];then
  fpath=("$ZSHDIR/vendor/zsh-completions/src" ${fpath[@]})
fi
# use zcd instead

# lazy load functions
# insert at head
fpath=($ZSHDIR/autoloaded $HOME/.config/zfunc "${fpath[@]}")
autoload -Uz $fpath[1]/*(.:t)

## plugins
# Optimized: use builtin source, glob directly in loop, avoid intermediate variables
# (N) glob qualifier: NULL_GLOB - return empty if no matches
for file in $HOME/.config/zsh/plugins/*.plugin.zsh(N) $HOME/.config/zsh/widgets/*.widget.zsh(N); do
  builtin source "$file"
done


# debug
#export _ZL_ECHO=1
#export _ZL_LOG_NAME=true
# eval "$(lua ~/.config/zsh/vendor/z.lua --init zsh enhanced)"
# }}}

# [ -f ~/dev/grepo_shell/fzf-tab/fzf-tab.plugin.zsh ] && source ~/dev/grepo_shell/fzf-tab/fzf-tab.plugin.zsh

# [ -f ~/.fzf.zsh ] && source ~/.fzf.zsh
# [ -f ~/.config/zsh/fzf-tab-config.zsh ] && source ~/.config/zsh/fzf-tab-config.zsh

# haskell completion
# function haskell_completion_init(){
# # eval "$(stack --bash-completion-script stack)"
# _stack()
# {
#     local CMDLINE
#     local IFS=$'\n'
#     CMDLINE=(--bash-completion-index $COMP_CWORD)

#     for arg in ${COMP_WORDS[@]}; do
#         CMDLINE=(${CMDLINE[@]} --bash-completion-word $arg)
#     done

#     COMPREPLY=( $(stack "${CMDLINE[@]}") )
# }

# complete -o filenames -F _stack stack
# }
# haskell_completion_init

# python manager
export PATH="$HOME/.poetry/bin:$PATH"

# cleanup: remove duplicate PATH entries
export -U PATH
# eliminate duplicates
typeset -gU cdpath fpath

######################
# zsh functions
######################
#{{{
# zsh built-in completion system

autoload -Uz compinit

# zcompdump - use builtin zsh glob qualifiers for fast checks
# Rebuild if dump is >24 hours old, otherwise use cache
if [[ -f "$HOME/.zcompdump"(#qNmh-24) ]]; then
  # Dump file is fresh (modified within last 24 hours), skip security checks
  compinit -C
else
  # Rebuild completion dump
  compinit
  # compinit does NOT rewrite the dump when its content is unchanged, so the
  # mtime would never advance and every startup would pay the full
  # compinit+compaudit cost (~20ms). Touch it to keep the 24h cache valid.
  touch "$HOME/.zcompdump"
fi

# bash completion compatibility
autoload -U +X bashcompinit && bashcompinit
# }}}

# Load utility functions
[[ -f $ZSHDIR/functions.zsh ]] && source "$ZSHDIR/functions.zsh"

# yubikey
# export SSH_AUTH_SOCK=$(gpgconf --list-dirs agent-ssh-socket)
# gpgconf --launch gpg-agent

# zsh hook
function __cd_hook_list_files() {
  # do not override user defined options
  emulate -L zsh
  # Do not rely on the `ls` alias: compiled .zwc files may not expand it
  if (( ${+commands[exa]} )); then
    exa -al --color auto -s modified --group-directories-first
  else
    command ls -al
  fi
}

# zshbuiltin variable
chpwd_functions=(${chpwd_functions[@]} "__cd_hook_list_files")

# Report the working directory via OSC 7 (Rex new tab/pane, tmux pane_path)
function __report_cwd_osc7() {
  emulate -L zsh
  setopt extendedglob no_multibyte
  local MATCH MBEGIN MEND
  printf '\e]7;file://%s%s\e\\' "$HOST" "${PWD//(#m)[^a-zA-Z0-9\/._~-]/%${(l:2::0:)$(( [##16] #MATCH ))}}"
}
add-zsh-hook precmd __report_cwd_osc7

# rbenv init make the startup slow down
# eval "$(rbenv init - zsh)"

# >>> conda initialize >>>
# # !! Contents within this block are managed by 'conda init' !!
# __conda_setup="$('/Users/tizee/anaconda3/bin/conda' 'shell.zsh' 'hook' 2> /dev/null)"
# if [ $? -eq 0 ]; then
#     eval "$__conda_setup"
# else
#     if [ -f "/Users/tizee/anaconda3/etc/profile.d/conda.sh" ]; then
#         . "/Users/tizee/anaconda3/etc/profile.d/conda.sh"
#     fi
# fi
# unset __conda_setup
# <<< conda initialize <<<

export TMUX_CONF="$HOME/.config/tmux/tmux.conf"
# Automatic tmux session management with guards to prevent nested shells
# Only auto-attach if not already in tmux and SHLVL is 1
if [[ -z "$TMUX" && "$SHLVL" -eq 1 ]]; then
  supported_terms=("WezTerm" "ghostty")
  if [[ -n "$TERM_PROGRAM" && " ${supported_terms[@]} " =~ " $TERM_PROGRAM " ]]; then
    if (( ${+commands[tmux]} )); then
      # Atomic attach-or-create avoids the check-then-act race that
      # produced "duplicate session" when multiple windows opened at once.
      exec tmux new-session -A -s develop
    fi
  fi
fi

# pnpm
# https://pnpm.io/completion
# tabtab source for packages
# uninstall by removing these lines
[[ -f ~/.config/tabtab/zsh/__tabtab.zsh ]] && . ~/.config/tabtab/zsh/__tabtab.zsh || true
[[ -f ~/.config/zsh/mangit.zsh ]] && source ~/.config/zsh/mangit.zsh || true

# >>> mamba initialize >>>
# !! Contents within this block are managed by 'mamba shell init' !!
#export MAMBA_EXE='/opt/homebrew/opt/micromamba/bin/mamba';
#export MAMBA_ROOT_PREFIX='/Users/tizee/mamba';
#__mamba_setup="$("$MAMBA_EXE" shell hook --shell zsh --root-prefix "$MAMBA_ROOT_PREFIX" 2> /dev/null)"
#if [ $? -eq 0 ]; then
#    eval "$__mamba_setup"
#else
#    alias mamba="$MAMBA_EXE"  # Fallback on help from mamba activate
#fi
#unset __mamba_setup
# <<< mamba initialize <<<

# zsh profiling end
#zprof

# Added by Antigravity
export PATH="/Users/tizee/.antigravity/antigravity/bin:$PATH"
alias ccyl='claude --allow-dangerously-skip-permissions --dangerously-skip-permissions '
alias playmd='playwrightmd'

# defuddle.md - Convert any URL to Markdown with YAML frontmatter
defmd() {
  curl "defuddle.md/$1"
}

# Added by Nowledge Mem
export PATH="$HOME/.local/bin:$PATH"
alias ask='zhu prompt -m sonnet'
alias askp='zhu -p --ephemeral'

# Load .env variables
[[ -f $HOME/.config/zsh/env-loader.zsh ]] && source "$HOME/.config/zsh/env-loader.zsh"
alias dotconf="cd ~/.config"

# pnpm
# export PNPM_HOME="/Users/tizee/Library/pnpm"
# case ":$PATH:" in
#   *":$PNPM_HOME/bin:"*) ;;
#   *) export PATH="$PNPM_HOME/bin:$PATH" ;;
# esac
# pnpm end

# kimi-code
export PATH="/Users/tizee/.kimi-code/bin:$PATH"
