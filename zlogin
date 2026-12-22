#!/usr/bin/env zsh

# Interactive prologue (logo + cached fortune) - only on a real TTY
if [[ $- == *i* && -t 1 ]]; then
  () {
    # Terminal size detection (zsh sets COLUMNS/LINES on a TTY; avoid tput fork when present)
    local term_cols=${COLUMNS:-$(tput cols 2>/dev/null || echo 80)}
    local term_rows=${LINES:-$(tput lines 2>/dev/null || echo 24)}
    local is_small_term=false
    (( term_cols < 65 || term_rows < 20 )) && is_small_term=true

    # use ANSI shadow style logo - only show in interactive terminals (not in tmux)
    # Logo requires 62 columns, skip on small terminals
    if [[ -n $PROLOGUE_LOGO && -z $TMUX ]] && ! $is_small_term; then
      print -r -- $'\033[94m'
      print -r -- " ████████╗██╗███████╗███████╗███████╗ ███████╗███████╗██╗  ██╗"
      print -r -- " ╚══██╔══╝██║╚══███╔╝██╔════╝██╔════╝ ╚══███╔╝██╔════╝██║  ██║"
      print -r -- "    ██║   ██║  ███╔╝ █████╗  █████╗     ███╔╝ ███████╗███████║"
      print -r -- "    ██║   ██║ ███╔╝  ██╔══╝  ██╔══╝    ███╔╝  ╚════██║██╔══██║"
      print -r -- "    ██║   ██║███████╗███████╗███████╗ ███████╗███████║██║  ██║"
      print -r -- "    ╚═╝   ╚═╝╚══════╝╚══════╝╚══════╝ ╚══════╝╚══════╝╚═╝  ╚═╝"
      print -r -- $'\033[m'
    fi

    # Skip fortune in tmux skill sessions to save tokens (sockets in claude-tmux-sockets dir)
    if [[ -n $PROLOGUE_FORTUNE && $TMUX != *claude-tmux-sockets* ]]; then
      local _fortune_cache_dir="${XDG_CACHE_HOME:-$HOME/.cache}/zsh"
      local _fortune_cache_file
      if $is_small_term; then
        _fortune_cache_file="${_fortune_cache_dir}/fortune_small.txt"
      else
        _fortune_cache_file="${_fortune_cache_dir}/fortune_large.txt"
      fi

      function _zlogin_render_fortune() {
        local small="$1" cols="$2" out="$3"
        local quotes=(
          naval-on-wealth
          naval-on-happiness
          naval-bonus
          the-art-of-doing-science-and-engineering
        )
        [[ -d "${out:h}" ]] || mkdir -p "${out:h}" 2>/dev/null
        local tmp="${out}.tmp.$$"
        if $small; then
          # Bilingual quotes exceed the 160-byte default of -s; fortune hangs when a file has no match
          fortune -n 400 -s "${quotes[@]}" 2>/dev/null | fold -s -w $((cols - 2)) > "$tmp"
        else
          fortune "${quotes[@]}" 2>/dev/null | bubblesay > "$tmp"
        fi
        # `command` skips the interactive aliases (mv -v, rm -v / trash -v)
        [[ -s "$tmp" ]] && command mv -f "$tmp" "$out" || command rm -f "$tmp"
      }

      if [[ -s "$_fortune_cache_file" ]]; then
        # Show pre-rendered quote immediately (~0.1ms, 0 forks)
        print -r -- "$(<"$_fortune_cache_file")"
      else
        # Cold cache: generate once synchronously so first shell still shows a quote
        _zlogin_render_fortune "$is_small_term" "$term_cols" "$_fortune_cache_file"
        [[ -s "$_fortune_cache_file" ]] && print -r -- "$(<"$_fortune_cache_file")"
      fi

      # Pre-render the next quote asynchronously for the next login shell
      (_zlogin_render_fortune "$is_small_term" "$term_cols" "$_fortune_cache_file") &!
      unfunction _zlogin_render_fortune 2>/dev/null
    fi
  }
fi

# Execute code in the background to not affect the current session
function zwc_watcher() {
    setopt LOCAL_OPTIONS EXTENDED_GLOB
    zmodload -F zsh/system b:zsystem 2>/dev/null

    local cache_dir="${XDG_CACHE_HOME:-$HOME/.cache}/zsh"
    [[ -d "$cache_dir" ]] || mkdir -p "$cache_dir" 2>/dev/null
    local lock_file="${cache_dir}/zwc_watcher.lock"
    local lock_fd
    # Non-blocking lock prevents concurrent login shells from racing on .zwc writes
    if (( ${+builtins[zsystem]} )); then
        : > "$lock_file" 2>/dev/null
        zsystem flock -t 0 -f lock_fd "$lock_file" 2>/dev/null || return 0
    fi

    local ZSH_CONFIG=$HOME/.config/zsh
    local zdot=${ZDOTDIR:-$HOME}
    local f

    for f in \
        "${zdot}/.zcompdump" \
        "${zdot}/.zshrc" \
        "${zdot}/.zprofile" \
        "${zdot}/.zshenv" \
        "${zdot}/.zlogin" \
        "$ZSH_CONFIG/tizee-prompt.zsh" \
        "$ZSH_CONFIG/functions.zsh" \
        "$ZSH_CONFIG/mangit.zsh" \
        "$ZSH_CONFIG/env-loader.zsh" \
        "$ZSH_CONFIG/vendor/zsh-autosuggestions/zsh-autosuggestions.zsh" \
        "$ZSH_CONFIG/vendor/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh" \
        $ZSH_CONFIG/plugins/*.plugin.zsh(N.) \
        $ZSH_CONFIG/widgets/*.widget.zsh(N.) \
        $ZSH_CONFIG/autoloaded/*(N.)
    do
        [[ "$f" == *.zwc ]] && continue
        if [[ -s "$f" && (! -s "${f}.zwc" || "$f" -nt "${f}.zwc") ]]; then
            # -U: the output must not depend on the aliases of the compiling shell
            zcompile -U "$f" 2>/dev/null
        fi
    done

    (( ${+lock_fd} )) && zsystem flock -u "$lock_fd" 2>/dev/null
}
zwc_watcher &!

# [[ -s "$HOME/.rvm/scripts/rvm" ]] && source "$HOME/.rvm/scripts/rvm" # Load RVM into a shell session *as a function*
# vim: ft=zsh
