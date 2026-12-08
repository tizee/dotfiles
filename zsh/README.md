# tz-zshconfig

Hand-rolled zsh config. Startup: **~12ms** interactive, **~15ms** login (`-c exit`),
**~34–40ms** real PTY to first prompt (see [PERFORMANCE.md](./PERFORMANCE.md) for
methodology, real-PTY benchmarks, and techniques).

## Why not use `oh-my-zsh`?

It prevent me from customizing the Zsh the way I want, i.e., setup my own zsh configuration from bottom up.

Another drawback for me is that each time after updating oh-my-zsh I could find lots of useless files has been modified.

For pursuing a minimal and clean config, I decide to setup my own config. It's not easy but really fun.

By setting up your own config, you will learn:

1. Zsh prompt configuration

2. Zsh prompt variables

3. bash-compatible zsh script

## Benchmark

Startup time is tracked with a benchmark-driven workflow — measure, profile
with zprof, change one thing, re-measure. Full write-up with all optimization
techniques (compinit caching, fork elimination, deferred loading, zwc
compilation) lives in [PERFORMANCE.md](./PERFORMANCE.md).

```sh
# quick check (no dependencies)
./benchmark-shell-startup.zsh 10

# preferred (statistics + warmup)
hyperfine --warmup 3 'zsh -i -c exit' 'zsh -l -i -c exit'
```

| Scenario | Mean / Median |
|----------|---------------|
| `zsh -i -c exit` (interactive) | **12.4 ms** |
| `zsh -l -i -c exit` (login) | **14.6 ms** |
| Real PTY `zsh -i` to first `➜` (`/tmp` / dirty git) | **29.1 ms** / **34.4 ms** |
| Real PTY `zsh -li` to first `➜` (`/tmp` / dirty git, logo+fortune) | **33.6 ms** / **40.0 ms** |

## Directory Structure

```
zsh/
├── autoloaded/       # Functions autoloaded by zsh (in fpath)
├── plugins/          # Plugin files loaded at startup
├── vendor/           # Third-party plugins and completions
├── widgets/          # ZLE widgets (*.widget.zsh)
├── PERFORMANCE.md    # Startup optimization notes and benchmarks
└── benchmark-*.zsh   # Benchmark scripts
```

## File Loading Order

The `~/.zshrc` loads components in this order:

1. **Prompt & async gitstatus** (`zsh/tizee-prompt.zsh`) - Spawns `gitstatusd` asynchronously (`-a`) so it boots in parallel with the rest of startup
2. **Environment & options** - `ZSHDIR`, history, globbing
3. **Editing plugins** - `zsh-autosuggestions` loaded eagerly; `zsh-syntax-highlighting` deferred past first prompt via `zle -F`
4. **Plugins & widgets** (`~/.config/zsh/plugins/*.plugin.zsh`, `widgets/*.widget.zsh`) - Loaded before `compinit`
5. **Completion system** (`compinit -C`) - Loaded from compiled `~/.zcompdump.zwc`
6. **Utility scripts** (`functions.zsh`, `mangit.zsh`, `env-loader.zsh`, `tabtab`)

### Critical: Plugin Loading Order

Plugins are loaded **before** `compinit`. This means:

- ✅ **OK**: Define functions, aliases, variables in plugins
- ❌ **NOT OK**: Use `compdef` in plugin files (it's not available yet)
- ✅ **OK**: Put completion files in `autoloaded/` directory (fpath)

### Completion System

Zsh completion works via `fpath` - a list of directories where completion files are stored.

```zsh
# In ~/.zshrc
fpath=($ZSHDIR/autoloaded $HOME/.config/zfunc "${fpath[@]}")
autoload -Uz compinit
compinit -C   # fast path; full rebuild + touch once per 24h (see PERFORMANCE.md)
```

**Two ways to add completions:**

| Method | Location | Format | When to use |
|--------|----------|--------|-------------|
| `#compdef` directive | `autoloaded/` | `#compdef cmdname` | Preferred - works with compinit |
| Inline `compdef` | Plugin file | `compdef _func func` | ❌ Fails - compdef not defined yet |

**Example - Correct completion file** (`autoloaded/_tmuxrawcapture`):

```zsh
#compdef tmuxrawcapture

_tmuxrawcapture() {
  local -a sessions
  sessions=(${(f)"$(tmux list-sessions -F "#{session_name}" 2>/dev/null)"})
  if [[ $#sessions -gt 0 ]]; then
    _describe 'tmux sessions' sessions
  else
    _message 'no tmux sessions'
  fi
}
```

**Common pitfalls:**

1. Using `compdef` in plugin files → "command not found: compdef"
2. Forgetting `#compdef` directive → completion not registered
3. Not using `local -a` for arrays → completion shows as single string

### Adding New Completions

1. Create file in `autoloaded/_cmdname`
2. Add `#compdef cmdname` shebang
3. Define `_cmdname()` function with completion logic
4. Reinitialize: `rm -f ~/.zcompdump* && exec zsh`

**Note:** `which _func` shows `# undefined` - this is normal. Functions are lazy-loaded via `autoload -X` to speed up shell startup.
