# Zsh Startup Performance

Benchmark-driven optimization notes for this config. Last measured 2026-12-08 on
an Apple Silicon Mac.

## Current Numbers

| Scenario | Command / Method | Mean / Median |
|----------|------------------|---------------|
| Interactive (`-c exit`) | `zsh -i -c exit` (hyperfine, 15 runs) | **12.4 ms** ± 0.2 ms |
| Login (`-c exit`) | `zsh -l -i -c exit` (hyperfine, 15 runs) | **14.6 ms** ± 0.2 ms |
| Real PTY Interactive (`/tmp`) | PTY `120x40` `zsh -i` to first `➜` | **29.1 ms** (median) |
| Real PTY Interactive (dirty git) | PTY `120x40` `zsh -i` to first `➜` | **34.4 ms** (median) |
| Real PTY Login (`/tmp`, logo+fortune) | PTY `120x40` `zsh -li` to first `➜` | **33.6 ms** (median) |
| Real PTY Login (dirty git, logo+fortune) | PTY `120x40` `zsh -li` to first `➜` | **40.0 ms** (median) |

History:

| Date | `zsh -i` | `zsh -l -i` | Real PTY `zsh -li` (dirty git) | Change |
|------|----------|-------------|--------------------------------|--------|
| ~2021 (pre-optimization) | ~180 ms | - | - | oh-my-zsh era baseline |
| ~2023 | ~36 ms | - | - | custom config, lazy loading |
| 2026-07-06 (before fix) | 53 ms | 92 ms | - | compinit cache had silently broken |
| 2026-07-06 (after fix) | 40 ms | 48 ms | - | compinit touch fix, brew shellenv inlined, forks removed |
| 2026-12-08 (before fix) | 33.9 ms | 48.4 ms | 117.7 ms (~200 ms cold) | baseline re-audit with real PTY profiling |
| 2026-12-08 (after fix) | **12.4 ms** | **14.6 ms** | **40.0 ms** (51 ms cold) | fixed broken `.zwc`, `zle -F` deferral, `gitstatus_start -a`, 0-fork+async git line stats, static `JAVA_HOME`, pre-rendered fortune cache, removed remaining forks |

## Methodology: Benchmark-Driven Optimization

Never optimize blind. The loop is:

1. **Measure the whole (both `-c exit` and real PTY)**: wall-clock startup time
   with statistical rigor.

   ```sh
   # Fast shell-init check (zshenv + zprofile + zshrc + zlogin):
   hyperfine --warmup 3 --runs 15 'zsh -i -c exit' 'zsh -l -i -c exit'
   # or without hyperfine:
   ./benchmark-shell-startup.zsh 10
   ```

   Benchmark *both* shell flavors *and* a real PTY:
   - `zsh -i -c exit` covers non-login init (`zshenv` + `zshrc`).
   - `zsh -l -i -c exit` adds `zprofile` + `zlogin` (but skips TTY-only prologue,
     `gitstatus_start`, and `precmd`).
   - **Real PTY to first prompt (`➜`)** measures what you actually feel in a
     terminal window or tmux pane — including `zlogin` TTY output, `gitstatusd`
     handshake, and every `precmd` hook:

   ```sh
   python3 -c '
   import os, pty, select, time, subprocess, fcntl, termios, struct
   def run(cmd, cwd):
       m, s = pty.openpty()
       fcntl.ioctl(s, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
       env = {k: v for k, v in os.environ.items() if k != "TMUX"}
       t0 = time.perf_counter()
       p = subprocess.Popen(cmd, stdin=s, stdout=s, stderr=s, cwd=cwd, env=env, close_fds=True)
       os.close(s); buf = b""
       while select.select([m], [], [], 5.0)[0]:
           buf += os.read(m, 4096)
           if b"\xe2\x9e\x9c" in buf: break
       dt = (time.perf_counter() - t0) * 1000
       os.write(m, b"exit\r"); os.close(m); p.wait(timeout=2)
       return dt
   for label, cmd, cwd in [("zsh -i /tmp", ["zsh", "-i"], "/tmp"),
                           ("zsh -li cwd", ["zsh", "-li"], os.getcwd())]:
       rs = sorted(run(cmd, cwd) for _ in range(5))
       print(f"{label:14s} median={rs[2]:5.1f}ms  runs={[round(x,1) for x in rs]}")
   '
   ```

2. **Profile the parts**: find where the time goes.

   ```zsh
   # Function-level profiling (finds compinit, prompt init, plugin costs):
   zsh -i -c 'zmodload zsh/zprof; source ~/.zshrc; zprof' | head -20

   # Line-level tracing with timestamps (finds slow top-level statements):
   zsh -i -c 'PS4=$'\''+%D{%s.%6.}:%N:%i> '\''; setopt xtrace; source ~/.zshrc' 2>/tmp/trace.log
   ```

3. **Measure suspects in isolation**: before touching anything, confirm the
   cost of a candidate with `$EPOCHREALTIME`:

   ```zsh
   zsh -c 'zmodload zsh/datetime; t0=$EPOCHREALTIME
           eval "$(/opt/homebrew/bin/brew shellenv)"
           printf "%.1fms\n" $(( ($EPOCHREALTIME-t0)*1000 ))'
   # => 19.9ms
   ```

4. **Change one thing, re-benchmark, keep or revert.** A change that saves
   less than the run-to-run noise (~3-5ms here) is not worth its complexity.

## Techniques Used in This Config

### 1. compinit dump caching — with the mtime pitfall

`compinit` scans every directory in `$fpath` and runs `compaudit` security
checks (~20ms). `compinit -C` skips all of that and just reads the cached
`~/.zcompdump` (~9.4ms raw, **~1.7ms** once compiled to `~/.zcompdump.zwc`).
This config takes the fast path when the dump is less than 24 hours old:

```zsh
if [[ -f "$HOME/.zcompdump"(#qNmh-24) ]]; then
  compinit -C
else
  compinit
  touch "$HOME/.zcompdump"   # <-- essential, see below
fi
```

**The pitfall**: `compinit` only rewrites the dump file when its *content*
changes (new/removed completions). If fpath is stable, the file's mtime never
advances, the 24h check fails forever, and every startup silently pays the
full compinit + compaudit cost. This exact bug cost this config ~20ms per
startup for two weeks before profiling caught it. The `touch` keeps the cache
signal valid: only the first shell of the day does the full rebuild.

Lesson: when a cache validity check depends on mtime, *you* own the mtime.
Don't assume the producer updates it.

### 2. Replace `eval "$(tool shellenv/init)"` with static exports

`eval "$(/opt/homebrew/bin/brew shellenv)"` forks brew (a ruby-adjacent shim)
on every login shell: **~20ms**. Its output is entirely static for a fixed
install location, so it is inlined in zprofile:

```zsh
export HOMEBREW_PREFIX="/opt/homebrew"
export HOMEBREW_CELLAR="/opt/homebrew/Cellar"
export HOMEBREW_REPOSITORY="/opt/homebrew"
fpath[1,0]="/opt/homebrew/share/zsh/site-functions"
export INFOPATH="/opt/homebrew/share/info:${INFOPATH:-}"
export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:$PATH"
```

This is safe here because `setopt noglobalrcs` (zshenv) already skips
`/etc/zprofile`'s path_helper, so PATH is fully hand-assembled anyway.

The same pattern applies to `/usr/libexec/java_home -v 17` (**~9.7ms** on every
login shell) and any `eval "$(X init zsh)"` (rbenv, pyenv, conda, mamba,
zoxide...). In `zprofile`, `JAVA_HOME` checks the static JDK path first and
falls back to `java_home` only if the JDK moves or is upgraded:

```zsh
if [[ -d "/Library/Java/JavaVirtualMachines/temurin-17.jdk/Contents/Home" ]]; then
  export JAVA_HOME="/Library/Java/JavaVirtualMachines/temurin-17.jdk/Contents/Home"
else
  export JAVA_HOME=$(/usr/libexec/java_home -v 17)
fi
```

The commented-out conda/mamba/rbenv blocks in `zshrc` are earlier casualties of
the same rule.

### 3. Prefer zsh builtins over forks

Every `$(command)` costs a fork+exec, roughly 1-3ms each on macOS. Zsh has
builtin equivalents for most startup-time queries:

| Fork | Builtin / lazy replacement | Where used | Saved |
|------|----------------------------|------------|-------|
| `$(uname -s)` | `case $OSTYPE in darwin*)...` | `zshenv` | ~2 ms |
| `$(tty)` | `$TTY` | `zprofile` (`GPG_TTY`) | ~2 ms |
| `$(date)` | `print -P '%D{...}'` | `zprofile` banner | ~2 ms |
| `$(uname -r \| grep microsoft)` | `[[ $SYSTEM == Linux && -r /proc/version && "$(</proc/version)" == *[Mm]icrosoft* ]]` | `zprofile`, `tizee-prompt.zsh` | ~4.2 ms |
| `$(dirname $0)` | `${0:h}` / `${${(%):-%N}:A:h}` | `zshrc` prompt path | ~2 ms |
| `if $(which cmake)` *(bug: ran `cmake`!)* | `(( ${+commands[cmake]} ))` | `alias.plugin.zsh` | ~4.7 ms |
| `[[ "$(command -v exa)" ]]` | `(( ${+commands[exa]} ))` | `alias.plugin.zsh` | ~0.5 ms |
| `CORES=$(sysctl -n hw.ncpu)` at load | lazy `yogit::_init_cores` on clone call | `yogit.plugin.zsh` | ~1.8 ms |
| `git rev-parse` + `md5` + `stat` + `head` + `tail` | `$VCS_STATUS_WORKDIR` + pure zsh key + `zstat` + `read` | `tizee-prompt.zsh` (`__git_line_stats`) | ~17.0 ms |
| `$(echo "$dir" \| /usr/bin/tr "/" " ")` | `"${(@s:/:)dir}"` | `tizee-prompt.zsh` (`__compress_path`) | ~2 ms |
| `$(tput cols)` / `$(tput lines)` | `$COLUMNS` / `$LINES` guarded by `[[ -t 1 ]]` | `zlogin` | ~8.4 ms (non-TTY) |

### 4. Defer non-critical plugin loading past first prompt (`zle -F`)

`zsh-syntax-highlighting` (~8ms) only matters once you start typing. A one-shot
`precmd` hook still runs *before* the first prompt paints — it only hides the
cost from `zsh -i -c exit`. To defer past the first prompt render with zero
forks, schedule a one-shot `zle -F` handler on `/dev/null` from `precmd`:

```zsh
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
    source "$ZSHDIR/vendor/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh"
  fi
}
add-zsh-hook precmd _schedule_syntax_highlighting
```

This genuinely moves ~8ms off the prompt-visible critical path.

### 5. Autoload functions instead of sourcing them

Every function in `autoloaded/` is registered with `autoload -Uz` (name only,
~0 cost) and its body is only parsed on first call:

```zsh
fpath=($ZSHDIR/autoloaded $HOME/.config/zfunc "${fpath[@]}")
autoload -Uz $fpath[1]/*(.:t)
```

Sourcing 20+ function files eagerly would parse thousands of lines at startup;
autoloading defers that to first use.

### 6. Compile scripts to wordcode (`.zwc`), off the critical path

zlogin runs `zwc_watcher &!` — a **disowned background job** protected by a
non-blocking `zsystem flock -t 0` lock so concurrent shells never race. It uses
a zero-fork mtime check (`"$f" -nt "${f}.zwc"`) and runs `zcompile "$f"` on
`.zcompdump`, core startup files, prompt/helper scripts, plugins, widgets,
vendor plugins, and autoloaded functions.

**Pitfall fixed (2026-12-08)**: The previous `zrecompile -pqn` passed an invalid
`-n` flag (`zrecompile` only accepts `-t`, `-q`, `-p`), causing it to exit 1
silently and produce zero `.zwc` files. Compiling `.zcompdump` alone cuts
`compinit -C` from ~9.4ms to ~1.7ms.

### 7. Keep the prompt asynchronous and zero-fork on the hot path

- `gitstatus_start -a` starts `gitstatusd` asynchronously at the top of `zshrc`
  so it boots in parallel with plugins and `compinit` (~12ms hidden); the first
  `precmd` completes the handshake in <1ms.
- `__git_line_stats` uses `$VCS_STATUS_WORKDIR`, pure-zsh cache keys, `zstat`
  (`zsh/stat`), and builtin `read` for a **0-fork cache hit (~0.08ms vs 17.1ms)**.
  When the 20s cache is stale or missing, it refreshes asynchronously via
  `zle -F` + `zle reset-prompt` instead of blocking the prompt for ~100ms.
- `zlogin` pre-renders the next `fortune | bubblesay` quote to
  `~/.cache/zsh/fortune_{large,small}.txt` in the background and prints the
  cached quote via `$(<file)` (**~0.1ms vs 24.3ms**).

## Benchmark Tooling in This Directory

| Script | Purpose |
|--------|---------|
| `benchmark-shell-startup.zsh [runs]` | Startup wall-clock: avg/median/min/max, no dependencies |
| `benchmark-plugins.zsh` | Per-plugin load cost |
| `bench` / `bench-with-expect` / `expect-run` | zimfw-style benchmark (spawns a real pty via expect) |

Prefer `hyperfine` when available — it handles warmup, outlier detection, and
statistical comparison between two variants:

```sh
hyperfine --warmup 3 'zsh -i -c exit' 'zsh -l -i -c exit'
```

## Pitfalls Checklist

- [ ] Benchmarking only `zsh -i -c exit` and missing real-PTY `precmd`, `gitstatus_start`, and `zlogin` costs
- [ ] Deferring to `precmd` instead of `zle -F` (hides cost from `-c exit` without improving first-prompt latency)
- [ ] Silent `.zwc` failure (`zrecompile -pqn` invalid flag) — verify `.zwc` files actually exist on disk
- [ ] mtime-based cache whose producer never bumps the mtime (compinit)
- [ ] `eval "$(tool init)"` or `$(/usr/libexec/java_home ...)` accumulating over the years
- [ ] `if $(which tool)` actually executing `tool` on every startup instead of `(( ${+commands[tool]} ))`
- [ ] Trusting a years-old "already optimized" label — caches rot silently; re-profile occasionally
- [ ] Comparing single runs instead of distributions (first run after edit pays `.zwc` recompile + cold cache; always warm up)
