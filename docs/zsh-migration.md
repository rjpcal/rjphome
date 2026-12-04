# zsh migration

Goal: use zsh as the interactive shell, keep bash for scripts, and share
environment settings between the two from one place.

## Layout

| Repo file   | Installed as   | Shell(s)                  | Contents |
|-------------|----------------|---------------------------|----------|
| `shenv`     | `~/.shenv`     | both                      | PATH, MANPATH, LD_LIBRARY_PATH, LS_COLORS, EDITOR, LOCATION/ARCH detection, misc exports. Plain POSIX sh, silent. |
| `shaliases` | `~/.shaliases` | both, interactive only    | `ls`/`pwd`/`matlab`/`semacs` aliases, `histnote`, `jv`. Plain POSIX sh. |
| `bashrc`    | `~/.bashrc`    | bash                      | pipefail, PS1, PROMPT_COMMAND raw log, `which` alias, `offtherecord`. |
| `profile`   | `~/.profile`   | bash login                | fortune, then `~/.bashrc` (unchanged). |
| `zshrc`     | `~/.zshrc`     | zsh interactive           | prompt, history, raw log via hooks, completion, key bindings, `offtherecord`. |
| `zprofile`  | `~/.zprofile`  | zsh login                 | fortune. |

Machine-local files (not in the repo):

| File                                    | Read by    |
|-----------------------------------------|------------|
| `~/.location`                           | both (sets `$LOCATION`) |
| `~/.shenv_local`, `~/.shenv_$LOCATION`  | both, at the end of `shenv` |
| `~/.bashrc_local`, `~/.bashrc_$LOCATION`| bash only, at the end of `bashrc` (as before) |
| `~/.zshrc_local`                        | zsh only, at the end of `zshrc` |

## Trying it

`~/.bashrc` is a symlink into this repo, so **run `make` right after
checking out this branch**. Otherwise the new `bashrc` won't find
`~/.shenv` and new bash shells will start without PATH etc.

    git checkout zsh-conversion
    make            # adds the ~/.shenv ~/.shaliases ~/.zshrc ~/.zprofile symlinks
    zsh -l          # try it in one terminal; your login shell is still bash

When happy: `chsh -s /bin/zsh`. Scripts are unaffected either way, since
they pick their interpreter from the `#!` line.

## Decision log

**2026-12-04: zsh for interactive use, bash for scripts.** Scripts keep
`#!/bin/bash` / `#!/usr/bin/env bash`; only sourced files and interactive
functions need to work in zsh.

**2026-12-04: shared settings live in plain-sh files sourced by both
shells.** zsh sources them with `emulate sh -c '. file'`, so they keep
bash/sh word-splitting rules, and functions defined in them (e.g. `jv`)
also run under sh rules in zsh. Rejected: duplicating settings in both rc
files (they drift), and putting them in `~/.zshenv` (see next).

**2026-12-04: zsh sources `~/.shenv` from `~/.zshrc`, not `~/.zshenv`.**
On macOS, `/etc/zprofile` runs `path_helper`, which reorders PATH after
`~/.zshenv` has run. Sourcing from `~/.zshrc` also matches bash, where
`~/.bashrc` sets everything for every interactive shell. `~/.zshenv`
stays absent because every zsh script reads it.

**2026-12-04: zsh prompt redraws at Enter.** `zle-line-finish` runs
`zle reset-prompt`, so the time in scrollback is when each command
started rather than when the prompt was drawn. The zsh prompt shows
seconds (`%D{%H:%M:%S}`); otherwise layout and per-host colors match
bash's `setup_prompt`. The bash prompt is unchanged.

**2026-12-04: live ticking clock is opt-in** (`RJP_LIVE_CLOCK=1`, e.g. in
`~/.zshrc_local`). Redrawing every second interferes with completion
menus and history search; the trap skips those widgets, but the redraw
at Enter is what matters for transcripts.

**2026-12-04: raw history log keeps the bash format, plus two fields.**
zsh writes it from `preexec`/`precmd` hooks to the same
`~/home/history/DATE-LOCATION-HOST-TTY.raw` files, with `status=` and
`elapsed=` added before `////`. Empty command lines aren't logged (the
bash version logs the previous command again).

**2026-12-04: zsh keeps a real history file** (`~/.zsh_history`, 10000
entries, `extended_history` + `inc_append_history_time`), unlike bash's
`HISTFILE=""`. zsh appends per command, so concurrent terminals don't
overwrite each other. `offtherecord` switches to an unsaved in-memory
history with `fc -p`.

**2026-12-04: readline settings mirrored with `bindkey`.** zsh doesn't
read `~/.inputrc`. Added macOS-style Home/End sequences (`\e[H`, `\e[F`)
and `WORDCHARS=''` so word motion stops at `/`, `-`, `.` as readline does.
zsh's completion defaults already match the inputrc's completion settings.

**2026-12-04: dropped in zsh:** the `which` alias (zsh's builtin `which`
already reports aliases and functions), the gnome-terminal
`TERM=xterm-color` workaround, and the `INPUTRC`/`COLUMNS` exports.

**2026-12-04: small bash fixes made during the split.** `set -o pipefail`
now applies to bash 5 too (it used to print "unknown bash version" and
skip it). Removed a stray csh `breaksw` from the `hp9000s700` case. The
`ls` alias probe lists `/` instead of `~/.bashrc`. Removed a leftover
debug `echo $#` from `jv`.

**2026-12-04: `MAILTO` left where it was, in `bashrc` only**, pending a
decision (see backlog). zsh shells don't set it.

## Backlog

Tags suggest model/effort for code tasks; `[manual]` items are for Rob
on each machine.

- [ ] `[manual]` On each machine, move environment settings from
      `~/.bashrc_local` / `~/.bashrc_$LOCATION` into `~/.shenv_local` /
      `~/.shenv_$LOCATION` so zsh gets them too. Leave bash-only bits
      (bash syntax, readline) where they are.
- [ ] `[manual]` If `compinit` warns about insecure directories (common
      with Homebrew), run `compaudit` and fix the group-write permission
      it reports.
- [ ] `[opus/medium]` `shenv` sets PATH from scratch, discarding what
      macOS `path_helper` and Homebrew (`/opt/homebrew/bin`) provide unless
      a local file adds them back. Decide whether to prepend to the
      inherited PATH or add `brew shellenv` to `shenv`.
- [ ] `[sonnet/low]` `MAILTO`: an exported shell variable has no effect
      on cron (cron reads `MAILTO` from the crontab). Move it to the
      crontab or delete it.
- [ ] `[sonnet/low]` Prune settings that no longer apply: Fink,
      `hp9000s700`, `PVM_ROOT`, `CVS_RSH`, the bash-2.x branches in
      `setup_prompt`, the `bashrc_{klab,ilab,laserbeak,buzzsaw,fortune}`
      files, and `cshrc`/`login` if tcsh is no longer used anywhere.
- [ ] `[sonnet/medium]` Optional `RPROMPT` showing the last command's
      duration and exit status, so transcripts carry end times too.
- [ ] `[sonnet/medium]` Consider replacing `git-prompt.sh` with zsh's
      built-in `vcs_info` for the zsh prompt (bash would keep
      `git-prompt.sh`).
