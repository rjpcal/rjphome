# -*- shell-script -*-
#
# Startup file for interactive zsh (installed as ~/.zshrc).
#
# Rob Peters <rjpeters at klab dot caltech dot edu>
#
# Shared with bash:
#   ~/.shenv      environment (PATH, MANPATH, LS_COLORS, EDITOR, ...)
#   ~/.shaliases  interactive aliases and small functions
# Both are plain sh. They're sourced here under `emulate sh`, so
# unquoted-variable word splitting works there just as in bash.
#
# Machine-local zsh-only additions: ~/.zshrc_local
# See docs/zsh-migration.md for the reasoning behind this layout.
######################################################################

setopt pipe_fail 2>/dev/null

######################################################################
# Environment shared with bash

if [[ -r ~/.shenv ]]; then
    emulate sh -c '. ~/.shenv'
fi

# drop duplicate PATH/MANPATH entries (path/manpath are zsh's array views)
typeset -U path manpath

######################################################################
# Startup messages (same as bashrc)

if [[ $ARCH == unknown ]]; then
    print "Warning: unknown architecture, setting ARCH to 'unknown'"
fi

if [[ $LOCATION == unknown ]]; then
    print "Warning! Location unknown!"
else
    print "Location is '$LOCATION'"
fi

######################################################################
# Options

setopt interactive_comments   # allow "# note" on the command line (off by default in zsh)
setopt prompt_subst           # expand $(...) and $VAR in PROMPT (needed for __git_ps1)
setopt no_beep

zmodload zsh/datetime         # EPOCHSECONDS, EPOCHREALTIME, strftime
autoload -Uz add-zsh-hook

######################################################################
# History
#
# Unlike bashrc (HISTFILE=""), keep a real history file: zsh appends
# each command as it finishes, so concurrent terminals don't clobber
# each other. Each terminal still keeps its own in-memory history
# (no share_history).

HISTFILE=~/.zsh_history
HISTSIZE=10000
SAVEHIST=10000
setopt extended_history         # save start time + duration; see `history -i` / `fc -liD`
setopt inc_append_history_time  # write each entry when the command finishes

######################################################################
# Raw history log, one file per terminal session, same naming and
# line format as the bash PROMPT_COMMAND version:
#
#   pwd=DIR user=USER uid=UID status=N elapsed=S.SSSs //// NUM  [TIME] COMMAND
#
# (status= and elapsed= are new; bash can't easily get them.)
# The first line records the login itself.

_rjp_histfmt='[%Y-%m-%d %H:%M:%S %Z %a]'

mkdir -p ~/home/history
strftime -s _rjp_day %Y%m%d $EPOCHSECONDS
HISTFILERAW=~/home/history/${_rjp_day}-${LOCATION}-${HOST}-${TTY:t}.raw
unset _rjp_day

_rjp_rawlog ()
{
    print -r -- "$*" >> $HISTFILERAW
}

strftime -s _rjp_stamp $_rjp_histfmt $EPOCHSECONDS
if [[ -z $SSH_CONNECTION ]]; then
    _rjp_rawlog "pwd=$PWD user=$USER uid=$UID //// 0 $_rjp_stamp console login $TTY"
else
    _rjp_rawlog "pwd=$PWD user=$USER uid=$UID //// 0 $_rjp_stamp ssh connection $SSH_CONNECTION"
fi
unset _rjp_stamp

_rjp_cmd_line=""

# runs after Enter, just before the command executes; $1 is the command line
_rjp_log_preexec ()
{
    _rjp_cmd_line=$1
    _rjp_cmd_histno=$HISTCMD
    _rjp_cmd_pwd=$PWD
    _rjp_cmd_start=$EPOCHREALTIME
    strftime -s _rjp_cmd_stamp $_rjp_histfmt $EPOCHSECONDS
}

# runs before each prompt; logs the command that just finished
_rjp_log_precmd ()
{
    local cmd_status=$?
    [[ -n $_rjp_cmd_line ]] || return 0   # empty line, or first prompt
    local elapsed
    printf -v elapsed '%.3f' $(( EPOCHREALTIME - _rjp_cmd_start ))
    _rjp_rawlog "pwd=$_rjp_cmd_pwd user=$USER uid=$UID status=$cmd_status elapsed=${elapsed}s //// $_rjp_cmd_histno  $_rjp_cmd_stamp $_rjp_cmd_line"
    _rjp_cmd_line=""
}

add-zsh-hook preexec _rjp_log_preexec
add-zsh-hook precmd _rjp_log_precmd     # keep this the first precmd hook so $? is intact

######################################################################
# Prompt: same layout and colors as bashrc's setup_prompt, e.g.
#
#   [host en_US.UTF-8 14:03:27 1234] (main)$       local
#   ((host en_US.UTF-8 14:03:27 1234)) (main)$     over ssh
#
# The time has seconds, and it's rewritten when you press Enter (see
# zle-line-finish below), so scrollback shows when each command started.

source ~/.git-prompt.sh

_rjp_setup_prompt ()
{
    local token=${1:-'$'}
    local e=$'\e'

    # Attribute codes: 00=none 01=bold 04=underscore 05=blink 07=reverse 08=concealed
    # Text colors:     30=black 31=red 32=green 33=yellow 34=blue 35=magenta 36=cyan 37=white
    # Backgrounds:     40=black 41=red 42=green 43=yellow 44=blue 45=magenta 46=cyan 47=white
    local bkg=40
    local color="$bkg;37;1;4"  # default color is bold-white-on-black
    case $USER in
        # Only set the colors if the user is me!
        rjpeters)
            case $HOST in
                sideswipe*|laserbeak*|cosmos*)
                    color="$bkg;33;1;4" ;; # yellow on black
                mirage*|computron*|nosecone*|wheeljack*)
                    color="$bkg;35;1;4" ;; # magenta on black
                *.klab.caltech.edu|montaigne|hume*)
                    color="$bkg;32;1;4" ;; # green on black
                ilab*|iLab*)
                    color="$bkg;31;1;4" ;; # red on black
                fortune*)
                    color="$bkg;34;1;4" ;; # blue on black
                quantum*|hpc-master*|bumblebee|buzzsaw*|bluestreak*|jetfire*)
                    color="$bkg;36;1;4" ;; # cyan on black
            esac
            ;;
        root)
            color="41;37;1;4" ;; # root gets bold-white-on-red
    esac

    # hostname, $LANG, current time, history number
    local content='%m $LANG %D{%H:%M:%S} %!'

    if [[ $USER != rjpeters && $USERNAME != rjpeters ]]; then
        content="%n@${content}"
        token='#'
    fi

    local esc1="" esc2="" gitesc=""
    if [[ $TERM != dumb ]]; then
        esc1="%{${e}[${color}m%}"    # prompt text attributes
        esc2="%{${e}[0m%}"           # restore defaults after the prompt
        gitesc="%{${e}[31;1;4m%}"    # git branch: bold red
    fi

    local open='[' close=']'
    if [[ -n $SSH_CLIENT ]]; then
        open='((' close='))'
    fi

    PROMPT="${esc1}${open}${content}${close}${gitesc}"'$(__git_ps1)'"${esc1}${token}${esc2} "
}

_rjp_setup_prompt

# Rewrite the prompt (and so its clock) at the moment Enter is pressed.
_rjp_stamp_prompt ()
{
    zle reset-prompt
}
zle -N zle-line-finish _rjp_stamp_prompt

# Terminal window title: dir(branch)@host, as in bashrc
_rjp_title_precmd ()
{
    [[ $TERM == xterm* ]] || return 0
    local git=$(__git_ps1)
    print -Pn -- "\e]0;%1~${git//\%/%%}@%M\a"
}
add-zsh-hook precmd _rjp_title_precmd

######################################################################
# Completion
#
# zsh defaults already match the old inputrc: list on ambiguous
# completion after inserting any common prefix (show-all-if-ambiguous
# Off), file-type marks in lists (visible-stats), trailing / on
# symlinked dirs (mark-symlinked-directories), no pager (page-completions
# Off).

autoload -Uz compinit && compinit
zstyle ':completion:*' menu select                       # arrow keys move through a list
zstyle ':completion:*' list-colors ${(s.:.)LS_COLORS}    # color matches like ls
LISTMAX=200      # ask before showing more than this many (completion-query-items)

######################################################################
# Key bindings: zsh doesn't read ~/.inputrc; these mirror it.

bindkey -e

# Home/End (xterm-style and macOS Terminal-style sequences)
bindkey '\e[1~' beginning-of-line
bindkey '\e[4~' end-of-line
bindkey '\e[H'  beginning-of-line
bindkey '\e[F'  end-of-line
bindkey '\eOH'  beginning-of-line
bindkey '\eOF'  end-of-line

# Delete/Insert
bindkey '\e[3~' delete-char
bindkey '\e[2~' quoted-insert

# Ctrl-left/right (and Esc-left/right) move by word
bindkey '\e[1;5C' forward-word
bindkey '\e[1;5D' backward-word
bindkey '\e[5C'   forward-word
bindkey '\e[5D'   backward-word
bindkey '\e\e[C'  forward-word
bindkey '\e\e[D'  backward-word

# Treat only letters and digits as word characters, like readline
# (zsh's default also counts /, -, . and others as part of a word).
WORDCHARS=''

######################################################################
# Aliases and functions shared with bash

if [[ -r ~/.shaliases ]]; then
    emulate sh -c '. ~/.shaliases'
fi

# Note: no `which` alias needed; zsh's builtin `which` already reports
# aliases and functions.

######################################################################
# Stop logging and saving history for the rest of this shell

offtherecord ()
{
    add-zsh-hook -d preexec _rjp_log_preexec
    add-zsh-hook -d precmd _rjp_log_precmd
    fc -p          # switch to a fresh in-memory history that isn't saved
    _rjp_setup_prompt '*'
}

######################################################################
# Machine-local zsh-only additions

if [[ -r ~/.zshrc_local ]]; then
    source ~/.zshrc_local
fi

######################################################################
# Optional live clock: set RJP_LIVE_CLOCK=1 (e.g. in ~/.zshrc_local,
# which is why this block comes last) to redraw the prompt every second
# while idle. Skipped during completion and history search, which a
# redraw would disrupt.
if [[ -n $RJP_LIVE_CLOCK ]]; then
    TMOUT=1
    TRAPALRM ()
    {
        case $WIDGET in
            *complete*|*search*|*menu*) ;;
            *) zle && zle reset-prompt ;;
        esac
    }
fi
