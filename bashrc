#!/bin/bash -*- shell-script -*-
#
# Rob Peters <rjpeters at klab dot caltech dot edu>
#
######################################################################

case $BASH_VERSION in
    2.*)
	:
	;;
    *)
	set -o pipefail
	;;
esac

######################################################################
# Setup PS1 variable to define command-line prompt

function setup_prompt ()
{
    if test $# -gt 0; then
	local default_prompt_token=$1
    else
	local default_prompt_token="$"
    fi

    #"\e[" is the start of the escape sequence
    #"1" means bold
    #"m" is end of escape sequence.

    # Attribute codes:
    # 00=none 01=bold 04=underscore 05=blink 07=reverse 08=concealed
    # Text color codes:
    # 30=black 31=red 32=green 33=yellow 34=blue 35=magenta 36=cyan 37=white
    # Background color codes:
    # 40=black 41=red 42=green 43=yellow 44=blue 45=magenta 46=cyan 47=white

    # Apparently older bash versions don't have the \A sequence for
    # substituting the time in 24-hour format, so we use the 12-hour am/pm
    # sequence \@ instead

    local bkg=40
    local prompt_color="$bkg;37;1;4"  # default color is bold-white-on-black
    case $USER in
	# Only set the colors if the user is me!
	rjpeters)
	    case `hostname` in
		sideswipe*|laserbeak*|cosmos*)
		    prompt_color="$bkg;33;1;4" # yellow on black
		    ;;
		mirage*|computron*|nosecone*|wheeljack*)
		    prompt_color="$bkg;35;1;4" # magenta on black
		    ;;
		*.klab.caltech.edu|montaigne|hume*)
		    prompt_color="$bkg;32;1;4" # green on black
		    ;;
		ilab*|iLab*)
		    prompt_color="$bkg;31;1;4" # red on black
		    ;;
		fortune*)
		    prompt_color="$bkg;34;1;4" # blue on black
		    ;;
		quantum*|hpc-master*|bumblebee|buzzsaw*|bluestreak*|jetfire*)
		    prompt_color="$bkg;36;1;4" # cyan on black
		    ;;
	    esac
	    ;;

	root)
	    prompt_color="41;37;1;4" # root gets bold-white-on-red
	    ;;
    esac

    local escape1=""
    local main_prompt=""
    local prompt_content=""
    local escape2=""
    local term_title=""

    # This fragment: [\h \@ \!]$ is the actual prompt itself, giving
    # the hostname, the current time, and the history number

    case $BASH_VERSION in
	2.02*|2.04*|2.05.0*)
	    # [hostname HH:MMam/pm]$
	    prompt_content="\h \$LANG \@ \!"
	    ;;
	*)
	    # [hostname HH:MM]$
	    prompt_content="\h \$LANG \A \!"
	    ;;
    esac

    case $USER in
	rjpeters)
	    prompt_token=$default_prompt_token
	    ;;
	*)
	    case $USERNAME in
		rjpeters)
		    prompt_token=$default_prompt_token
		    ;;
		*)
		    prompt_content="\u@${prompt_content}"
		    prompt_token="#"
		    ;;
	    esac
	    ;;
    esac

    case $TERM in
	dumb)
	    escape1=""
	    escape2=""
	    gitescape=""
	    ;;
	*)
            # This fragment: \[\e[${prompt_color}m\] is for setting
            # the text properties (color, bold, underlining, etc.) of
            # the prompt text
            escape1="\[\e[${prompt_color}m\]"

	    # This fragment: \[\e[0m\] is for restoring the text
	    # properties to their default values following the prompt
	    escape2="\[\e[0m\]"

	    gitescape="\[\e[31;1;4m\]"
    esac

    case $SSH_CLIENT in
	"")
	    main_prompt="${escape1}[${prompt_content}]${gitescape}\$(__git_ps1)${escape1}$prompt_token${escape2}"
	    ;;
	*)
	    main_prompt="${escape1}((${prompt_content}))${gitescape}\$(__git_ps1)${escape1}$prompt_token${escape2}"
	    export SSH_CLIENT
	    ;;
    esac

    case $TERM in
	xterm*)
	    case $LOCATION in
		sideswipe)
	            # hmm, with gnome-terminal 2.14, we need to drop
	            # the bracketing \[ and \], because with those we
	            # get extra cursor flicker
		    term_title="\e]0;\W\$(__git_ps1)@\H\a"
		    ;;

		*)

	            # This fragment: \[\e]0;\w@\H\a\] is for setting
	            # the window title of the containing terminal
		    term_title="\[\e]0;\W\$(__git_ps1)@\H\a\]"
		    ;;
	    esac
	    ;;
	*)
	    term_title=""
	    ;;
    esac

    PS1="${main_prompt}${term_title} "
}

######################################################################
# No-op function to facilitate comments in the history files

function offtherecord ()
{
    unset PROMPT_COMMAND
    unset HISTFILE
    setup_prompt '*'
}

######################################################################
# main initialization code

# Environment shared with zsh: PATH, MANPATH, LS_COLORS, EDITOR, etc.
# Also sources ~/.shenv_local and ~/.shenv_$LOCATION.
if test -r ~/.shenv; then
    . ~/.shenv
fi

case $- in
    *i*)  # interactive shell

	source $HOME/.git-prompt.sh

	if test x$ARCH = xunknown; then
	    echo "Warning: unknown architecture, setting ARCH to 'unknown'"
	fi

	if test x$LOCATION = xunknown; then
	    echo "Warning! Location unknown!"
	else
	    echo "Location is '$LOCATION'"
	fi

	if test x$COLORTERM = xgnome-terminal && test x$TERM = xxterm; then
	    # Ubunutu default bashrc looks for "xterm-color" when
	    # deciding whether to colorize the prompt; however
	    # xterm-color does not support fancy lsb init-functions
	    # because "/usr/bin/tput hpa 60" does not work with
	    # xterm-color
	    export TERM=xterm-color
	fi

	FIGNORE=""   # filename suffixes to be ignored by completion
	HISTSIZE=500 # number of commands to store in history
	HISTTIMEFORMAT="[%Y-%m-%d %H:%M:%S %Z %a] " # stftime format for storing in history
	#HISTFILE=$HOME/home/history/`date +%Y%m%d`-$LOCATION-`hostname`-$(basename `tty`)
	HISTFILE=""
	HISTFILERAW=$HOME/home/history/`date +%Y%m%d`-$LOCATION-`hostname`-$(basename `tty`).raw

	mkdir -p $HOME/home/history

	setup_prompt

	if test "x$SSH_CONNECTION" = "x"; then
	    GET_LAST_HISTORY_COMMAND="echo 0 `date \"+$HISTTIMEFORMAT\"` console login `tty`"
	else
	    GET_LAST_HISTORY_COMMAND="echo 0 `date \"+$HISTTIMEFORMAT\"` ssh connection $SSH_CONNECTION"
	fi

	PREV_PWD=$PWD
	PROMPT_COMMAND="echo \"pwd=\$PREV_PWD user=\$USER uid=\$UID //// \`\$GET_LAST_HISTORY_COMMAND\`\" >> $HISTFILERAW; PREV_PWD=\$PWD; GET_LAST_HISTORY_COMMAND='history 1'"

	# aliases and functions shared with zsh
	if test -r ~/.shaliases; then
	    . ~/.shaliases
	fi

	# keep this last
	if which -i which < /dev/null > /dev/null 2>&1; then
	    alias which='alias | which -i'
	fi

        # specify location of readline startup file
	export INPUTRC=${HOME}/.inputrc

	export COLUMNS
	;;
    *)    # non-interactive shell
	;;
esac

### Output from cron jobs gets sent to $MAILTO
export MAILTO=rjpcal@gmail.com

### Source bash-specific local init files, if they exist
### (for settings shared with zsh, prefer ~/.shenv_local and ~/.shenv_$LOCATION)
if test -r ~/.bashrc_local; then
    . ~/.bashrc_local
fi

if test -r ~/.bashrc_$LOCATION; then
    . ~/.bashrc_$LOCATION
fi
