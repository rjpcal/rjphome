# -*- shell-script -*-
#
# Startup file for zsh login shells (installed as ~/.zprofile).
# The zsh counterpart of ~/.profile.
#
# Order for an interactive login zsh (e.g. every macOS Terminal tab):
#   /etc/zshenv  ~/.zshenv  /etc/zprofile  ~/.zprofile  /etc/zshrc  ~/.zshrc
# macOS's /etc/zprofile runs path_helper, which rewrites PATH. That is
# why PATH is set in ~/.shenv (sourced from ~/.zshrc), not in ~/.zshenv.

# This doesn't exist universally
if [[ -x /usr/games/bin/fortune ]]; then
    /usr/games/bin/fortune -a
elif [[ -x /usr/games/fortune ]]; then
    /usr/games/fortune
fi
