# shellcheck shell=sh
# shellcheck disable=SC2034  # HOST_COLOUR is read by the sourcing script
#
# The host -> colour table shared by zshrc (prompt) and bin/claude-statusline
# (status line badge). Sourced by both, so it must stay POSIX and fork-free.
#
# host_colour HOST sets HOST_COLOUR to a terminal palette index 0-15 (zsh
# `%F{n}`; the statusline turns it into an SGR background code).

host_colour() {
    case "$1" in
    daysy) HOST_COLOUR=3 ;;       # yellow
    weddle) HOST_COLOUR=2 ;;      # green
    cybersonic) HOST_COLOUR=5 ;;  # magenta
    jetson-orin) HOST_COLOUR=6 ;; # cyan
    watson) HOST_COLOUR=7 ;;      # white
    strproxy) HOST_COLOUR=9 ;;    # bright red
    *) HOST_COLOUR=9 ;;           # bright red
    esac
}
