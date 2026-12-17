#!/bin/zsh
# Read by every zsh, interactive or not (scripts, `ssh host cmd`, agent
# shells), so this is where PATH is built, as the zsh manual prescribes. Keep
# it cheap and silent: no output, no subprocesses, nothing that assumes a tty.
# Interactive setup belongs in zshrc.
#
# zprofile sources this file again: on macOS /etc/zprofile runs path_helper
# after this file, which pushes every dir below behind /usr/bin. Re-running
# restores the order, and `typeset -U` drops the duplicates that leaves, and
# the ones nested shells would pile up.

typeset -U path

# Static rather than `eval "$(brew shellenv)"`, which forks a bash script
# on every zsh start. HOMEBREW_PREFIX is all zshrc needs (completions).
if [[ -d /opt/homebrew ]]; then
    export HOMEBREW_PREFIX=/opt/homebrew
    path=(/opt/homebrew/bin /opt/homebrew/sbin $path)
fi

path=(~/.dotfiles/bin ~/.dotfiles/private/bin(N) ~/.local/bin ~/.cargo/bin $path ~/.orbstack/bin(N))

# mise's shims, appended last. `mise activate` only runs from .zshrc, so
# without this a non-interactive shell sees none of the mise-managed tools ---
# which is how a yazi launched outside a prompt lost tree-sitter and silently
# previewed everything through bat. The systemd units in systemd/user/ already
# put this directory on PATH for the same reason. Appending (not prepending)
# keeps activate's real bin dirs first in an interactive shell, so the shims
# cost nothing there; each shim exec re-enters mise, at roughly 30ms.
path+=(~/.local/share/mise/shims)

export RUBY_YJIT_ENABLE=true
export EDITOR="ms"
export EXT_MIDI_OUT_DEVICE_NAME="Maschine 2 Virtual Input"
# Rex draws kitty graphics but isn't on Claude Code's terminal allowlist; the
# image-preview@ben plugin needs this to draw images under Read calls.
[[ $TERM_PROGRAM == rex ]] && export CLAUDE_CODE_FORCE_TERMINAL_IMAGES=1
# The oldest macOS that mise locks conda: tools for. Off a Mac it assumes 13.0,
# which is too old for Ghostscript's build; a Mac uses its own version.
[[ $OSTYPE == linux* ]] && export CONDA_OVERRIDE_OSX=14.5
