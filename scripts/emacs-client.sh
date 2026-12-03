#!/usr/bin/env bash
# ==============================================================================
# emacs-client.sh: Open files in a tty frame of the shared Emacs daemon
# ==============================================================================
# Opens the given files in a new terminal frame of the Emacs daemon named by
# EMACS_TTY_SERVER (default 'tty-server'). If the daemon is not running, starts
# it and waits until it accepts connections. ble.sh uses this script as its
# editor (`bleopt editor` in ~/.blerc).
#
# Finds emacs and emacsclient the same way the emacs-client function in
# ~/.bash_functions does (through ~/lib/os_compat.sh when it exists), so it
# works on macOS (/usr/local/bin, Emacs.app, Homebrew) and on Linux (/usr/bin).
#
# Arguments:
#   $@  Files to open, plus any extra emacsclient arguments.
#
# Environment Variables:
#   EMACS_TTY_SERVER  Daemon socket name (default: 'tty-server').
#
# Returns:
#   emacsclient's exit status, or 1 if the daemon could not be started.
#
# Usage Example:
#   ~/scripts/emacs-client.sh notes.txt
# ==============================================================================

[[ -f "${HOME}/lib/os_compat.sh" ]] && source "${HOME}/lib/os_compat.sh"

[[ -z "${EMACS_TTY_SERVER:-}" ]] && EMACS_TTY_SERVER="tty-server"
export EMACS_TTY_SERVER

if declare -F os::emacsclient_bin &>/dev/null; then
  emacsclient_bin="$(os::emacsclient_bin)"
  emacs_bin="$(os::emacs_bin)"
else
  emacsclient_bin="$(type -P emacsclient 2>/dev/null || echo /usr/local/bin/emacsclient)"
  [[ ! -x "${emacsclient_bin}" && -x /Applications/Emacs.app/Contents/MacOS/bin/emacsclient ]] && emacsclient_bin="/Applications/Emacs.app/Contents/MacOS/bin/emacsclient"
  [[ ! -x "${emacsclient_bin}" && -x /usr/bin/emacsclient ]] && emacsclient_bin="/usr/bin/emacsclient"
  emacs_bin="$(type -P emacs 2>/dev/null || echo /usr/local/bin/emacs)"
  [[ ! -x "${emacs_bin}" && -x /Applications/Emacs.app/Contents/MacOS/Emacs ]] && emacs_bin="/Applications/Emacs.app/Contents/MacOS/Emacs"
  [[ ! -x "${emacs_bin}" && -x /usr/bin/emacs ]] && emacs_bin="/usr/bin/emacs"
fi

declare -a editor_cmd
editor_cmd+=("${emacsclient_bin}" --create-frame --tty --socket-name="${EMACS_TTY_SERVER}")

if declare -F os::ensure_emacs_daemon &>/dev/null; then
  os::ensure_emacs_daemon --wait "${EMACS_TTY_SERVER}" || exit 1
elif ! "${emacsclient_bin}" --socket-name="${EMACS_TTY_SERVER}" --eval 't' &>/dev/null; then
  (nohup "${emacs_bin}" --daemon="${EMACS_TTY_SERVER}" &> "/tmp/emacs-${EMACS_TTY_SERVER}-server.log") & disown
  # Wait up to 10s for the new daemon to accept connections.
  for _ in {1..100}; do
    "${emacsclient_bin}" --socket-name="${EMACS_TTY_SERVER}" --eval 't' &>/dev/null && break
    sleep 0.1
  done
fi

EDITOR="'""${editor_cmd[*]}""'" exec "${editor_cmd[@]}" "$@"
