#!/usr/bin/env bash

export LOG_SCRIPT_NAME=
LOG_SCRIPT_NAME="$(basename "$0")"
[[ -z "${LOG_LEVEL:-}" ]] && export LOG_LEVEL=2
[[ -z "${LOG_FILE:-}" ]] && export LOG_FILE="/tmp/agent_notify.log"

source "${HOME}/lib/log_lib.sh"
if [[ -f "${HOME}/lib/os_compat.sh" ]]; then
  source "${HOME}/lib/os_compat.sh"
fi

function dispatch {
  log::debug "dispatch $*"
  "$@" &>/dev/null & disown
}

function run {
  log::debug "run $*"
  "$@"
}

function populate_tmux_info {
  local cli_tty=
  cli_tty=$(run ps -p "${PPID}" -o tty= | run awk '{print $1}')

  if [[ -n "${cli_tty}" ]] && [[ "${cli_tty}" != "?" ]]; then
    local full_tty="/dev/${cli_tty}"
    local tmux_info
    tmux_info=$(run tmux list-panes -a -F '#{pane_tty} #{session_name} #{window_name}' 2>/dev/null | run grep "^${full_tty} ")
    if [[ -n "${tmux_info}" ]]; then
      TMUX_SESSION=$(echo "${tmux_info}" | run awk '{print $2}')
      TMUX_WINDOW=$(echo "${tmux_info}" | run awk '{print $3}')
    fi
  fi
}

populate_tmux_info

TITLE="$1"
shift
BODY=$(cat<<EOF
Tmux Session: ${TMUX_SESSION:-UNKNOWN} Window: ${TMUX_WINDOW:-UNKNOWN}
$*
EOF
    )
FULL_MSG=$(cat<<EOF

${TITLE}
${BODY}
EOF
        )

_has_tmux_notify=0
if run type tmux-notify &>/dev/null; then
  _has_tmux_notify=1
fi

# 1. Send push notification via Google Knock if available
if [[ -r "${HOME}/.googlerc.d/lib/knock_resolver.sh" ]]; then
  source "${HOME}/.googlerc.d/lib/knock_resolver.sh"
  if knock::source &>/dev/null; then
    log::debug "knock sourced (${KNOCK_RELEASE_DIR:-})"
    KNOCK_SKIP_TMUX_NOTIFY="${_has_tmux_notify}" dispatch knock "${FULL_MSG}"
  fi
fi

# 2. Send in-tmux notification if available
if (( _has_tmux_notify )); then
  dispatch tmux-notify "${TITLE}" "${BODY}"
fi

# 3. Send desktop notification if on macOS or local X11 display is available
if declare -F os::is_macos >/dev/null 2>&1 && os::is_macos; then
  dispatch os::notify "${TITLE}" "${BODY}"
elif [[ -n "${DISPLAY:-}" ]]; then
  if declare -F os::notify >/dev/null 2>&1; then
    dispatch os::notify "${TITLE}" "${BODY}"
  elif run type notify-send &>/dev/null; then
    dispatch notify-send "${TITLE}" "${BODY}"
  fi
fi

# Send OSC 99 terminal notification (Kitty, etc.) if enabled
if [[ "${JETSKI_ENABLE_OSC99:-true}" == "true" ]]; then
  dispatch "${HOME}/scripts/osc99_notify.sh" "${TITLE}" "${BODY}"
fi
