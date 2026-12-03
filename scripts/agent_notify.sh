#!/usr/bin/env bash
# agent_notify.sh: Multi-channel terminal notification dispatcher with
# origin-pane capture and receiver-gated external delivery.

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

# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
function populate_tmux_info {
  TMUX_SESSION=""
  TMUX_WINDOW=""
  TMUX_PANE_ID=""

  local cli_tty=
  cli_tty=$(run ps -p "${PPID}" -o tty= 2>/dev/null | run awk '{print $1}')

  if [[ -n "${cli_tty}" ]] && [[ "${cli_tty}" != "?" ]]; then
    local full_tty="${cli_tty}"
    [[ "${full_tty}" != /dev/* ]] && full_tty="/dev/${full_tty}"
    local tmux_info
    tmux_info=$(run tmux list-panes -a -F $'#{pane_tty}\t#{session_name}\t#{window_name}\t#{pane_id}' 2>/dev/null | run grep "^${full_tty}"$'\t' | head -n 1 || true)
    if [[ -n "${tmux_info}" ]]; then
      local _matched_tty=""
      IFS=$'\t' read -r _matched_tty TMUX_SESSION TMUX_WINDOW TMUX_PANE_ID <<< "${tmux_info}"
    fi
  fi

  if [[ -z "${TMUX_PANE_ID}" && -n "${TMUX_PANE:-}" ]]; then
    TMUX_PANE_ID="${TMUX_PANE}"
  fi
}

IS_URGENT="${AGENT_NOTIFY_URGENT:-0}"
while [[ $# -gt 0 ]]; do
  case "$1" in
    --urgent)
      IS_URGENT=1
      shift
      ;;
    --)
      shift
      break
      ;;
    *)
      break
      ;;
  esac
done

populate_tmux_info

TITLE="${1:-NOTIFICATION}"
if (( $# > 0 )); then
  shift
fi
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

CONV_ID="${AGENT_NOTIFY_CONVERSATION_ID:-${ANTIGRAVITY_CONVERSATION_ID:-}}"

# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0005
# Run classification + external fan-out in one detached background pipeline so
# callers never block while suppressed tiers stay silent across all channels.
(
  _has_tmux_notify=0
  _external_allowed="true"
  _receiver_summary=""
  if run type tmux-notify &>/dev/null; then
    _tn_args=(--emit-decision)
    [[ -n "${TMUX_PANE_ID}" ]] && _tn_args+=(--select-pane "${TMUX_PANE_ID}")
    [[ -n "${TMUX_SESSION}" ]] && _tn_args+=(--session "${TMUX_SESSION}")
    [[ -n "${CONV_ID}" ]] && _tn_args+=(--conversation-id "${CONV_ID}")
    [[ "${IS_URGENT}" == "1" ]] && _tn_args+=(--tag urgent)

    if _decision_json="$(tmux-notify "${_tn_args[@]}" -- "${TITLE}" "${BODY}" 2>/dev/null)"; then
      _has_tmux_notify=1
      if command -v jq >/dev/null 2>&1; then
        _parsed_ext="$(printf '%s\n' "${_decision_json}" | jq -r 'if has("external_allowed") then (.external_allowed | tostring) else "" end' 2>/dev/null || echo "")"
        if [[ "${_parsed_ext}" == "false" ]]; then
          _external_allowed="false"
        elif [[ -z "${_parsed_ext}" ]]; then
          _parsed_tier="$(printf '%s\n' "${_decision_json}" | jq -r '.classification // empty' 2>/dev/null || echo "")"
          if [[ "${_parsed_tier}" == "SILENT_ARCHIVE" || "${_parsed_tier}" == "NOTIFY_READ" ]]; then
            _external_allowed="false"
          fi
        fi
        _receiver_summary="$(printf '%s\n' "${_decision_json}" | jq -r '.summary // empty' 2>/dev/null || echo "")"
      else
        case "${_decision_json}" in
          *'"external_allowed":false'*|*'"SILENT_ARCHIVE"'*|*'"NOTIFY_READ"'*)
            _external_allowed="false"
            ;;
        esac
      fi
    fi
  fi

  if [[ "${_external_allowed}" != "true" ]]; then
    exit 0
  fi

  _outbound_body="${BODY}"
  _outbound_full_msg="${FULL_MSG}"
  if [[ -n "${_receiver_summary}" ]]; then
    _outbound_body="${_receiver_summary}"$'\n\n'"${BODY}"
    _outbound_full_msg=$'\n'"${TITLE}"$'\n'"${_outbound_body}"
  fi

  # 1. Send push notification via external resolver if available
  if [[ -r "${HOME}/.googlerc.d/lib/knock_resolver.sh" ]]; then
    source "${HOME}/.googlerc.d/lib/knock_resolver.sh"
    if knock::source &>/dev/null; then
      log::debug "knock sourced (${KNOCK_RELEASE_DIR:-})"
      KNOCK_SKIP_TMUX_NOTIFY="${_has_tmux_notify}" dispatch knock "${_outbound_full_msg}"
    fi
  fi

  # 2. Send desktop notification if on macOS or local X11 display is available
  if declare -F os::is_macos >/dev/null 2>&1 && os::is_macos; then
    dispatch os::notify "${TITLE}" "${_outbound_body}"
  elif [[ -n "${DISPLAY:-}" ]]; then
    if declare -F os::notify >/dev/null 2>&1; then
      dispatch os::notify "${TITLE}" "${_outbound_body}"
    elif run type notify-send &>/dev/null; then
      dispatch notify-send "${TITLE}" "${_outbound_body}"
    fi
  fi

  # 3. Send OSC 99 terminal notification (Kitty, etc.) if enabled
  if [[ "${JETSKI_ENABLE_OSC99:-true}" == "true" ]]; then
    dispatch "${HOME}/scripts/osc99_notify.sh" "${TITLE}" "${_outbound_body}"
  fi
) </dev/null >/dev/null 2>&1 & disown
