#!/usr/bin/env bash
# ==============================================================================
# tmux-cycle-session.sh: Cycle tmux sessions while skipping hidden sessions
# ==============================================================================
# Cycles the calling tmux client to the previous or next visible tmux session,
# skipping any session considered hidden under the unified hidden-session rule:
#   - session name starts with '_' (^_), OR
#   - session option @hidden equals '1'.
#
# Behavior:
#   - Wraps cleanly from last visible session to first (next) and first to
#     last (prev).
#   - If currently attached to a hidden session, 'next' jumps to the first
#     visible session and 'prev' jumps to the last visible session.
#   - If no visible sessions exist, or the only visible session is already
#     active, exits 0 without switching.
#   - Switches via tmux's unambiguous #{session_id} (e.g., '$3') so session
#     names starting with '$' or containing spaces/quotes/backslashes work
#     reliably across tmux versions.
#
# Arguments:
#   $1  Direction: 'prev' or 'next' (required).
#   $2  Target tmux client name (optional; e.g., '#{client_name}' from a
#       ~/.tmux.conf keybinding). Defaults to tmux's current client resolution.
#
# Exit Codes:
#   0  Switched cleanly (or no-op when 0/1 visible sessions).
#   1  tmux command failed (error written to stderr).
#   2  Invalid CLI arguments (usage written to stderr).
#
# Usage Example:
#   ~/scripts/tmux-cycle-session.sh next
#   ~/scripts/tmux-cycle-session.sh prev /dev/pts/3
# ==============================================================================

set -euo pipefail

usage() {
  printf 'Usage: %s <prev|next> [client_name]\n' "${0##*/}" >&2
}

if (( $# < 1 || $# > 2 )); then
  usage
  exit 2
fi

direction="$1"
client_name=""
if (( $# == 2 )); then
  if [[ -z "$2" ]]; then
    printf '%s: client_name must not be empty\n' "${0##*/}" >&2
    usage
    exit 2
  fi
  client_name="$2"
fi

case "${direction}" in
  prev|next)
    ;;
  *)
    printf '%s: invalid direction %q (expected prev or next)\n' "${0##*/}" "${direction}" >&2
    usage
    exit 2
    ;;
esac

# Resolve the session ID currently attached to the target client. When an
# explicit client name is given, query list-clients directly because
# display-message -c does not override the format target under -p in tmux.
# Use ASCII Unit Separator (\x1f) so read never collapses consecutive fields or
# strips leading/trailing spaces.
if [[ -n "${client_name}" ]]; then
  if ! clients_raw="$(tmux list-clients -F $'#{client_name}\x1f#{session_id}' 2>&1)"; then
    printf '%s: failed to list clients: %s\n' "${0##*/}" "${clients_raw}" >&2
    exit 1
  fi
  current_session_id=""
  client_found=0
  while IFS=$'\x1f' read -r listed_client listed_session_id || [[ -n "${listed_client}" ]]; do
    if [[ "${listed_client}" == "${client_name}" ]]; then
      current_session_id="${listed_session_id}"
      client_found=1
      break
    fi
  done <<< "${clients_raw}"
  if (( client_found == 0 )); then
    printf '%s: target client not found: %q\n' "${0##*/}" "${client_name}" >&2
    exit 1
  fi
else
  if ! client_info="$(tmux display-message -p $'#{client_name}\x1f#{session_id}' 2>&1)"; then
    printf '%s: failed to determine current session: %s\n' "${0##*/}" "${client_info}" >&2
    exit 1
  fi
  IFS=$'\x1f' read -r active_client current_session_id <<< "${client_info}"
  if [[ -z "${active_client}" || -z "${current_session_id}" ]]; then
    printf '%s: no attached tmux client found\n' "${0##*/}" >&2
    exit 1
  fi
fi

# Query all sessions and their @hidden user option in a single tmux call.
# Place session_name last so read -r preserves any characters verbatim.
if ! sessions_raw="$(tmux list-sessions -F $'#{session_id}\x1f#{@hidden}\x1f#{session_name}' 2>&1)"; then
  printf '%s: failed to list sessions: %s\n' "${0##*/}" "${sessions_raw}" >&2
  exit 1
fi

# Collect visible sessions (excluding ^_ prefix and @hidden == 1) and locate
# the active session's index within the visible list.
visible_session_ids=()
visible_session_names=()
visible_count=0
current_visible_index=-1

while IFS=$'\x1f' read -r session_id hidden_flag session_name || [[ -n "${session_id}" ]]; do
  [[ -z "${session_id}" ]] && continue
  if [[ "${session_name}" == _* || "${hidden_flag}" == "1" ]]; then
    continue
  fi
  if [[ "${session_id}" == "${current_session_id}" ]]; then
    current_visible_index="${visible_count}"
  fi
  visible_session_ids+=("${session_id}")
  visible_session_names+=("${session_name}")
  visible_count=$((visible_count + 1))
done <<< "${sessions_raw}"

# Nothing to switch to when every session is hidden.
if (( visible_count == 0 )); then
  exit 0
fi

# Select the next/previous visible session, wrapping cleanly or recovering from
# inside a hidden session (next -> first visible, prev -> last visible).
if (( current_visible_index < 0 )); then
  if [[ "${direction}" == "next" ]]; then
    target_index=0
  else
    target_index=$((visible_count - 1))
  fi
else
  # Skip a redundant switch-client when already on the sole visible session.
  if (( visible_count == 1 )); then
    exit 0
  fi
  if [[ "${direction}" == "next" ]]; then
    target_index=$(( (current_visible_index + 1) % visible_count ))
  else
    target_index=$(( (current_visible_index - 1 + visible_count) % visible_count ))
  fi
fi

target_session_id="${visible_session_ids[${target_index}]}"
target_session_name="${visible_session_names[${target_index}]}"

# Target by tmux's exact #{session_id} ('$N') so names starting with '$' or
# containing whitespace/metacharacters never fail cmd-find parsing.
switch_args=(-t "${target_session_id}")
if [[ -n "${client_name}" ]]; then
  switch_args=(-c "${client_name}" "${switch_args[@]}")
fi

if ! switch_err="$(tmux switch-client "${switch_args[@]}" 2>&1)"; then
  printf '%s: failed to switch to session %q (%s): %s\n' "${0##*/}" "${target_session_name}" "${target_session_id}" "${switch_err}" >&2
  exit 1
fi
