#!/usr/bin/env bash
# ==============================================================================
# tmux-session-switcher.sh: Interactive fzf tmux session & window switcher
# ==============================================================================
# Lists visible tmux sessions (excluding sessions whose name starts with '_' or
# whose @hidden session option equals '1'), previews their windows and active
# pane, and switches the invoking client to the chosen session/window.
#
# Arguments:
#   $1  Target tmux client name (optional; e.g., '#{client_name}' from a
#       ~/.tmux.conf keybinding). Defaults to tmux's current client resolution.
#
# Exit Codes:
#   0  Switched cleanly, cancelled via Esc/Ctrl-C, or all sessions hidden.
#   1  Missing dependency (fzf) or tmux command failed (error on stderr).
#   2  Invalid CLI arguments (usage on stderr).
#
# Usage Example:
#   ~/scripts/tmux-session-switcher.sh
#   ~/scripts/tmux-session-switcher.sh /dev/pts/3
# ==============================================================================

set -euo pipefail

usage() {
  printf 'Usage: %s [client_name]\n' "${0##*/}" >&2
}

if (( $# > 1 )); then
  usage
  exit 2
fi

client_name=""
if (( $# == 1 )); then
  if [[ -z "$1" ]]; then
    printf '%s: client_name must not be empty\n' "${0##*/}" >&2
    usage
    exit 2
  fi
  client_name="$1"
fi

if ! type fzf &>/dev/null; then
  echo "fzf not found, cannot continue." >&2
  echo "To install: sudo apt install fzf" >&2
  exit 1
fi

# Resolve the invoking client's session ID and height up front so multi-client
# popups never read or switch a sibling client and tmux errors fail fast.
current_session_id=""
terminal_height=""
if [[ -n "${client_name}" ]]; then
  if ! clients_raw="$(tmux list-clients -F $'#{client_name}\x1f#{session_id}\x1f#{client_height}' 2>&1)"; then
    printf '%s: failed to list clients: %s\n' "${0##*/}" "${clients_raw}" >&2
    exit 1
  fi
  client_found=0
  while IFS=$'\x1f' read -r listed_client listed_session_id listed_height || [[ -n "${listed_client}" ]]; do
    if [[ "${listed_client}" == "${client_name}" ]]; then
      current_session_id="${listed_session_id}"
      terminal_height="${listed_height}"
      client_found=1
      break
    fi
  done <<< "${clients_raw}"
  if (( client_found == 0 )); then
    printf '%s: target client not found: %q\n' "${0##*/}" "${client_name}" >&2
    exit 1
  fi
else
  if ! client_info="$(tmux display-message -p $'#{client_name}\x1f#{session_id}\x1f#{client_height}' 2>&1)"; then
    printf '%s: failed to query current tmux session: %s\n' "${0##*/}" "${client_info}" >&2
    exit 1
  fi
  IFS=$'\x1f' read -r resolved_client current_session_id terminal_height <<< "${client_info}"
  if [[ -n "${resolved_client}" ]]; then
    client_name="${resolved_client}"
  fi
fi

# Query all sessions and exclude hidden ones (^_ prefix or @hidden == 1).
if ! sessions_raw="$(tmux list-sessions -F $'#{session_id}\x1f#{@hidden}\x1f#{session_name}' 2>&1)"; then
  printf '%s: failed to list sessions: %s\n' "${0##*/}" "${sessions_raw}" >&2
  exit 1
fi

visible_sessions="$(
  awk -F $'\x1f' '$1 != "" && $2 != "1" && $3 !~ /^_/ { print $1 " " $3 }' <<< "${sessions_raw}"
)"
if [[ -z "${visible_sessions}" ]]; then
  if [[ -n "${client_name}" ]]; then
    tmux display-message -c "${client_name}" "No visible tmux sessions"
  else
    tmux display-message "No visible tmux sessions"
  fi
  exit 0
fi

current_session_index="$(
  CURRENT_SESSION_ID="${current_session_id}" awk '
    {
      if ($1 == ENVIRON["CURRENT_SESSION_ID"]) { print NR; found = 1; exit }
    }
    END { if (!found) print 1 }
  ' <<< "${visible_sessions}"
)"

if [[ ! "${terminal_height}" =~ ^[0-9]+$ || "${terminal_height}" -le 0 ]]; then
  terminal_height=40
fi

preview_index_file=$(mktemp)
trap 'rm -f "${preview_index_file}"' EXIT
echo -n '0' > "${preview_index_file}"

# Export target client name for enter_script without fragile inline quoting.
export TMUX_SWITCHER_CLIENT="${client_name}"

# lists sessions and previews the current *pane*
# lists the windows + main pane
# pop-up will be 90%
preview_script=$(cat<<EOF
terminal_height=${terminal_height};\
popup_height=\$((terminal_height * 90 / 100));\
preview_height=\$((popup_height-4));\
windows=\$(tmux display-message -t{1} -p '#{W:1}' | wc -m);\
height=\$((preview_height-windows-2));\
window_selection_state=\$(cat "${preview_index_file}");\
if [ "\${window_selection_state:-0}" -eq 0 ]; then \
preview_target={1}; \
else \
window_selection_delta=\$(printf '%+d' "\${window_selection_state}"); \
preview_target={1}:\${window_selection_delta}; \
fi;\
preview_window_index=\$(tmux display-message -t "\${preview_target}" -p "#{window_index}");\
tmux display-message -t{1} -p \
  "#{W:#{window_index}. #{window_name} [#{window_panes} panes] #{?#{==:#{window_index},\${preview_window_index}},<-,} !,#{window_index}. <#{window_name}> [#{window_panes} panes] #{?#{==:#{window_index},\${preview_window_index}},<-,} !}" |\
sed -e 's/[ ]+/ /g' | tr '!' '\n';\
printf '%.s─' \$(seq 1 \${COLUMNS});\
tmux capture-pane -pet {1}:\${preview_window_index} |\
  tail "-\${height}"
EOF
)
# DEBUG: echo "window_selection_delta=\${window_selection_delta},preview_window_index=\${preview_window_index},preview_index_file=${preview_index_file};\$(cat ${preview_index_file})";
# TODO(LOW PRIORITY): Make shift + left/right cycle panes in a window.
shift_up_script=$(cat<<EOF
prev_value=\$(cat "${preview_index_file}");\
echo -n "\$((prev_value-1))" > "${preview_index_file}"
EOF
)
shift_down_script=$(cat<<EOF
prev_value=\$(cat "${preview_index_file}");\
echo -n "\$((prev_value+1))" > "${preview_index_file}"
EOF
)
enter_script=$(cat<<EOF
window_selection_state=\$(cat "${preview_index_file}");\
if [ "\${window_selection_state:-0}" -eq 0 ]; then \
target={1}; \
else \
window_selection_delta=\$(printf '%+d' "\${window_selection_state}"); \
target={1}:\${window_selection_delta}; \
fi;\
if [ -n "\${TMUX_SWITCHER_CLIENT:-}" ]; then \
tmux switch-client -c "\${TMUX_SWITCHER_CLIENT}" -t "\${target}"; \
else \
tmux switch-client -t "\${target}"; \
fi
EOF
)
header="TMUX Sessions
ID name"
fzf_rc=0
printf '%s\n' "${visible_sessions}" | \
  fzf --cycle --reverse --header "${header}" \
  --bind="enter:become<${enter_script}>" \
  --bind="shift-up:execute<${shift_up_script}>+preview<${preview_script}>" \
  --bind="shift-down:execute<${shift_down_script}>+preview<${preview_script}>" \
  --bind="up:execute(echo -n '0' >\"${preview_index_file}\")+up" \
  --bind="down:execute(echo -n '0' >\"${preview_index_file}\")+down" \
  --bind="load:pos(${current_session_index})" \
  --scroll-off=0 \
  --preview="${preview_script}" \
  --preview-window=80%,follow \
  --preview-label="Session Windows" \
  --preview-label-pos=5 || fzf_rc=$?
if (( fzf_rc == 130 )); then
  exit 0
fi
exit "${fzf_rc}"
