#!/usr/bin/env bash
# ==============================================================================
# Tmux Status Daemon
# ==============================================================================
# Background worker updating tmux status line with network latency, CPU/memory
# metrics, and timestamps.
#
# Hardened against cross-server signal interference:
# - Namespaces PID files by UID and tmux socket label
# - Validates /proc/<pid>/cmdline before sending signals
# - Uses graceful SIGTERM with 1.5s polling loop before SIGKILL escalation
# - Traps EXIT, SIGTERM, SIGINT, SIGHUP to reap child timers and PID files
#
# CPU/memory/load segment: the compiled tmux-mem-cpu-load TPM plugin binary on
# Linux, or the shell-native ~/scripts/tmux_mem_cpu_load.sh (same output) on
# macOS and wherever the binary has not been built.
# ==============================================================================

set -uo pipefail

[[ -f "${HOME}/lib/os_compat.sh" ]] && source "${HOME}/lib/os_compat.sh"

INTERVAL_SECS=1
TPM_PATH="${TMUX_PLUGIN_MANAGER_PATH:-${HOME}/.tmux/plugins}"
USER_ID="${UID:-$(id -u)}"
PID_DIR="${XDG_RUNTIME_DIR:-/tmp}"

# ------------------------------------------------------------------------------
# 1. Socket Discovery & PID File Namespacing
# ------------------------------------------------------------------------------
if [[ -z "${TMUX_SOCKET_LABEL:-}" ]]; then
  SOCKET_PATH="$(tmux display-message -p '#{socket_path}' 2>/dev/null || true)"
  if [[ -n "${SOCKET_PATH}" ]]; then
    SOCKET_LABEL="$(basename "${SOCKET_PATH}")"
  else
    SOCKET_LABEL="default"
  fi
else
  SOCKET_LABEL="${TMUX_SOCKET_LABEL}"
fi

# Sanitize socket label to prevent directory traversal or invalid characters
SOCKET_LABEL="${SOCKET_LABEL//[^a-zA-Z0-9_-]/_}"
PIDFILE="${PID_DIR}/tmux_status_daemon_${USER_ID}_${SOCKET_LABEL}.pid"

# Parameterize tmux command to explicitly target discovered socket
if [[ -n "${SOCKET_PATH:-}" && -S "${SOCKET_PATH}" ]]; then
  TMUX_CMD=(tmux -S "${SOCKET_PATH}")
else
  TMUX_CMD=(tmux -L "${SOCKET_LABEL}")
fi

# ------------------------------------------------------------------------------
# 2. Process Validation & Graceful Termination
# ------------------------------------------------------------------------------
is_status_daemon_process() {
  local target_pid="$1"
  [[ -n "${target_pid}" && "${target_pid}" =~ ^[0-9]+$ ]] || return 1
  kill -0 "${target_pid}" 2>/dev/null || return 1
  if declare -F os::pid_cmdline &>/dev/null; then
    if os::pid_cmdline "${target_pid}" 2>/dev/null | grep -Fq "tmux_status_daemon.sh"; then
      return 0
    fi
  elif [[ -r "/proc/${target_pid}/cmdline" ]]; then
    if { tr '\0' ' ' < "/proc/${target_pid}/cmdline"; } 2>/dev/null | grep -Fq "tmux_status_daemon.sh"; then
      return 0
    fi
  fi
  return 1
}

terminate_existing_daemon() {
  local target_pid="$1"
  if ! is_status_daemon_process "${target_pid}"; then
    return 0
  fi

  # Attempt graceful termination first
  kill -TERM "${target_pid}" 2>/dev/null || true

  # Poll exit every 100ms up to 1.5s (15 iterations of 0.1s)
  local elapsed=0
  while kill -0 "${target_pid}" 2>/dev/null; do
    if (( elapsed >= 15 )); then
      # Escalate to SIGKILL on timeout
      kill -KILL "${target_pid}" 2>/dev/null || true
      break
    fi
    sleep 0.1
    elapsed=$((elapsed + 1))
  done
}

# ------------------------------------------------------------------------------
# 3. Clean Prior Instances & Migrate Legacy PID Files
# ------------------------------------------------------------------------------
# Clean up existing instance for this socket
if [[ -f "${PIDFILE}" ]]; then
  existing_pid="$(head -n 1 "${PIDFILE}" 2>/dev/null | tr -d '[:space:]')"
  if [[ -n "${existing_pid}" && "${existing_pid}" != "$$" ]]; then
    if is_status_daemon_process "${existing_pid}"; then
      terminate_existing_daemon "${existing_pid}"
    fi
  fi
  rm -f "${PIDFILE}" 2>/dev/null || true
fi

# If on default socket, clean up legacy un-namespaced PID file if present
LEGACY_PIDFILE="${TEST_LEGACY_PIDFILE:-/tmp/tmux_status_daemon.pid}"
if [[ "${SOCKET_LABEL}" == "default" && "${PIDFILE}" != "${LEGACY_PIDFILE}" && -f "${LEGACY_PIDFILE}" ]]; then
  legacy_pid="$(head -n 1 "${LEGACY_PIDFILE}" 2>/dev/null | tr -d '[:space:]')"
  if [[ -n "${legacy_pid}" && "${legacy_pid}" != "$$" ]]; then
    if is_status_daemon_process "${legacy_pid}"; then
      terminate_existing_daemon "${legacy_pid}"
    fi
  fi
  rm -f "${LEGACY_PIDFILE}" 2>/dev/null || true
fi

# ------------------------------------------------------------------------------
# 4. CPU/Memory Segment Provider
# ------------------------------------------------------------------------------
# Prefer the compiled tmux-mem-cpu-load plugin binary, except on macOS: the gMac
# cannot build it (no cmake/Homebrew) and Santa Lockdown blocks unapproved local
# builds, so a binary there would just be blocked every second. Everywhere the
# binary is unavailable, use the shell-native drop-in with the same output.
MEM_CPU_BIN="${TPM_PATH%/}/tmux-mem-cpu-load/tmux-mem-cpu-load"
MEM_CPU_SCRIPT="${TMUX_MEM_CPU_LOAD_SCRIPT:-${HOME}/scripts/tmux_mem_cpu_load.sh}"
MEM_CPU_ARGS=(--colors --interval "${INTERVAL_SECS}" --powerline-right --segments-right 233)
MEM_CPU_OUT="${PID_DIR}/tmux_status_daemon_${USER_ID}_${SOCKET_LABEL}.memcpu"
MEM_CPU_CMD=()
MEM_CPU_PID=""

resolve_mem_cpu_cmd() {
  MEM_CPU_CMD=()
  local on_macos=0
  if declare -F os::is_macos &>/dev/null && os::is_macos; then
    on_macos=1
  fi
  if (( ! on_macos )) && [[ -x "${MEM_CPU_BIN}" ]]; then
    MEM_CPU_CMD=("${MEM_CPU_BIN}")
  elif [[ -f "${MEM_CPU_SCRIPT}" ]]; then
    MEM_CPU_CMD=(bash "${MEM_CPU_SCRIPT}")
  fi
}

# ------------------------------------------------------------------------------
# 5. Signal Traps & PID Registration
# ------------------------------------------------------------------------------
TIMER_PID=""

cleanup() {
  trap - SIGTERM SIGINT SIGHUP EXIT

  # Terminate child timer process if alive
  if [[ -n "${TIMER_PID:-}" ]] && kill -0 "${TIMER_PID}" 2>/dev/null; then
    kill -TERM "${TIMER_PID}" 2>/dev/null || true
    wait "${TIMER_PID}" 2>/dev/null || true
  fi

  # Terminate the background CPU/memory sampler if alive
  if [[ -n "${MEM_CPU_PID:-}" ]] && kill -0 "${MEM_CPU_PID}" 2>/dev/null; then
    kill -TERM "${MEM_CPU_PID}" 2>/dev/null || true
    wait "${MEM_CPU_PID}" 2>/dev/null || true
  fi
  rm -f "${MEM_CPU_OUT:-}" 2>/dev/null || true

  # Remove PIDFILE if it records our PID
  if [[ -f "${PIDFILE}" ]]; then
    local current_pid
    current_pid="$(head -n 1 "${PIDFILE}" 2>/dev/null | tr -d '[:space:]')"
    if [[ "${current_pid}" == "$$" ]]; then
      rm -f "${PIDFILE}" 2>/dev/null || true
    fi
  fi

  exit 0
}

trap cleanup SIGTERM SIGINT SIGHUP EXIT

echo $$ > "${PIDFILE}"

# ------------------------------------------------------------------------------
# 6. Status Polling Loop
# ------------------------------------------------------------------------------
CONSECUTIVE_FAILURES=0
server_alias="$("${TMUX_CMD[@]}" show-option -gqv @server_alias 2>/dev/null || true)"

# Strip tmux #[...] style tags using pure bash (Bash 3.2 compatible).
strip_tmux_styles() {
  local text="$1"
  local prefix suffix
  while [[ "${text}" == *'#['*']'* ]]; do
    prefix="${text%%'#['*}"
    suffix="${text#*'#['}"
    suffix="${suffix#*']'}"
    text="${prefix}${suffix}"
  done
  printf '%s' "${text}"
}

# Re-skin powerline mem/cpu/load segments with dark muted RGB pills and matching
# arrow colors (no SGR dim, which Kitty applies only to fg and not bg).
dim_mem_cpu_segment() {
  local raw="$1"
  local arrow=""
  if [[ "${raw}" != *"${arrow}"*"${arrow}"*"${arrow}"*"${arrow}"* ]]; then
    local plain
    plain="$(strip_tmux_styles "${raw}")"
    printf '#[fg=#686e7a,bg=#121210]%s' "${plain}"
    return
  fi
  local rest="${raw#*"${arrow}"}"
  local mem_part="${rest%%"${arrow}"*}"
  rest="${rest#*"${arrow}"}"
  local cpu_part="${rest%%"${arrow}"*}"
  rest="${rest#*"${arrow}"}"
  local load_part="${rest%%"${arrow}"*}"
  mem_part="$(strip_tmux_styles "${mem_part}")"
  cpu_part="$(strip_tmux_styles "${cpu_part}")"
  load_part="$(strip_tmux_styles "${load_part}")"
  printf '#[bg=#121210] #[fg=#303226]%s#[fg=#868a78,bg=#303226]%s#[fg=#1d2230,bg=#303226]%s#[fg=#7a8296,bg=#1d2230]%s#[fg=#282936,bg=#1d2230]%s#[fg=#7e8094,bg=#282936]%s#[fg=#121210,bg=#282936]%s' \
    "${arrow}" "${mem_part}" "${arrow}" "${cpu_part}" "${arrow}" "${load_part}" "${arrow}"
}

while true; do
  # 1. Start the interval timer in the background instantly
  sleep "${INTERVAL_SECS}" &
  TIMER_PID="$!"

  # 2. Start sampling CPU/Mem in the background. The provider blocks for the
  #    sampling interval; waiting on a background job (unlike a foreground
  #    command substitution) does not delay the SIGTERM trap.
  resolve_mem_cpu_cmd
  if (( ${#MEM_CPU_CMD[@]} > 0 )); then
    "${MEM_CPU_CMD[@]}" "${MEM_CPU_ARGS[@]}" > "${MEM_CPU_OUT}" 2>/dev/null &
    MEM_CPU_PID="$!"
  fi

  # 3. Fetch Ping
  if declare -F os::ping_once_ms &>/dev/null; then
    ping_val="$(os::ping_once_ms 8.8.8.8 || true)"
  else
    ping_val="$(ping -c 1 -W 1 8.8.8.8 2>/dev/null | sed -n "s/.*time=\([^ ]*\).*/\1/p")"
  fi
  ping_val="${ping_val:-ERR}"

  # 4. Collect CPU/Mem
  mem_cpu=""
  if [[ -n "${MEM_CPU_PID}" ]]; then
    wait "${MEM_CPU_PID}" 2>/dev/null || true
    MEM_CPU_PID=""
    mem_cpu="$(cat "${MEM_CPU_OUT}" 2>/dev/null || true)"
  fi
  mem_cpu="${mem_cpu:- CPU Load Error }"

  # 5. Fetch Time natively
  pac_date="$(TZ="US/Pacific" date "+%d/%m")"

  if [[ "$(hostname)" == *"marcelvaldez.c.googlers.com"* ]]; then
    time_val="$(TZ="US/Pacific" date "+%H:%M:%S")"
  else
    time_val="$(date "+%H:%M:%S")"
  fi

  # 6. Populate @server_alias only if not yet cached
  if [[ -z "${server_alias}" ]]; then
    server_alias="$("${TMUX_CMD[@]}" show-option -gqv @server_alias 2>/dev/null || true)"
  fi

  # 7. PUSH the constructed string directly into tmux status
  mem_cpu_dim="$(dim_mem_cpu_segment "${mem_cpu}")"
  notify_prefix='#{?#{>:#{@notify_urgent},0},#[nobold#,fg=red#,bg=default]#[fg=white#,bg=red#,bold] 🚨 #{@notify_urgent}#{?#{>:#{@notify_unread},#{@notify_urgent}}, 🔔 #{@notify_unread},} #[default#,bg=red],#{?#{>:#{@notify_unread},0},#[nobold#,fg=yellow#,bg=default]#[fg=black#,bg=yellow#,bold] 🔔 #{@notify_unread} #[default#,bg=yellow],}}'
  focused_body="#[default,reverse]📡 ${ping_val} ms#[default]${mem_cpu}#[default]#[reverse,bold] ${server_alias} #[default,bold] ${pac_date} #[reverse,bold] ${time_val}"
  unfocused_body="#[fg=#24272e]#[fg=#7c828e,bg=#24272e]📡 ${ping_val} ms#[fg=#121210,bg=#24272e]#[fg=#686e7a,bg=#121210]${mem_cpu_dim}#[fg=#24272e,bg=#121210]#[fg=#7c828e,bg=#24272e] ${server_alias} #[fg=#121210,bg=#24272e]#[fg=#686e7a,bg=#121210] ${pac_date} #[fg=#24272e,bg=#121210]#[fg=#7c828e,bg=#24272e] ${time_val}"
  NEW_STATUS="${notify_prefix}"'#{?#{m:*focused*,#{client_flags}},'"${focused_body//,/#,},${unfocused_body//,/#,}"'}'
  if "${TMUX_CMD[@]}" set -g status-right "${NEW_STATUS}" 2>/dev/null; then
    CONSECUTIVE_FAILURES=0
  else
    CONSECUTIVE_FAILURES=$((CONSECUTIVE_FAILURES + 1))
    if (( CONSECUTIVE_FAILURES >= 5 )); then
      exit 0
    fi
  fi

  # 8. Wait for the background timer to finish.
  wait "${TIMER_PID}" 2>/dev/null || true
  TIMER_PID=""
done
