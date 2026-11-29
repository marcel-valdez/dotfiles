#!/usr/bin/env bash
# ==============================================================================
# Cross-Platform OS Compatibility Library (gLinux + macOS Darwin)
# ==============================================================================
# Provides unified shell primitives across Linux (gLinux X11/Wayland) and macOS
# (Darwin arm64/x86_64) for clipboard access, desktop notifications, process
# inspection, runtime directories, file metadata, advisory locking, FUSE/SSHFS
# mount management, audio playback, and CPU/memory/load metrics.
#
# Environment Variables:
#   OS_COMPAT_UNAME_S    - Optional override for $(uname -s) used by unit tests.
#   OS_COMPAT_PROC_ROOT  - Optional override for the Linux /proc root used by
#                          the CPU/memory/load readers (unit test fixtures).
#
# Usage Example:
#   source "${HOME}/lib/os_compat.sh"
#   if os::is_macos; then
#     printf "hello" | os::clipboard_copy
#   fi
# ==============================================================================

if [[ -n "${_OS_COMPAT_SH_LOADED:-}" ]]; then
  return 0 2>/dev/null || exit 0
fi
_OS_COMPAT_SH_LOADED=1

#######################################
# Returns the active kernel name ('Linux' or 'Darwin'), honoring
# OS_COMPAT_UNAME_S when set for deterministic unit testing.
#
# Arguments:
#   None
# Outputs:
#   Writes kernel name string to stdout.
# Returns:
#   0 always.
#
# Usage Example:
#   kernel="$(os::uname_s)"
#######################################
os::uname_s() {
  if [[ -n "${OS_COMPAT_UNAME_S:-}" ]]; then
    printf '%s\n' "${OS_COMPAT_UNAME_S}"
  else
    uname -s
  fi
}

#######################################
# Checks whether the current operating system is Linux.
#
# Arguments:
#   None
# Returns:
#   0 if running on Linux, 1 otherwise.
#
# Usage Example:
#   if os::is_linux; then echo "On Linux"; fi
#######################################
os::is_linux() {
  [[ "$(os::uname_s)" == "Linux" ]]
}

#######################################
# Checks whether the current operating system is macOS (Darwin).
#
# Arguments:
#   None
# Returns:
#   0 if running on Darwin, 1 otherwise.
#
# Usage Example:
#   if os::is_macos; then echo "On macOS"; fi
#######################################
os::is_macos() {
  [[ "$(os::uname_s)" == "Darwin" ]]
}

#######################################
# Alias for os::is_macos.
#
# Arguments:
#   None
# Returns:
#   0 if running on Darwin, 1 otherwise.
#
# Usage Example:
#   if os::is_darwin; then echo "On Darwin"; fi
#######################################
os::is_darwin() {
  os::is_macos
}

#######################################
# Resolves and ensures a user-private runtime directory (mode 0700) for state
# files, sockets, and locks. Avoids /run/user/<uid> on macOS where /run does not
# exist.
#
# Arguments:
#   None
# Outputs:
#   Writes the runtime directory path to stdout.
# Returns:
#   0 if directory exists or was created, non-zero on failure.
#
# Usage Example:
#   run_dir="$(os::runtime_dir)"
#######################################
os::runtime_dir() {
  local uid="${UID:-$(id -u)}"
  local dir
  if os::is_macos; then
    local base_tmp="${TMPDIR:-/tmp}"
    base_tmp="${base_tmp%/}"
    dir="${base_tmp}/runtime-${uid}"
  else
    dir="${XDG_RUNTIME_DIR:-/run/user/${uid}}"
    if [[ ! -d "${dir}" || ! -w "${dir}" ]]; then
      dir="/tmp/runtime-${uid}"
    fi
  fi
  if [[ ! -d "${dir}" ]]; then
    mkdir -p -m 0700 "${dir}" 2>/dev/null || mkdir -p "${dir}" 2>/dev/null
  fi
  printf '%s\n' "${dir}"
}

#######################################
# Copies standard input to the system clipboard (and X11 primary selection on
# Linux).
#
# Arguments:
#   None (reads payload from stdin).
# Returns:
#   0 if copied to at least one clipboard target, 1 otherwise.
#
# Usage Example:
#   printf "copied text" | os::clipboard_copy
#######################################
os::clipboard_copy() {
  local payload
  payload="$(cat)"

  if os::is_macos; then
    if command -v pbcopy &>/dev/null; then
      printf '%s' "${payload}" | pbcopy
      return $?
    fi
    return 1
  fi

  local copied=0
  if [[ -n "${WAYLAND_DISPLAY:-}" ]] && command -v wl-copy &>/dev/null; then
    if printf '%s' "${payload}" | wl-copy 2>/dev/null; then
      copied=1
    fi
  fi

  if command -v xclip &>/dev/null; then
    if [[ -n "${DISPLAY:-}" ]]; then
      if printf '%s' "${payload}" | xclip -i -selection clipboard 2>/dev/null; then
        printf '%s' "${payload}" | xclip -i -selection primary 2>/dev/null || true
        copied=1
      fi
    fi
    if [[ -d /tmp/.X11-unix ]]; then
      local sock display_num
      for sock in /tmp/.X11-unix/X*; do
        [[ -e "${sock}" ]] || continue
        display_num="${sock#/tmp/.X11-unix/X}"
        if [[ "${display_num}" =~ ^[0-9]+$ ]]; then
          if DISPLAY=":${display_num}" printf '%s' "${payload}" | DISPLAY=":${display_num}" xclip -i -selection clipboard 2>/dev/null; then
            DISPLAY=":${display_num}" printf '%s' "${payload}" | DISPLAY=":${display_num}" xclip -i -selection primary 2>/dev/null || true
            copied=1
          fi
        fi
      done
    fi
  fi

  [[ ${copied} -eq 1 ]]
}

#######################################
# Outputs the current system clipboard contents to stdout.
#
# Arguments:
#   None
# Outputs:
#   Clipboard text to stdout.
# Returns:
#   0 on success, non-zero otherwise.
#
# Usage Example:
#   text="$(os::clipboard_paste)"
#######################################
os::clipboard_paste() {
  if os::is_macos; then
    pbpaste
    return $?
  fi
  if [[ -n "${WAYLAND_DISPLAY:-}" ]] && command -v wl-paste &>/dev/null; then
    wl-paste --no-newline 2>/dev/null && return 0
  fi
  if command -v xclip &>/dev/null; then
    xclip -o -selection clipboard 2>/dev/null && return 0
  fi
  return 1
}

#######################################
# Dispatches a native desktop notification on macOS (terminal-notifier, falling
# back to osascript when terminal-notifier is absent or fails) or Linux
# (notify-send).
#
# Arguments:
#   [--urgency|-u LEVEL]     Optional urgency (low, normal, critical).
#   [--group|-g GROUP_ID]    Optional replacement group ID.
#   [--expire-time|-t MS]    Optional expiration timeout in milliseconds.
#   [--app-name|-a APP_NAME] Optional application name.
#   $1 - title: Notification title.
#   $2 - body: Optional notification message body.
# Returns:
#   0 on success, non-zero otherwise.
#
# Usage Example:
#   os::notify -u critical -g "build-alert" "Build Failed" "Target //foo:bar"
#######################################
os::notify() {
  local urgency="normal"
  local group_id=""
  local expire_ms=""
  local app_name=""

  while [[ $# -gt 0 ]]; do
    case "$1" in
      -u|--urgency)
        urgency="${2:-normal}"
        shift 2
        ;;
      --urgency=*)
        urgency="${1#*=}"
        shift
        ;;
      -g|--group)
        group_id="${2:-}"
        shift 2
        ;;
      --group=*)
        group_id="${1#*=}"
        shift
        ;;
      -t|--expire-time)
        expire_ms="${2:-}"
        shift 2
        ;;
      --expire-time=*)
        expire_ms="${1#*=}"
        shift
        ;;
      -a|--app-name)
        app_name="${2:-}"
        shift 2
        ;;
      --app-name=*)
        app_name="${1#*=}"
        shift
        ;;
      --)
        shift
        break
        ;;
      -*)
        shift
        ;;
      *)
        break
        ;;
    esac
  done

  local title="${1:-Notification}"
  local body="${2:-}"
  if [[ $# -ge 3 && "${urgency}" == "normal" ]]; then
    urgency="$3"
  fi
  if [[ $# -ge 4 && -z "${group_id}" ]]; then
    group_id="$4"
  fi

  if os::is_macos; then
    if command -v terminal-notifier &>/dev/null; then
      local tn_args=(-title "${title}" -message "${body:- }")
      [[ -n "${app_name}" ]] && tn_args+=(-subtitle "${app_name}")
      [[ -n "${group_id}" ]] && tn_args+=(-group "${group_id}")
      if terminal-notifier "${tn_args[@]}" &>/dev/null; then
        return 0
      fi
      # terminal-notifier is installed but failed (e.g. Google Santa blocks the
      # ad-hoc signed binary with exit 126 until it is approved): fall through
      # to the built-in osascript notification instead of dropping the alert.
    fi
    if command -v osascript &>/dev/null; then
      osascript -e 'on run argv' \
        -e 'display notification (item 2 of argv) with title (item 1 of argv)' \
        -e 'end run' -- "${title}" "${body}" &>/dev/null
      return $?
    fi
    return 1
  fi

  if [[ -n "${DISPLAY:-}" || -n "${WAYLAND_DISPLAY:-}" ]] && command -v notify-send &>/dev/null; then
    local ns_args=(-u "${urgency}")
    [[ -n "${app_name}" ]] && ns_args+=(-a "${app_name}")
    [[ -n "${expire_ms}" ]] && ns_args+=(-t "${expire_ms}")
    if [[ -n "${group_id}" ]]; then
      ns_args+=(-h "string:x-canonical-private-synchronous:${group_id}")
    fi
    notify-send "${ns_args[@]}" -- "${title}" "${body}"
    return $?
  fi
  return 1
}

#######################################
# Reports whether background SSH connections must reuse an existing SSH
# ControlMaster connection instead of opening (and authenticating) a new one.
# On gMac (macOS) every fresh SSH login to corp hosts asks for a security key
# (gnubby) touch, so background daemons must never start one on their own.
#
# Environment:
#   SSH_MUX_ONLY - 1/true/yes forces mux-only mode; 0/false/no disables it.
# Returns:
#   0 if background SSH must be mux-only (default on macOS), 1 otherwise.
#
# Usage Example:
#   if os::ssh_mux_only; then ssh_opts+=(-o ControlMaster=no); fi
#######################################
os::ssh_mux_only() {
  case "${SSH_MUX_ONLY:-}" in
    1|true|yes) return 0 ;;
    0|false|no) return 1 ;;
  esac
  os::is_macos
}

#######################################
# Checks whether an SSH ControlMaster (multiplexed) connection to a host is up.
# Only queries the local control socket (`ssh -O check`), so it never
# authenticates and can never trigger a security key (gnubby) touch.
#
# Arguments:
#   $1 - destination: SSH destination as passed to ssh (e.g. "user@gcloud").
# Returns:
#   0 if a master connection is up, 1 otherwise.
#
# Usage Example:
#   os::ssh_master_alive "gcloud" || echo "Run: ssh -fN gcloud"
#######################################
os::ssh_master_alive() {
  [[ -n "${1:-}" ]] || return 1
  ssh -O check "$1" &>/dev/null
}

#######################################
# Sends a single desktop notification asking the user to open the shared SSH
# connection (`ssh -fN <host>`, one security key touch) that background daemons
# reuse. Repeats from the same or other daemons are suppressed by a marker file
# until os::ssh_master_notice_reset runs (i.e. once the connection is back), so
# each outage produces exactly one notification.
#
# Arguments:
#   $1 - host: SSH host alias to suggest (e.g. "gcloud").
#   $2 - requester: Optional name of the daemon that needs the connection.
# Environment:
#   SSH_MASTER_NOTICE_DIR - Marker directory (default: os::runtime_dir).
# Returns:
#   0 always.
#
# Usage Example:
#   os::ssh_master_notify_missing "gcloud" "Knock daemon"
#######################################
os::ssh_master_notify_missing() {
  local host="${1:-gcloud}"
  local requester="${2:-}"
  local marker
  marker="$(os::ssh_master_notice_marker "${host}")"
  [[ -e "${marker}" ]] && return 0
  : > "${marker}" 2>/dev/null || true
  os::notify -u critical -a "SSH" -g "ssh-master-${host}" -- \
    "No shared SSH connection to ${host}" \
    "Run: ssh -fN ${host} (touch your security key once).${requester:+ Needed by: ${requester}.}" \
    2>/dev/null || true
  return 0
}

#######################################
# Re-arms os::ssh_master_notify_missing for the next outage by removing its
# single-notification marker.
#
# Arguments:
#   $1 - host: SSH host alias (same value passed to the notify function).
# Returns:
#   0 always.
#
# Usage Example:
#   os::ssh_master_alive "gcloud" && os::ssh_master_notice_reset "gcloud"
#######################################
os::ssh_master_notice_reset() {
  rm -f "$(os::ssh_master_notice_marker "${1:-gcloud}")" 2>/dev/null || true
  return 0
}

#######################################
# Prints the marker file path used to de-duplicate "open a shared SSH
# connection" notifications for a host.
#
# Arguments:
#   $1 - host: SSH host alias.
# Outputs:
#   Writes the marker path to stdout.
#######################################
os::ssh_master_notice_marker() {
  local dir="${SSH_MASTER_NOTICE_DIR:-$(os::runtime_dir)}"
  local key="${1:-gcloud}"
  key="${key//[^A-Za-z0-9_.@-]/_}"
  printf '%s/ssh-master-missing-%s\n' "${dir%/}" "${key}"
}

#######################################
# Returns the modification time of a file in epoch seconds.
#
# Arguments:
#   $1 - path: File or directory path.
# Outputs:
#   Epoch timestamp integer to stdout (or 0 if file does not exist).
# Returns:
#   0 if stat succeeded, 1 otherwise.
#
# Usage Example:
#   mtime="$(os::file_mtime "/tmp/my_file")"
#######################################
os::file_mtime() {
  local target_path="$1"
  [[ -e "${target_path}" ]] || { printf '0\n'; return 1; }
  if os::is_macos; then
    stat -f %m "${target_path}" 2>/dev/null || { printf '0\n'; return 1; }
  else
    stat -c %Y "${target_path}" 2>/dev/null || { printf '0\n'; return 1; }
  fi
}

#######################################
# Base64-encodes standard input without line wraps (portable replacement for GNU
# `base64 -w0`).
#
# Arguments:
#   None (reads from stdin).
# Outputs:
#   Single-line base64 string to stdout.
# Returns:
#   0 on success.
#
# Usage Example:
#   encoded="$(printf '%s' "hello" | os::base64_nowrap)"
#######################################
os::base64_nowrap() {
  base64 | tr -d '\n\r'
}

#######################################
# Executes a command with a timeout duration (portable across GNU `timeout`,
# Homebrew `gtimeout`, and pure-bash fallback).
#
# Arguments:
#   $1 - duration: Timeout in seconds (optionally suffixed with 's', e.g. '5s').
#   $@ - command and arguments to execute.
# Returns:
#   Exit code of the command, or 124 on timeout.
#
# Usage Example:
#   os::timeout 3s ssh gcloud true
#######################################
os::timeout() {
  local duration="$1"
  shift
  if command -v timeout &>/dev/null; then
    timeout "${duration}" "$@"
    return $?
  elif command -v gtimeout &>/dev/null; then
    gtimeout "${duration}" "$@"
    return $?
  fi

  local secs="${duration%s}"
  "$@" <&0 &
  local cmd_pid=$!
  # Pure-bash fallback (stock macOS has neither binary). The watcher keeps no
  # handle on the caller's stdio, so a $(...) or pipe reading this function's
  # output is not held open after the command exits, and when cancelled it
  # kills and reaps its own sleep instead of leaving it running for ${secs}.
  # `jobs -p` (not a PID variable) finds the sleep even if the TERM arrives
  # between starting it and recording its PID. (Bash 3.2 can still wait out
  # the sleep when a builtin finishes before the watcher has set its trap.)
  (
    fired=0
    trap 'kill $(jobs -p) 2>/dev/null; wait; exit $(( fired ? 124 : 0 ))' TERM
    sleep "${secs}" &
    wait $!
    if kill -0 "${cmd_pid}" 2>/dev/null; then
      fired=1
      kill -TERM "${cmd_pid}" 2>/dev/null || true
      exit 124
    fi
  ) </dev/null >/dev/null 2>&1 &
  local watcher_pid=$!
  local rc=0 watcher_rc=0
  wait "${cmd_pid}" 2>/dev/null || rc=$?
  kill -TERM "${watcher_pid}" 2>/dev/null || true
  wait "${watcher_pid}" 2>/dev/null || watcher_rc=$?
  if (( watcher_rc == 124 )); then
    return 124
  fi
  return "${rc}"
}

#######################################
# Acquires a non-blocking advisory lock on a file descriptor or lockfile path.
#
# Arguments:
#   $1 - fd_or_path: Numeric file descriptor (when `flock` is installed) or
#        lockfile path.
# Returns:
#   0 if lock was acquired, 1 otherwise.
#
# Usage Example:
#   exec 9>"${lock_file}"
#   os::flock_nb 9 || exit 1
#######################################
os::flock_nb() {
  local target="$1"
  if command -v flock &>/dev/null; then
    flock -n "${target}"
    return $?
  fi
  local lock_dir="/tmp/os_compat_lock_${UID:-$(id -u)}_${target//[^a-zA-Z0-9_.-]/_}.d"
  if mkdir "${lock_dir}" 2>/dev/null; then
    printf '%s\n' "$$" > "${lock_dir}/pid"
    return 0
  fi
  if [[ -f "${lock_dir}/pid" ]]; then
    local owner_pid
    owner_pid="$(head -n 1 "${lock_dir}/pid" 2>/dev/null | tr -d '[:space:]')"
    if [[ -n "${owner_pid}" ]] && ! kill -0 "${owner_pid}" 2>/dev/null; then
      rm -rf "${lock_dir}" 2>/dev/null || true
      if mkdir "${lock_dir}" 2>/dev/null; then
        printf '%s\n' "$$" > "${lock_dir}/pid"
        return 0
      fi
    fi
  fi
  return 1
}

#######################################
# Sends a single ICMP ping with a 1-second timeout and outputs the round-trip
# latency in milliseconds.
#
# Arguments:
#   $1 - host: Target hostname or IP (default: 8.8.8.8).
# Outputs:
#   Round-trip time in ms (or empty string on timeout/error).
# Returns:
#   0 if ping succeeded, 1 otherwise.
#
# Usage Example:
#   rtt="$(os::ping_once_ms 8.8.8.8)"
#######################################
os::ping_once_ms() {
  local host="${1:-8.8.8.8}"
  local out
  if os::is_macos; then
    # On macOS BSD ping, -W wait time is in milliseconds (1000ms = 1s)
    out="$(ping -c 1 -W 1000 "${host}" 2>/dev/null || true)"
  else
    # On Linux iputils ping, -W timeout is in seconds (1s)
    out="$(ping -c 1 -W 1 "${host}" 2>/dev/null || true)"
  fi
  local rtt
  rtt="$(printf '%s\n' "${out}" | sed -n 's/.*time=\([^ ]*\).*/\1/p' | head -n 1)"
  if [[ -n "${rtt}" ]]; then
    printf '%s\n' "${rtt}"
    return 0
  fi
  return 1
}

#######################################
# Outputs the number of online logical CPUs (sysconf _SC_NPROCESSORS_ONLN).
#
# Arguments:
#   None
# Outputs:
#   CPU count to stdout ('1' if it cannot be determined).
# Returns:
#   0 if the count was determined, 1 if it fell back to 1.
#
# Usage Example:
#   ncpu="$(os::cpu_count)"
#######################################
os::cpu_count() {
  local count=""
  if os::is_macos; then
    count="$(sysctl -n hw.activecpu 2>/dev/null || true)"
  else
    count="$(getconf _NPROCESSORS_ONLN 2>/dev/null || true)"
  fi
  if [[ "${count}" =~ ^[0-9]+$ ]] && (( count > 0 )); then
    printf '%s\n' "${count}"
    return 0
  fi
  printf '1\n'
  return 1
}

#######################################
# Outputs the 1, 5 and 15 minute load averages (`sysctl vm.loadavg` on Darwin,
# /proc/loadavg on Linux).
#
# Arguments:
#   None
# Outputs:
#   Space-separated load averages to stdout, e.g. "2.31 2.14 2.04".
# Returns:
#   0 on success, 1 if the load averages could not be read.
#
# Usage Example:
#   read -r load1 load5 load15 <<< "$(os::load_averages)"
#######################################
os::load_averages() {
  local raw=""
  if os::is_macos; then
    # Prints "{ 2.31 2.14 2.04 }".
    raw="$(sysctl -n vm.loadavg 2>/dev/null | tr -d '{}' || true)"
  else
    raw="$(cat "${OS_COMPAT_PROC_ROOT:-/proc}/loadavg" 2>/dev/null || true)"
  fi
  local one="" five="" fifteen="" number_re='^[0-9]+([.][0-9]+)?$'
  read -r one five fifteen _ <<< "${raw}"
  if [[ "${one}" =~ ${number_re} && "${five}" =~ ${number_re} && "${fifteen}" =~ ${number_re} ]]; then
    printf '%s %s %s\n' "${one}" "${five}" "${fifteen}"
    return 0
  fi
  return 1
}

#######################################
# Outputs used and total physical memory in MiB, using the same definitions as
# the tmux-mem-cpu-load plugin: on Darwin, memory that is neither free nor
# file-backed cache counts as used (`vm_stat` "Pages free" already excludes
# speculative pages); on Linux, MemTotal + Shmem - MemFree - Buffers - Cached -
# SReclaimable from /proc/meminfo.
#
# Arguments:
#   None
# Outputs:
#   "<used_mib> <total_mib>" to stdout, e.g. "43391 49152".
# Returns:
#   0 on success, 1 if memory statistics could not be read.
#
# Usage Example:
#   read -r used_mb total_mb <<< "$(os::memory_used_total_mb)"
#######################################
os::memory_used_total_mb() {
  local used_kib="" total_kib=""
  if os::is_macos; then
    local total_bytes vm page_size free_pages file_pages
    total_bytes="$(sysctl -n hw.memsize 2>/dev/null || true)"
    vm="$(vm_stat 2>/dev/null || true)"
    page_size="$(printf '%s\n' "${vm}" | sed -n 's/.*page size of \([0-9][0-9]*\) bytes.*/\1/p' | head -n 1)"
    free_pages="$(printf '%s\n' "${vm}" | awk -F: '$1 == "Pages free" { gsub(/[^0-9]/, "", $2); print $2; exit }')"
    file_pages="$(printf '%s\n' "${vm}" | awk -F: '$1 == "File-backed pages" { gsub(/[^0-9]/, "", $2); print $2; exit }')"
    if [[ "${total_bytes}" =~ ^[0-9]+$ && "${page_size}" =~ ^[0-9]+$ && \
          "${free_pages}" =~ ^[0-9]+$ && "${file_pages}" =~ ^[0-9]+$ ]]; then
      total_kib=$(( total_bytes / 1024 ))
      used_kib=$(( (total_bytes - (free_pages + file_pages) * page_size) / 1024 ))
    fi
  else
    local meminfo="${OS_COMPAT_PROC_ROOT:-/proc}/meminfo"
    if [[ -r "${meminfo}" ]]; then
      local mem_line
      mem_line="$(awk '
        { key = $1; sub(/:$/, "", key); kib[key] = $2 }
        END {
          if (kib["MemTotal"] == "") exit
          used = kib["MemTotal"] - kib["MemFree"] + kib["Shmem"] \
                 - kib["Buffers"] - kib["Cached"] - kib["SReclaimable"]
          printf "%d %d\n", used, kib["MemTotal"]
        }' "${meminfo}" 2>/dev/null || true)"
      read -r used_kib total_kib <<< "${mem_line}"
    fi
  fi
  if [[ "${used_kib}" =~ ^[0-9]+$ && "${total_kib}" =~ ^[0-9]+$ ]] && (( total_kib > 0 )); then
    printf '%s %s\n' "$(( used_kib / 1024 ))" "$(( total_kib / 1024 ))"
    return 0
  fi
  return 1
}

#######################################
# Samples overall CPU utilization over an interval, the way tmux-mem-cpu-load
# does: busy (user + nice + system) time as a share of all CPU time. Uses
# `iostat` on Darwin (whole percentages, no locally compiled helper needed) and
# two /proc/stat samples on Linux. Blocks for the sampling interval.
#
# Arguments:
#   $1 - interval_secs: Sampling interval in whole seconds (default: 1).
# Outputs:
#   Busy percentage as an integer from 0 to 100 to stdout.
# Returns:
#   0 on success, 1 if CPU statistics could not be sampled.
#
# Usage Example:
#   cpu_pct="$(os::cpu_busy_percent 1)"
#######################################
os::cpu_busy_percent() {
  local interval="${1:-1}"
  [[ "${interval}" =~ ^[0-9]+$ ]] && (( interval > 0 )) || interval=1
  local busy=""
  if os::is_macos; then
    # With no disks (-n 0) iostat prints "us sy id 1m 5m 15m" rows: the first
    # covers the time since boot, the last one the sampling interval.
    local idle
    idle="$(iostat -n 0 -c 2 -w "${interval}" 2>/dev/null |
      awk '$1 ~ /^[0-9]+$/ && $3 ~ /^[0-9]+$/ { idle = $3 } END { print idle }')"
    if [[ "${idle}" =~ ^[0-9]+$ ]]; then
      busy=$(( 100 - idle ))
    fi
  else
    local stat_file="${OS_COMPAT_PROC_ROOT:-/proc}/stat"
    local label u1 n1 s1 i1 u2 n2 s2 i2
    if read -r label u1 n1 s1 i1 _ 2>/dev/null < "${stat_file}"; then
      sleep "${interval}"
      if read -r label u2 n2 s2 i2 _ 2>/dev/null < "${stat_file}"; then
        busy="$(os::_cpu_busy_from_ticks "${u1}" "${n1}" "${s1}" "${i1}" "${u2}" "${n2}" "${s2}" "${i2}")"
      fi
    fi
  fi
  if [[ "${busy}" =~ ^-?[0-9]+$ ]]; then
    (( busy < 0 )) && busy=0
    (( busy > 100 )) && busy=100
    printf '%s\n' "${busy}"
    return 0
  fi
  return 1
}

#######################################
# Computes the busy CPU percentage between two /proc/stat style tick samples.
#
# Arguments:
#   $1..$4 - user, nice, system and idle ticks of the first sample.
#   $5..$8 - user, nice, system and idle ticks of the second sample.
# Outputs:
#   Busy percentage (truncated integer) to stdout; 0 if no ticks elapsed.
# Returns:
#   0 on success, 1 if any argument is not a non-negative integer.
#
# Usage Example:
#   os::_cpu_busy_from_ticks 100 0 50 850 160 0 70 940   # prints 47
#######################################
os::_cpu_busy_from_ticks() {
  local arg
  for arg in "$@"; do
    [[ "${arg}" =~ ^[0-9]+$ ]] || return 1
  done
  (( $# == 8 )) || return 1
  local busy_delta=$(( ($5 + $6 + $7) - ($1 + $2 + $3) ))
  local total_delta=$(( busy_delta + ($8 - $4) ))
  if (( total_delta <= 0 )); then
    printf '0\n'
  else
    printf '%s\n' "$(( busy_delta * 100 / total_delta ))"
  fi
}

#######################################
# Checks whether a given PID is stuck in uninterruptible sleep ('D' state on
# Linux /proc/<pid>/status, 'U' state on Darwin `ps`).
#
# Arguments:
#   $1 - pid: Process ID to inspect.
# Returns:
#   0 if the process is in uninterruptible sleep, 1 otherwise.
#
# Usage Example:
#   if os::pid_is_uninterruptible "${pid}"; then echo "stuck"; fi
#######################################
os::pid_is_uninterruptible() {
  local pid="$1"
  [[ -n "${pid}" && "${pid}" =~ ^[0-9]+$ ]] || return 1
  if os::is_macos; then
    local state
    state="$(ps -o state= -p "${pid}" 2>/dev/null | tr -d '[:space:]')"
    [[ "${state}" == U* ]]
    return $?
  fi
  if [[ -r "/proc/${pid}/status" ]]; then
    grep -qE '^State:[[:space:]]+D' "/proc/${pid}/status" 2>/dev/null
    return $?
  fi
  return 1
}

#######################################
# Retrieves the full command line of a running process.
#
# Arguments:
#   $1 - pid: Process ID to inspect.
# Outputs:
#   Space-separated command line string to stdout.
# Returns:
#   0 if process exists and command line was retrieved, 1 otherwise.
#
# Usage Example:
#   cmdline="$(os::pid_cmdline "$$")"
#######################################
os::pid_cmdline() {
  local pid="$1"
  [[ -n "${pid}" && "${pid}" =~ ^[0-9]+$ ]] || return 1
  kill -0 "${pid}" 2>/dev/null || return 1

  if os::is_linux && [[ -r "/proc/${pid}/cmdline" ]]; then
    local cmd
    cmd="$({ tr '\0' ' ' < "/proc/${pid}/cmdline"; } 2>/dev/null || true)"
    if [[ -n "${cmd}" ]]; then
      printf '%s\n' "${cmd}"
      return 0
    fi
  fi

  ps -o command= -p "${pid}" 2>/dev/null
}

#######################################
# Lists resolved absolute file paths currently held open by a process.
# Strips `lsof -Fn` field prefixes ('p<PID>' and 'n') on Darwin so every emitted
# line is a clean absolute filesystem path starting with '/'.
#
# Arguments:
#   $1 - pid: Process ID to inspect.
# Outputs:
#   Newline-separated absolute file paths (each starting with '/') to stdout.
# Returns:
#   0 always.
#
# Usage Example:
#   while IFS= read -r path; do
#     echo "Open file: ${path}"
#   done < <(os::pid_open_files "$$")
#######################################
os::pid_open_files() {
  local pid="$1"
  [[ -n "${pid}" && "${pid}" =~ ^[0-9]+$ ]] || return 0

  if os::is_linux && [[ -d "/proc/${pid}/fd" ]]; then
    local fd_link target_path
    for fd_link in "/proc/${pid}/fd"/*; do
      [[ -e "${fd_link}" || -L "${fd_link}" ]] || continue
      target_path="$(readlink "${fd_link}" 2>/dev/null || true)"
      if [[ "${target_path}" == /* ]]; then
        printf '%s\n' "${target_path}"
      fi
    done
    return 0
  fi

  if command -v lsof &>/dev/null; then
    lsof -n -P -p "${pid}" -Fn 2>/dev/null | sed -n 's/^n\(\/.*\)/\1/p'
  fi
  return 0
}

#######################################
# Checks whether a directory path is currently an active filesystem mountpoint.
#
# Arguments:
#   $1 - mount_dir: Directory path to check.
# Returns:
#   0 if mounted, 1 otherwise.
#
# Usage Example:
#   if os::is_mounted "${HOME}/notes"; then echo "Mounted"; fi
#######################################
os::is_mounted() {
  local mount_dir="${1%/}"
  [[ -n "${mount_dir}" ]] || return 1

  if os::is_macos; then
    mount 2>/dev/null | grep -Fq " on ${mount_dir} ("
    return $?
  fi

  if command -v findmnt &>/dev/null; then
    findmnt -M "${mount_dir}" &>/dev/null && return 0
  fi
  if command -v mountpoint &>/dev/null; then
    mountpoint -q "${mount_dir}" 2>/dev/null && return 0
  fi
  return 1
}

#######################################
# Forcefully/lazily unmounts a FUSE/SSHFS mountpoint across Linux and macOS.
#
# Arguments:
#   $1 - mount_dir: Directory path to unmount.
# Returns:
#   0 if unmounted (or not mounted), non-zero on failure.
#
# Usage Example:
#   os::unmount_lazy "${HOME}/notes"
#######################################
os::unmount_lazy() {
  local mount_dir="${1%/}"
  [[ -n "${mount_dir}" ]] || return 1

  if os::is_macos; then
    diskutil unmount force "${mount_dir}" &>/dev/null || umount -f "${mount_dir}" &>/dev/null || true
    return 0
  fi

  if command -v fusermount3 &>/dev/null; then
    fusermount3 -u -z "${mount_dir}" 2>/dev/null && return 0
  fi
  if command -v fusermount &>/dev/null; then
    fusermount -u -z "${mount_dir}" 2>/dev/null && return 0
  fi
  umount -l "${mount_dir}" 2>/dev/null || umount "${mount_dir}" 2>/dev/null || true
  return 0
}

#######################################
# Plays an audio file asynchronously or synchronously using the native OS audio
# player (`afplay` on macOS; `pw-play`, `ffplay`, `paplay`, or `aplay` on Linux).
#
# Arguments:
#   $1 - audio_file: Path to the sound file to play.
# Returns:
#   0 if playback command succeeded, 1 otherwise.
#
# Usage Example:
#   os::play_audio "/System/Library/Sounds/Sosumi.aiff"
#######################################
os::play_audio() {
  local audio_file="$1"
  if os::is_macos; then
    if [[ ! -f "${audio_file}" || "${audio_file}" == *.oga ]]; then
      audio_file="/System/Library/Sounds/Sosumi.aiff"
    fi
    if command -v afplay &>/dev/null && [[ -f "${audio_file}" ]]; then
      afplay "${audio_file}" &>/dev/null
      return $?
    fi
    return 1
  fi

  [[ -f "${audio_file}" ]] || return 1
  if command -v pw-play &>/dev/null; then
    pw-play "${audio_file}" &>/dev/null && return 0
  fi
  if command -v ffplay &>/dev/null; then
    ffplay -nodisp -autoexit -loglevel quiet "${audio_file}" &>/dev/null && return 0
  fi
  if command -v paplay &>/dev/null; then
    paplay "${audio_file}" &>/dev/null && return 0
  fi
  if command -v aplay &>/dev/null; then
    aplay -q "${audio_file}" &>/dev/null && return 0
  fi
  return 1
}

#######################################
# Alias for os::play_audio.
#
# Arguments:
#   $1 - audio_file: Path to the sound file to play.
# Returns:
#   0 if playback command succeeded, 1 otherwise.
#
# Usage Example:
#   os::play_sound "${NOTIFICATION_SOUND}"
#######################################
os::play_sound() {
  os::play_audio "$@"
}

#######################################
# Resolves the absolute filesystem path to the `emacs` executable binary,
# bypassing any shell functions, aliases, or builtins via `type -P`.
#
# Arguments:
#   None
# Outputs:
#   Absolute path to the `emacs` executable to stdout.
# Returns:
#   0 if an executable `emacs` binary was found, 1 otherwise.
#
# Usage Example:
#   emacs_bin="$(os::emacs_bin)"
#######################################
os::emacs_bin() {
  local cand
  cand="$(type -P emacs 2>/dev/null || true)"
  if [[ -n "${cand}" && -x "${cand}" ]]; then
    printf '%s\n' "${cand}"
    return 0
  fi
  for cand in \
    /usr/local/bin/emacs \
    /Applications/Emacs.app/Contents/MacOS/Emacs \
    /opt/homebrew/bin/emacs \
    /usr/bin/emacs; do
    if [[ -x "${cand}" ]]; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  printf '%s\n' "/usr/bin/emacs"
  return 1
}

#######################################
# Resolves the absolute filesystem path to the `emacsclient` executable binary,
# bypassing any shell functions, aliases, or builtins via `type -P`.
#
# Arguments:
#   None
# Outputs:
#   Absolute path to the `emacsclient` executable to stdout.
# Returns:
#   0 if an executable `emacsclient` binary was found, 1 otherwise.
#
# Usage Example:
#   emacsclient_bin="$(os::emacsclient_bin)"
#######################################
os::emacsclient_bin() {
  local cand
  cand="$(type -P emacsclient 2>/dev/null || true)"
  if [[ -n "${cand}" && -x "${cand}" ]]; then
    printf '%s\n' "${cand}"
    return 0
  fi
  for cand in \
    /usr/local/bin/emacsclient \
    /Applications/Emacs.app/Contents/MacOS/bin/emacsclient \
    /opt/homebrew/bin/emacsclient \
    /usr/bin/emacsclient; do
    if [[ -x "${cand}" ]]; then
      printf '%s\n' "${cand}"
      return 0
    fi
  done
  printf '%s\n' "/usr/bin/emacsclient"
  return 1
}

#######################################
# Checks whether the Emacs daemon socket is live and accepting `emacsclient`
# connections.
#
# Arguments:
#   $1 - socket_name: Optional server socket name (default: EMACS_TTY_SERVER or
#        'tty-server').
# Returns:
#   0 if the socket responds to `--eval 't'`, 1 otherwise.
#
# Usage Example:
#   if os::emacs_socket_ready "tty-server"; then echo "Ready"; fi
#######################################
os::emacs_socket_ready() {
  local socket_name="${1:-${EMACS_TTY_SERVER:-tty-server}}"
  local emacsclient_bin
  emacsclient_bin="$(os::emacsclient_bin)" || return 1
  "${emacsclient_bin}" --socket-name="${socket_name}" --eval 't' &>/dev/null
}

#######################################
# Checks whether the Emacs daemon for the given socket is either ready on its
# socket or currently running/initializing in the process table.
#
# Arguments:
#   $1 - socket_name: Optional server socket name (default: EMACS_TTY_SERVER or
#        'tty-server').
# Returns:
#   0 if the daemon is running or socket is ready, 1 otherwise.
#
# Usage Example:
#   if os::emacs_daemon_running "tty-server"; then echo "Running"; fi
#######################################
os::emacs_daemon_running() {
  local socket_name="${1:-${EMACS_TTY_SERVER:-tty-server}}"
  if os::emacs_socket_ready "${socket_name}"; then
    return 0
  fi
  pgrep -if "emacs.*--(bg-|fg-)?daemon=${socket_name}" &>/dev/null
}

#######################################
# Ensures the Emacs daemon for the specified socket is running. Starts it in the
# background via `nohup` if not running, and optionally waits (`--wait`) until
# the socket accepts connections.
#
# Arguments:
#   [--wait|-w]     Block until the daemon socket is ready to accept clients
#                   (up to EMACS_DAEMON_WAIT_SECS seconds, default 300).
#   [socket_name]   Optional server socket name (default: EMACS_TTY_SERVER or
#                   'tty-server').
# Returns:
#   0 if the daemon was started (or already running) and ready, 1 on failure.
#
# Usage Example:
#   os::ensure_emacs_daemon --wait "tty-server"
#######################################
os::ensure_emacs_daemon() {
  local socket_name="${EMACS_TTY_SERVER:-tty-server}"
  local wait_for_socket=0
  while [[ $# -gt 0 ]]; do
    case "$1" in
      --wait|-w)
        wait_for_socket=1
        shift
        ;;
      *)
        socket_name="$1"
        shift
        ;;
    esac
  done

  if os::emacs_socket_ready "${socket_name}"; then
    return 0
  fi

  local emacs_bin
  emacs_bin="$(os::emacs_bin)" || return 1
  local log_file="/tmp/emacs-${socket_name}-server.log"

  if ! pgrep -if "emacs.*--(bg-|fg-)?daemon=${socket_name}" &>/dev/null; then
    (nohup "${emacs_bin}" --daemon="${socket_name}" &> "${log_file}") & disown
  fi

  if (( wait_for_socket == 1 )); then
    # The first daemon start on a fresh machine downloads and byte-compiles
    # packages (MELPA) and can take a few minutes, so wait up to
    # EMACS_DAEMON_WAIT_SECS (default 300s) of wall-clock time. The loop still
    # bails out early if the daemon process exits before creating its socket.
    local max_wait_secs="${EMACS_DAEMON_WAIT_SECS:-300}"
    [[ "${max_wait_secs}" =~ ^[0-9]+$ ]] || max_wait_secs=300
    local start_secs="${SECONDS}"
    local next_progress_secs=30
    local elapsed_secs=0
    local attempts=0
    while ! os::emacs_socket_ready "${socket_name}"; do
      elapsed_secs=$(( SECONDS - start_secs ))
      if (( attempts == 5 )); then
        echo "Waiting for Emacs daemon (${socket_name}) to finish initializing (up to ${max_wait_secs}s; log: ${log_file})..." >&2
      elif (( elapsed_secs >= next_progress_secs )); then
        echo "Still waiting for Emacs daemon (${socket_name}) after ${elapsed_secs}s (log: ${log_file})..." >&2
        next_progress_secs=$(( next_progress_secs + 30 ))
      fi
      if (( elapsed_secs >= max_wait_secs )); then
        echo "ERROR: Timed out waiting for Emacs daemon (${socket_name}) after ${max_wait_secs}s. Check ${log_file}." >&2
        return 1
      fi
      if (( attempts > 3 )) && ! pgrep -if "emacs.*--(bg-|fg-)?daemon=${socket_name}" &>/dev/null; then
        if ! os::emacs_socket_ready "${socket_name}"; then
          echo "ERROR: Emacs daemon (${socket_name}) exited before creating socket. Log (${log_file}):" >&2
          tail -n 20 "${log_file}" >&2 2>/dev/null || true
          return 1
        fi
      fi
      sleep 0.1
      # Not ((attempts++)): it returns status 1 when attempts is 0, which aborts
      # callers running under `set -e` on Bash >= 4.1 (e.g. Linux; macOS
      # /bin/bash 3.2 ignores failing (( )) under errexit).
      attempts=$(( attempts + 1 ))
    done
  fi
  return 0
}
