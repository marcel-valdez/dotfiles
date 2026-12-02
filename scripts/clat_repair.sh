#!/bin/bash
# ==============================================================================
# clat_repair.sh: restart the network service when macOS's CLAT46 breaks
# ==============================================================================
# On an IPv6-only network macOS reaches IPv4 through CLAT46 (464XLAT). After a
# wake from sleep macOS 27 re-allocates the CLAT address but does not restart
# the kernel translator (no SIOCCLAT46_START in the IPConfiguration log), so
# every IPv4 connect fails with ENOENT ("No such file or directory") while IPv6
# keeps working, until the service is made inactive and active again. This does
# that automatically. It runs as a root LaunchDaemon (every 60 s and on wake)
# and restarts the primary interface's network service only when:
#   1. the primary IPv4 interface uses CLAT46 (scutil --nwi),
#   2. an IPv4 connect fails with ENOENT, again CONFIRM_DELAY seconds later,
#   3. IPv6 works (so the network itself is up), and
#   4. the cooldown since the last repair is over (COOLDOWN, doubled for each
#      repair in a row that did not help, up to 32x).
# Healthy runs are silent; decisions worth knowing are logged to LOG.
#
# Usage:
#   clat_repair.sh             check and repair if needed (root; launchd runs this)
#   clat_repair.sh --dry-run   check and print the decision (any user)
#
# Install / uninstall (root): ~/scripts/install_clat_repair.sh [--uninstall]
# Log: /var/log/clat-repair.log    Test: ~/scripts/tests/test_clat_repair.sh
# ==============================================================================

# System binaries only: this runs as root (CLAT_REPAIR_TEST_BIN is for tests).
PATH="${CLAT_REPAIR_TEST_BIN:+${CLAT_REPAIR_TEST_BIN}:}/usr/bin:/bin:/usr/sbin:/sbin"
export PATH

LOG="${CLAT_REPAIR_LOG:-/var/log/clat-repair.log}"
STATE_DIR="${CLAT_REPAIR_STATE_DIR:-/var/db/com.marcelvaldez.clat-repair}"
IPV4_TARGET="${CLAT_REPAIR_IPV4_TARGET:-8.8.8.8}"
IPV6_TARGET="${CLAT_REPAIR_IPV6_TARGET:-2001:4860:4860::8888}"
PORT="${CLAT_REPAIR_PORT:-443}"
CONFIRM_DELAY="${CLAT_REPAIR_CONFIRM_DELAY:-10}"
TOGGLE_PAUSE="${CLAT_REPAIR_TOGGLE_PAUSE:-3}"
VERIFY_TIMEOUT="${CLAT_REPAIR_VERIFY_TIMEOUT:-30}"
COOLDOWN="${CLAT_REPAIR_COOLDOWN:-600}"
REQUIRE_ROOT="${CLAT_REPAIR_REQUIRE_ROOT:-1}"

DRY_RUN=0
SERVICE_OFF=""   # set while a service is turned off, for the exit trap
LOCKED=0

log() {  # log LEVEL MESSAGE...: to LOG, or to stdout in --dry-run
  local level="$1"
  shift
  local line
  line="$(date '+%Y-%m-%d %H:%M:%S') [${level}] $*"
  if (( DRY_RUN )); then
    echo "${line}"
  else
    echo "${line}" >> "${LOG}"
  fi
}

# log_once KEY LEVEL MESSAGE...: logs unless the previous log_once used KEY,
# so a condition that persists across runs is reported once.
log_once() {
  local key="$1"
  shift
  if (( ! DRY_RUN )) && [[ "$(cat "${STATE_DIR}/last_note" 2>/dev/null)" == "${key}" ]]; then
    return 0
  fi
  (( DRY_RUN )) || echo "${key}" > "${STATE_DIR}/last_note"
  log "$@"
}

clear_note() {
  (( DRY_RUN )) || rm -f "${STATE_DIR}/last_note"
}

# Prints the primary IPv4 interface (the first one scutil --nwi lists) if it
# uses CLAT46, e.g. "en7"; prints nothing otherwise.
clat_interface() {
  scutil --nwi 2>/dev/null | awk '
    /^IPv4 network interface information/ { in4 = 1; next }
    /^IPv6 network interface information/ { exit }
    in4 && $2 == ":" && $3 == "flags" {
      if (index($0, "CLAT46")) print $1
      exit
    }'
}

# probe FAMILY TARGET: prints ok, enoent (the CLAT failure) or fail.
probe() {
  local out
  if out="$(nc "-$1" -z -G 3 "$2" "${PORT}" 2>&1)"; then
    echo ok
  elif [[ "${out}" == *"No such file or directory"* ]]; then
    echo enoent
  else
    echo fail
  fi
}

# Prints the network service name whose device is $1 (e.g. "Realtek LAN").
service_for_interface() {
  networksetup -listnetworkserviceorder 2>/dev/null | awk -v dev="$1" '
    /^\([0-9]+\) / || /^\(\*\) / { name = $0; sub(/^\([0-9*]+\) /, "", name); next }
    index($0, "Device: " dev ")") { print name; exit }'
}

read_number() {  # read_number FILE: the integer in FILE, else 0
  local value
  value="$(cat "$1" 2>/dev/null)"
  case "${value}" in
    ''|*[!0-9]*) echo 0 ;;
    *) echo "${value}" ;;
  esac
}

on_exit() {
  if [[ -n "${SERVICE_OFF}" ]]; then
    networksetup -setnetworkserviceenabled "${SERVICE_OFF}" on
    log WARN "interrupted while '${SERVICE_OFF}' was off; re-enabled it"
  fi
  if (( LOCKED )); then
    rmdir "${STATE_DIR}/lock" 2>/dev/null
  fi
}

restart_service() {  # restart_service NAME: inactive, then active again
  SERVICE_OFF="$1"
  networksetup -setnetworkserviceenabled "$1" off
  sleep "${TOGGLE_PAUSE}"
  networksetup -setnetworkserviceenabled "$1" on
  SERVICE_OFF=""
}

main() {
  case "${1:-}" in
    --dry-run) DRY_RUN=1 ;;
    -h|--help) awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); if ($0 !~ /^=+$/) print; next } NR > 1 { exit }' "$0"; return 0 ;;
    '') ;;
    *) echo "unknown argument: $1 (see --help)" >&2; return 2 ;;
  esac
  [[ "$(uname -s)" == "Darwin" ]] || return 0
  if (( ! DRY_RUN )) && [[ "${REQUIRE_ROOT}" == "1" ]] && [[ "$(id -u)" != "0" ]]; then
    echo "clat_repair.sh: must run as root (or use --dry-run)" >&2
    return 1
  fi

  trap on_exit EXIT
  trap 'exit 143' TERM
  trap 'exit 130' INT
  trap 'exit 129' HUP
  if (( ! DRY_RUN )); then
    mkdir -p "${STATE_DIR}" || return 1
    if ! mkdir "${STATE_DIR}/lock" 2>/dev/null; then
      # Another run holds the lock; take over a stale one (> 5 min).
      local lock_age=$(( $(date +%s) - $(stat -f %m "${STATE_DIR}/lock" 2>/dev/null || date +%s) ))
      (( lock_age > 300 )) || return 0
      rmdir "${STATE_DIR}/lock" 2>/dev/null
      mkdir "${STATE_DIR}/lock" 2>/dev/null || return 0
    fi
    LOCKED=1
  fi

  local iface v4 v6 service
  iface="$(clat_interface)"
  if [[ -z "${iface}" ]]; then
    (( DRY_RUN )) && log INFO "the primary IPv4 interface does not use CLAT46; nothing to do"
    return 0
  fi
  v4="$(probe 4 "${IPV4_TARGET}")"
  if [[ "${v4}" != "enoent" ]]; then
    (( DRY_RUN )) && log INFO "IPv4 via CLAT46 on ${iface} works (probe: ${v4}); nothing to do"
    clear_note
    return 0
  fi

  # Right after a wake the network is still settling: confirm first.
  sleep "${CONFIRM_DELAY}"
  if [[ "$(clat_interface)" != "${iface}" ]] || [[ "$(probe 4 "${IPV4_TARGET}")" != "enoent" ]]; then
    (( DRY_RUN )) && log INFO "IPv4 via CLAT46 on ${iface} recovered within ${CONFIRM_DELAY}s; nothing to do"
    return 0
  fi

  v6="$(probe 6 "${IPV6_TARGET}")"
  if [[ "${v6}" != "ok" ]]; then
    log_once "ipv6-down" WARN "IPv4 via CLAT46 on ${iface} fails with ENOENT, but IPv6 is down too (probe: ${v6}); leaving the network alone"
    return 0
  fi

  service="$(service_for_interface "${iface}")"
  if [[ -z "${service}" ]]; then
    log_once "no-service-${iface}" ERROR "IPv4 via CLAT46 is broken, but there is no network service for ${iface}"
    return 1
  fi

  local now last failures cooldown
  now="$(date +%s)"
  last="$(read_number "${STATE_DIR}/last_repair")"
  failures="$(read_number "${STATE_DIR}/failures")"
  (( failures > 5 )) && failures=5
  cooldown=$(( COOLDOWN << failures ))
  if (( now - last < cooldown )); then
    log_once "cooldown-${last}" INFO "IPv4 via CLAT46 on ${iface} is broken, but the last repair was $(( now - last ))s ago; cooldown ${cooldown}s"
    return 0
  fi

  if (( DRY_RUN )); then
    log INFO "IPv4 via CLAT46 on ${iface} is broken (ENOENT) and IPv6 works: would restart network service '${service}' (${iface})"
    return 0
  fi

  log WARN "IPv4 via CLAT46 on ${iface} is broken (connect: No such file or directory) and IPv6 works; restarting network service '${service}' (${iface})"
  echo "${now}" > "${STATE_DIR}/last_repair"
  restart_service "${service}"

  local waited=0
  while (( waited < VERIFY_TIMEOUT )); do
    sleep 2
    waited=$(( waited + 2 ))
    v4="$(probe 4 "${IPV4_TARGET}")"
    if [[ "${v4}" == "ok" ]]; then
      log INFO "IPv4 works again ${waited}s after restarting '${service}'"
      echo 0 > "${STATE_DIR}/failures"
      clear_note
      return 0
    fi
  done
  echo $(( $(read_number "${STATE_DIR}/failures") + 1 )) > "${STATE_DIR}/failures"
  log ERROR "IPv4 still broken ${VERIFY_TIMEOUT}s after restarting '${service}' (probe: ${v4})"
  return 1
}

main "$@"
