#!/usr/bin/env bash
# ==============================================================================
# Regression tests: scripts/clat_repair.sh (+ install_clat_repair.sh)
# ==============================================================================
# On an IPv6-only network macOS reaches IPv4 through CLAT46 (464XLAT). After a
# wake from sleep macOS 27 re-allocates the CLAT address without restarting the
# kernel translator, so IPv4 connects fail with ENOENT until the network service
# is made inactive and active again. clat_repair.sh (a root LaunchDaemon) does
# that automatically, but only when it is safe. The script runs here under
# /bin/bash (3.2, like launchd) against mocked scutil / networksetup / nc /
# sleep. Checks:
#   1. healthy CLAT: nothing is touched, nothing is logged
#   2. broken CLAT (IPv4 ENOENT twice, IPv6 OK): the interface's service is
#      turned off and on, and the recovery is logged
#   3. a transient ENOENT (gone at the confirmation probe): nothing is touched
#   4. no CLAT46 on the primary interface (e.g. Wi-Fi with native IPv4): none
#   5. IPv6 down as well (network down, not the CLAT bug): none, warned once
#   6. IPv4 failing for another reason (timeout): none
#   7. cooldown after a repair: none, logged once; it doubles per failed repair
#   8. --dry-run reports the decision without root and without touching
#   9. a repair that does not help is logged as an error, service left enabled
#  10. killed while the service is off: the exit trap turns it back on
#  11. refuses to run without root (unless --dry-run)
#  12. service lookup copes with disabled services and look-alike devices;
#      an interface without a service is an error, nothing is touched
#  13. a run already in progress (lock held) makes another run a no-op
#  14. installer: copies the script and plist to the given prefix (never
#      symlinks), the plist runs the installed copy; --uninstall removes them
#
# Usage Example:
#   bash ~/scripts/tests/test_clat_repair.sh
# ==============================================================================

set -uo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPAIR="${REPAIR:-${SCRIPT_DIR}/../clat_repair.sh}"
INSTALLER="${INSTALLER:-${SCRIPT_DIR}/../install_clat_repair.sh}"
PLIST_SRC="${PLIST_SRC:-${SCRIPT_DIR}/../../.config/launchd/com.marcelvaldez.clat-repair.plist}"
BASH32="${BASH32:-/bin/bash}"
PASS_COUNT=0
FAIL_COUNT=0

if [[ "$(uname -s)" != "Darwin" ]]; then
  echo "SKIP: macOS-only (CLAT46 / networksetup)"
  exit 0
fi

TEST_ROOT="$(mktemp -d "/tmp/test_clat_repair_XXXXXX")"
trap 'rm -rf "${TEST_ROOT}"' EXIT

assert_eq() {
  local expected="$1"
  local actual="$2"
  local msg="$3"
  if [[ "${expected}" == "${actual}" ]]; then
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "FAIL: ${msg}" >&2
    echo "  expected: ${expected}" >&2
    echo "  actual:   ${actual}" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

assert_contains() {
  local haystack="$1"
  local needle="$2"
  local msg="$3"
  if [[ "${haystack}" == *"${needle}"* ]]; then
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "FAIL: ${msg}" >&2
    echo "  expected substring: ${needle}" >&2
    echo "  in: ${haystack}" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

# ------------------------------------------------------------------------------
# Mocks (shared): each case gets its own MOCK_DIR with state and call logs.
# ------------------------------------------------------------------------------
MOCK_BIN="${TEST_ROOT}/bin"
mkdir -p "${MOCK_BIN}"

cat > "${MOCK_BIN}/scutil" << 'EOF'
#!/bin/bash
[[ "$1" == "--nwi" ]] && cat "${MOCK_DIR}/nwi"
EOF

cat > "${MOCK_BIN}/networksetup" << 'EOF'
#!/bin/bash
case "$1" in
  -listnetworkserviceorder) cat "${MOCK_DIR}/services" ;;
  -setnetworkserviceenabled)
    echo "$2|$3" >> "${MOCK_DIR}/networksetup.log"
    if [[ "$3" == "on" && -e "${MOCK_DIR}/repair_works" ]]; then
      echo ok > "${MOCK_DIR}/nc4"
    fi
    ;;
esac
EOF

# nc -4|-6 -z -G N TARGET PORT: the outcome comes from MOCK_DIR/nc4 or nc6,
# one line per call (the last line repeats): ok | enoent | timeout.
cat > "${MOCK_BIN}/nc" << 'EOF'
#!/bin/bash
family="${1#-}"
target="${@: -2:1}"
port="${@: -1}"
state_file="${MOCK_DIR}/nc${family}"
outcome="$(head -n 1 "${state_file}" 2>/dev/null)"
if [[ "$(wc -l < "${state_file}" | tr -d ' ')" -gt 1 ]]; then
  sed -i '' '1d' "${state_file}"
fi
echo "${family} ${target} ${port} ${outcome}" >> "${MOCK_DIR}/nc.log"
case "${outcome}" in
  ok) echo "Connection to ${target} port ${port} [tcp/https] succeeded!"; exit 0 ;;
  enoent) echo "nc: connectx to ${target} port ${port} (tcp) failed: No such file or directory" >&2; exit 1 ;;
  *) echo "nc: connectx to ${target} port ${port} (tcp) failed: Operation timed out" >&2; exit 1 ;;
esac
EOF

# sleep: instant; records durations. If MOCK_DIR/kill_at_sleep holds N, the
# N-th call sends SIGTERM to the script (its parent) first.
cat > "${MOCK_BIN}/sleep" << 'EOF'
#!/bin/bash
echo "$1" >> "${MOCK_DIR}/sleep.log"
if [[ -r "${MOCK_DIR}/kill_at_sleep" ]] && \
   [[ "$(wc -l < "${MOCK_DIR}/sleep.log" | tr -d ' ')" == "$(cat "${MOCK_DIR}/kill_at_sleep")" ]]; then
  kill -TERM "${PPID}"
fi
exit 0
EOF
chmod +x "${MOCK_BIN}"/*

NWI_CLAT='Network information

IPv4 network interface information
     en7 : flags      : 0x47 (IPv4,IPv6,DNS,CLAT46)
           address    : 192.0.0.2
           reach      : 0x00000002 (Reachable)

   REACH : flags 0x00000002 (Reachable)

IPv6 network interface information
     en7 : flags      : 0x47 (IPv4,IPv6,DNS,CLAT46)
           address    : 2a00:79e0:2ecb:2:429:435b:5961:ebb8
           reach      : 0x00000002 (Reachable)

   REACH : flags 0x00000002 (Reachable)

Network interfaces: en7'

NWI_WIFI='Network information

IPv4 network interface information
     en0 : flags      : 0x7 (IPv4,IPv6,DNS)
           address    : 10.1.2.3
           reach      : 0x00000002 (Reachable)

   REACH : flags 0x00000002 (Reachable)

IPv6 network interface information
     en0 : flags      : 0x7 (IPv4,IPv6,DNS)
           address    : 2001:db8::3
           reach      : 0x00000002 (Reachable)

   REACH : flags 0x00000002 (Reachable)

Network interfaces: en0'

SERVICES='An asterisk (*) denotes that a network service is disabled.
(*) Old LAN
(Hardware Port: Old LAN, Device: en70)

(1) Realtek LAN
(Hardware Port: Realtek LAN, Device: en7)

(2) USB 10/100/1000 LAN
(Hardware Port: USB 10/100/1000 LAN, Device: en8)

(3) Wi-Fi
(Hardware Port: Wi-Fi, Device: en0)
'

# new_case NAME NWI NC4_LINES NC6_LINES: fresh MOCK_DIR; sets CASE.
new_case() {
  CASE="${TEST_ROOT}/$1"
  mkdir -p "${CASE}/state"
  printf '%s\n' "$2" > "${CASE}/nwi"
  printf '%s\n' "${SERVICES}" > "${CASE}/services"
  printf '%b\n' "$3" > "${CASE}/nc4"
  printf '%b\n' "$4" > "${CASE}/nc6"
}

# run_repair [ARGS...]: runs the script for CASE; sets OUT (stdout+stderr), RC.
run_repair() {
  OUT="$(env MOCK_DIR="${CASE}" CLAT_REPAIR_TEST_BIN="${MOCK_BIN}" \
    CLAT_REPAIR_LOG="${CASE}/clat-repair.log" CLAT_REPAIR_STATE_DIR="${CASE}/state" \
    CLAT_REPAIR_REQUIRE_ROOT="${REQUIRE_ROOT:-0}" \
    "${BASH32}" "${REPAIR}" "$@" 2>&1)"
  RC=$?
}

calls() { cat "${CASE}/networksetup.log" 2>/dev/null | tr '\n' ' ' | sed 's/ $//'; }
logged() { cat "${CASE}/clat-repair.log" 2>/dev/null; }

# --- 1. Healthy ----------------------------------------------------------------
new_case healthy "${NWI_CLAT}" "ok" "ok"
run_repair
assert_eq "0" "${RC}" "healthy: exit 0"
assert_eq "" "$(calls)" "healthy: network service untouched"
assert_eq "" "$(logged)" "healthy: nothing logged"

# --- 2. Broken CLAT is repaired --------------------------------------------------
new_case broken "${NWI_CLAT}" "enoent" "ok"
touch "${CASE}/repair_works"
run_repair
assert_eq "0" "${RC}" "broken: exit 0 after a successful repair"
assert_eq "Realtek LAN|off Realtek LAN|on" "$(calls)" "broken: en7's service is turned off, then on"
assert_contains "$(logged)" "restarting network service 'Realtek LAN' (en7)" "broken: the repair is logged"
assert_contains "$(logged)" "IPv4 works again" "broken: the recovery is logged"
assert_eq "4 8.8.8.8 443 enoent" "$(head -n 1 "${CASE}/nc.log")" "broken: IPv4 probe goes to 8.8.8.8:443"
assert_contains "$(cat "${CASE}/nc.log")" "6 2001:4860:4860::8888 443 ok" "broken: IPv6 probe goes to 2001:4860:4860::8888:443"
assert_eq "10" "$(head -n 1 "${CASE}/sleep.log")" "broken: confirms after 10 s"

# --- 3. Transient ENOENT -----------------------------------------------------------
new_case transient "${NWI_CLAT}" "enoent\nok" "ok"
run_repair
assert_eq "0" "${RC}" "transient: exit 0"
assert_eq "" "$(calls)" "transient: network service untouched"

# --- 4. No CLAT46 on the primary interface ---------------------------------------
new_case wifi "${NWI_WIFI}" "enoent" "ok"
run_repair
assert_eq "0" "${RC}" "no CLAT: exit 0"
assert_eq "" "$(calls)" "no CLAT: network service untouched"
assert_eq "" "$(cat "${CASE}/nc.log" 2>/dev/null)" "no CLAT: no probes at all"

# --- 5. IPv6 down as well -----------------------------------------------------------
new_case ipv6down "${NWI_CLAT}" "enoent" "timeout"
run_repair
run_repair
assert_eq "" "$(calls)" "IPv6 down: network service untouched"
assert_contains "$(logged)" "IPv6 is down too" "IPv6 down: explained in the log"
assert_eq "1" "$(grep -c 'IPv6 is down too' "${CASE}/clat-repair.log")" "IPv6 down: warned once, not every run"

# --- 6. IPv4 failing for another reason ----------------------------------------------
new_case timeout "${NWI_CLAT}" "timeout" "ok"
run_repair
assert_eq "" "$(calls)" "IPv4 timeout: network service untouched"
assert_eq "" "$(cat "${CASE}/sleep.log" 2>/dev/null)" "IPv4 timeout: not the CLAT failure, no confirmation wait"

# --- 7. Cooldown, doubled per failed repair --------------------------------------------
new_case cooldown "${NWI_CLAT}" "enoent" "ok"
echo "$(( $(date +%s) - 60 ))" > "${CASE}/state/last_repair"
run_repair
run_repair
assert_eq "" "$(calls)" "cooldown: no repair 60 s after the last one"
assert_eq "1" "$(grep -c 'cooldown' "${CASE}/clat-repair.log")" "cooldown: logged once, not every run"

new_case backoff "${NWI_CLAT}" "enoent" "ok"
echo "$(( $(date +%s) - 1500 ))" > "${CASE}/state/last_repair"
echo 2 > "${CASE}/state/failures"
run_repair
assert_eq "" "$(calls)" "backoff: 2 failed repairs -> 40 min cooldown, 25 min is too soon"

new_case backoff_over "${NWI_CLAT}" "enoent" "ok"
touch "${CASE}/repair_works"
echo "$(( $(date +%s) - 1500 ))" > "${CASE}/state/last_repair"
run_repair
assert_eq "Realtek LAN|off Realtek LAN|on" "$(calls)" "cooldown over: 25 min after a successful repair it repairs again"
assert_eq "0" "$(cat "${CASE}/state/failures" 2>/dev/null || echo 0)" "a successful repair resets the failure count"

# --- 8. --dry-run --------------------------------------------------------------------
new_case dryrun "${NWI_CLAT}" "enoent" "ok"
REQUIRE_ROOT=1 run_repair --dry-run
assert_eq "0" "${RC}" "dry-run: exit 0 without root"
assert_contains "${OUT}" "would restart network service 'Realtek LAN' (en7)" "dry-run: reports the decision"
assert_eq "" "$(calls)" "dry-run: network service untouched"
assert_eq "" "$(logged)" "dry-run: writes no log"

new_case dryrun_ok "${NWI_CLAT}" "ok" "ok"
REQUIRE_ROOT=1 run_repair --dry-run
assert_contains "${OUT}" "IPv4 via CLAT46 on en7 works" "dry-run: reports a healthy CLAT"

REQUIRE_ROOT=1 run_repair --help
assert_contains "${OUT}" "clat_repair.sh --dry-run" "--help: shows the usage"

# --- 9. Repair that does not help ------------------------------------------------------
new_case nohelp "${NWI_CLAT}" "enoent" "ok"
run_repair
assert_eq "1" "${RC}" "no help: exit 1"
assert_eq "Realtek LAN|off Realtek LAN|on" "$(calls)" "no help: service toggled and left enabled"
assert_contains "$(logged)" "IPv4 still broken" "no help: logged as an error"
assert_eq "1" "$(cat "${CASE}/state/failures" 2>/dev/null)" "no help: failure counted for the backoff"

# --- 10. Killed while the service is off ------------------------------------------------
new_case killed "${NWI_CLAT}" "enoent" "ok"
echo 2 > "${CASE}/kill_at_sleep"   # sleep 1: confirmation; sleep 2: service off
run_repair
assert_eq "Realtek LAN|off Realtek LAN|on" "$(calls)" "killed: the exit trap turns the service back on"
assert_contains "$(logged)" "re-enabled" "killed: logged"

# --- 11. Root required -----------------------------------------------------------------
new_case noroot "${NWI_CLAT}" "enoent" "ok"
REQUIRE_ROOT=1 run_repair
assert_eq "1" "${RC}" "non-root: exit 1"
assert_contains "${OUT}" "must run as root" "non-root: explains"
assert_eq "" "$(calls)" "non-root: network service untouched"

# --- 12. No service for the interface ------------------------------------------------------
new_case noservice "${NWI_CLAT//en7/en9}" "enoent" "ok"
run_repair
assert_eq "1" "${RC}" "no service: exit 1"
assert_contains "$(logged)" "no network service for en9" "no service: logged"
assert_eq "" "$(calls)" "no service: nothing touched"

# --- 13. Lock held by another run ----------------------------------------------------------
new_case locked "${NWI_CLAT}" "enoent" "ok"
mkdir "${CASE}/state/lock"
run_repair
assert_eq "0" "${RC}" "locked: exit 0"
assert_eq "" "$(cat "${CASE}/nc.log" 2>/dev/null)" "locked: does not even probe"

# --- 14. Installer --------------------------------------------------------------------
PREFIX="${TEST_ROOT}/prefix"
HELPER="/Library/PrivilegedHelperTools/com.marcelvaldez.clat-repair.sh"
PLIST="/Library/LaunchDaemons/com.marcelvaldez.clat-repair.plist"
out="$(bash "${INSTALLER}" --prefix "${PREFIX}" --no-launchctl 2>&1)"; rc=$?
assert_eq "0" "${rc}" "installer: exit 0 (${out})"
assert_eq "yes" "$([[ -f "${PREFIX}${HELPER}" && ! -L "${PREFIX}${HELPER}" && -x "${PREFIX}${HELPER}" ]] && echo yes || echo no)" \
  "installer: the script is copied (not symlinked) and executable"
assert_eq "same" "$(cmp -s "${REPAIR}" "${PREFIX}${HELPER}" && echo same || echo different)" "installer: copy matches scripts/clat_repair.sh"
assert_eq "yes" "$([[ -f "${PREFIX}${PLIST}" && ! -L "${PREFIX}${PLIST}" ]] && echo yes || echo no)" "installer: the plist is copied (not symlinked)"
assert_eq "OK" "$(plutil -lint "${PREFIX}${PLIST}" 2>&1 | awk '{print $NF}')" "installer: the plist is valid"
assert_eq "/bin/bash ${HELPER}" \
  "$(plutil -extract ProgramArguments json -o - "${PREFIX}${PLIST}" | python3 -c 'import json,sys; print(" ".join(json.load(sys.stdin)))')" \
  "plist: runs the installed copy with /bin/bash"
assert_eq "com.marcelvaldez.clat-repair" "$(plutil -extract Label raw -o - "${PREFIX}${PLIST}")" "plist: label"
assert_eq "60" "$(plutil -extract StartInterval raw -o - "${PREFIX}${PLIST}")" "plist: runs every 60 s"
assert_eq "true" "$(plutil -extract RunAtLoad raw -o - "${PREFIX}${PLIST}")" "plist: runs at load"
assert_eq "same" "$(cmp -s "${PLIST_SRC}" "${PREFIX}${PLIST}" && echo same || echo different)" "installer: copy matches the tracked plist"
out="$(bash "${INSTALLER}" --uninstall --prefix "${PREFIX}" --no-launchctl 2>&1)"; rc=$?
assert_eq "0" "${rc}" "uninstall: exit 0 (${out})"
assert_eq "gone" "$([[ ! -e "${PREFIX}${HELPER}" && ! -e "${PREFIX}${PLIST}" ]] && echo gone || echo present)" "uninstall: removes both"
out="$(bash "${INSTALLER}" --no-launchctl 2>&1)"; rc=$?
assert_eq "1" "${rc}" "installer: refuses to install into / without root"

echo "test_clat_repair: ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
[[ "${FAIL_COUNT}" -eq 0 ]]
