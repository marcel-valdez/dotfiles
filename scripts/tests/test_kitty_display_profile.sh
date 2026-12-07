#!/usr/bin/env bash
# ==============================================================================
# Regression tests: per-display kitty overrides (display_profile.py + watcher)
# ==============================================================================
# kitty.conf ends with `geninclude display_profile.py`, which includes
# display-profiles/<main display>.conf, and os-macos.conf loads
# display_profile_watcher.py, which re-syncs after a monitor change. Checks:
#   1. Hermetic unit tests for display_profile.py (python3, no kitty, no macOS
#      display queries: the main display name comes from the environment):
#      - profile lookup: exact name, any letter case, missing, '/' in names
#      - geninclude output and the recorded active profile, with and without
#        a matching profile, and when the displays are unknown
#      - --sync reloads (SIGUSR1) only when the recorded profile differs, not
#        when displays are unknown or kitty is gone
#      - state files of dead kitty processes are pruned
#   2. Hermetic unit tests for display_profile_watcher.py (stubbed Popen):
#      - syncs on the first focus and when the arrangement file changes only
#      - ignores focus loss; falls back to a 60 s interval without the file
#   3. Real kitty integration tests (when the kitty binary is available):
#      - kitty's own config loader applies the profile over local settings
#      - `kitty +launch display_profile.py --sync PID` signals a live process
#
# Usage:
#   bash ~/scripts/tests/test_kitty_display_profile.sh
#   KITTY_CONF_DIR=/path/to/kitty/config KITTY=/path/to/kitty \
#     bash ~/scripts/tests/test_kitty_display_profile.sh
# ==============================================================================

set -uo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
HOME_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
KITTY_CONF_DIR="${KITTY_CONF_DIR:-${HOME_ROOT}/.config/kitty}"
PROFILE_PY="${KITTY_CONF_DIR}/display_profile.py"
WATCHER_PY="${KITTY_CONF_DIR}/display_profile_watcher.py"

if [[ -z "${KITTY:-}" ]]; then
  if [[ -x "/Applications/kitty.app/Contents/MacOS/kitty" ]]; then
    KITTY="/Applications/kitty.app/Contents/MacOS/kitty"
  elif command -v kitty >/dev/null 2>&1; then
    KITTY="$(command -v kitty)"
  else
    KITTY=""
  fi
fi

PASS_COUNT=0
FAIL_COUNT=0

TMP_BASE="${TMPDIR:-/tmp}"
TEST_ROOT="$(mktemp -d "${TMP_BASE%/}/test_kitty_display_profile_XXXXXX")"
DUMMY_PID=""
cleanup() {
  [[ -n "${DUMMY_PID}" ]] && kill "${DUMMY_PID}" 2>/dev/null
  rm -rf "${TEST_ROOT}" 2>/dev/null || true
}
trap cleanup EXIT

assert_eq() {
  local expected="$1"
  local actual="$2"
  local msg="$3"
  if [[ "${expected}" == "${actual}" ]]; then
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "FAIL: ${msg} (expected='${expected}', actual='${actual}')" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

# Every test below uses its own profile and state directories.
export KITTY_DISPLAY_PROFILE_DIR="${TEST_ROOT}/profiles"
export KITTY_DISPLAY_PROFILE_STATE="${TEST_ROOT}/state"
mkdir -p "${KITTY_DISPLAY_PROFILE_DIR}"
printf 'text_composition_strategy 1.0 0\n' \
  > "${KITTY_DISPLAY_PROFILE_DIR}/CR340HDM.conf"

echo "[1/3] Hermetic unit tests for ${PROFILE_PY}"
unit_rc=0
unit_out="$(python3 - "${PROFILE_PY}" <<'PY'
import contextlib
import importlib.util
import io
import os
import pathlib
import sys

spec = importlib.util.spec_from_file_location("display_profile", sys.argv[1])
dp = importlib.util.module_from_spec(spec)
spec.loader.exec_module(dp)

failures = []


def check(cond, msg):
    if not cond:
        failures.append(msg)


profiles = pathlib.Path(os.environ["KITTY_DISPLAY_PROFILE_DIR"])
cr = profiles / "CR340HDM.conf"
live_pid = os.getpid()


def gen(name, pid):
    os.environ["KITTY_DISPLAY_PROFILE_NAME"] = name
    return dp.geninclude_output(pid)


# Profile lookup.
check(dp.find_profile("CR340HDM") == cr, "exact name")
check(dp.find_profile("cr340hdm") == cr, "any letter case")
check(dp.find_profile("P40wd-40") is None, "missing profile")
check(dp.find_profile("") is None and dp.find_profile(None) is None, "no name")
(profiles / "A_B.conf").write_text("x\n")
check(dp.find_profile("A/B") == profiles / "A_B.conf", "'/' maps to '_'")

# geninclude output and the recorded active profile.
out = gen("CR340HDM", live_pid)
check(out.splitlines()[0].startswith("# display_profile.py: main display 'CR340HDM' ->"),
      f"profile header: {out!r}")
check("text_composition_strategy 1.0 0" in out, "profile body included")
check(dp.read_active(live_pid) == str(cr), "active profile recorded")
out = gen("P40wd-40", live_pid)
check(out.strip() == "# display_profile.py: main display 'P40wd-40': no profile",
      f"no-profile output: {out!r}")
check(dp.read_active(live_pid) == "", "no-profile recorded as ''")
out = gen("", live_pid)
check("main display None: no profile" in out, f"unknown displays: {out!r}")

# --sync decisions (reload stubbed).
reloads = []
dp._send_reload = reloads.append
gen("P40wd-40", live_pid)
os.environ["KITTY_DISPLAY_PROFILE_NAME"] = "P40wd-40"
msg = dp.sync(live_pid, delay=0)
check(reloads == [] and "already using" in msg, f"same profile: {msg}")
os.environ["KITTY_DISPLAY_PROFILE_NAME"] = "CR340HDM"
msg = dp.sync(live_pid, delay=0)
check(reloads == [live_pid] and "reloaded" in msg, f"profile changed: {msg}")
os.environ["KITTY_DISPLAY_PROFILE_NAME"] = ""
msg = dp.sync(live_pid, delay=0)
check(reloads == [live_pid] and "unknown" in msg, f"unknown displays: {msg}")
os.environ["KITTY_DISPLAY_PROFILE_NAME"] = "CR340HDM"
dp._state_file(live_pid).unlink()
msg = dp.sync(live_pid, delay=0)
check(reloads == [live_pid, live_pid], f"missing state reloads: {msg}")
dead_pid = 2 ** 22 + 12345
while dp._pid_alive(dead_pid):
    dead_pid += 1
msg = dp.sync(dead_pid, delay=0)
check(len(reloads) == 2 and "not running" in msg, f"dead kitty: {msg}")

# Pruning: dead kitty state goes, live kitty state stays.
dp._state_file(dead_pid).write_text("x\n")
gen("CR340HDM", live_pid)
check(not dp._state_file(dead_pid).exists(), "dead kitty state pruned")
check(dp._state_file(live_pid).exists(), "live kitty state kept")

# CLI argument errors, and a broken profile directory never raises.
with contextlib.redirect_stderr(io.StringIO()):
    check(dp.main(["--sync", "nope"]) == 2, "bad --sync PID is a usage error")
os.environ["KITTY_DISPLAY_PROFILE_DIR"] = str(cr)  # a file, not a directory
check("no profile" in gen("CR340HDM", live_pid), "unreadable profile dir")

print("UNIT_OK" if not failures else "UNIT_FAIL: " + "; ".join(failures))
PY
)" || unit_rc=$?
assert_eq "0" "${unit_rc}" "display_profile.py unit tests exited cleanly"
assert_eq "UNIT_OK" "${unit_out}" "display_profile.py unit assertions pass"

echo "[2/3] Hermetic unit tests for ${WATCHER_PY}"
watch_rc=0
watch_out="$(python3 - "${WATCHER_PY}" "${TEST_ROOT}" <<'PY'
import importlib.util
import os
import sys

spec = importlib.util.spec_from_file_location("display_profile_watcher", sys.argv[1])
w = importlib.util.module_from_spec(spec)
spec.loader.exec_module(w)
root = sys.argv[2]

failures = []


def check(cond, msg):
    if not cond:
        failures.append(msg)


calls = []
w.subprocess.Popen = lambda argv, **_kw: calls.append(argv)
plist = os.path.join(root, "com.apple.windowserver.displays.TEST.plist")
open(plist, "w").close()
os.utime(plist, (1000, 1000))
w.ARRANGEMENT_GLOB = os.path.join(root, "com.apple.windowserver.displays.*.plist")

w.on_focus_change(None, None, {"focused": False})
check(calls == [], "focus loss ignored")
w.on_focus_change(None, None, {"focused": True})
check(len(calls) == 1, "first focus syncs")
check(calls and calls[0][1:3] == ["+launch", w.PROFILE_SCRIPT]
      and calls[0][3:] == ["--sync", str(os.getpid())],
      f"sync command: {calls[:1]}")
check(w.PROFILE_SCRIPT == os.path.join(os.path.dirname(os.path.abspath(sys.argv[1])),
                                       "display_profile.py"),
      f"profile script next to the watcher: {w.PROFILE_SCRIPT}")
w.on_focus_change(None, None, {"focused": True})
check(len(calls) == 1, "unchanged display setup: no sync")
os.utime(plist, (2000, 2000))
w.on_focus_change(None, None, {"focused": True})
check(len(calls) == 2, "arrangement file changed: sync")

# No arrangement file: at most one check per FALLBACK_INTERVAL_S.
w.ARRANGEMENT_GLOB = os.path.join(root, "missing-*.plist")
w._last_check = float("-inf")
check(w._display_setup_may_have_changed(100.0), "fallback: first check")
check(not w._display_setup_may_have_changed(100.0 + w.FALLBACK_INTERVAL_S - 1),
      "fallback: throttled")
check(w._display_setup_may_have_changed(100.0 + w.FALLBACK_INTERVAL_S),
      "fallback: due again")


def boom(*_a, **_kw):
    raise OSError("no kitty")


w.subprocess.Popen = boom
w._last_check = float("-inf")
try:
    w.on_focus_change(None, None, {"focused": True})
except OSError:
    failures.append("Popen errors must be swallowed")

print("WATCH_OK" if not failures else "WATCH_FAIL: " + "; ".join(failures))
PY
)" || watch_rc=$?
assert_eq "0" "${watch_rc}" "watcher unit tests exited cleanly"
assert_eq "WATCH_OK" "${watch_out}" "watcher unit assertions pass"

if [[ -n "${KITTY}" ]]; then
  echo "[3/3] Real kitty integration tests (${KITTY})"
  conf_dir="${TEST_ROOT}/conf"
  mkdir -p "${conf_dir}"
  printf 'text_composition_strategy 1.7 45\ngeninclude %s\n' "${PROFILE_PY}" \
    > "${conf_dir}/kitty.conf"
  load_strategy() {
    KITTY_DISPLAY_PROFILE_NAME="$1" "${KITTY}" +runpy "
from kitty.config import load_config
print(load_config('${conf_dir}/kitty.conf').text_composition_strategy)" 2>&1 | tail -1
  }
  assert_eq "1.0 0" "$(load_strategy CR340HDM)" "kitty loader: profile wins"
  assert_eq "1.7 45" "$(load_strategy P40wd-40)" "kitty loader: no profile"
  assert_eq "1.7 45" "$(load_strategy '')" "kitty loader: displays unknown"

  # --sync end to end: a stand-in "kitty" records the reload signal.
  marker="${TEST_ROOT}/usr1"
  python3 -c '
import signal, sys, time
signal.signal(signal.SIGUSR1, lambda *_: (open(sys.argv[1], "w").write("usr1"), sys.exit(0)))
time.sleep(30)' "${marker}" &
  DUMMY_PID=$!
  sleep 0.5
  printf '\n' > "${KITTY_DISPLAY_PROFILE_STATE}/active_${DUMMY_PID}"
  sync_out="$(KITTY_DISPLAY_PROFILE_NAME=P40wd-40 "${KITTY}" +launch \
    "${PROFILE_PY}" --sync "${DUMMY_PID}" --delay 0 2>&1)"
  assert_eq "kitty ${DUMMY_PID}: already using the profile for 'P40wd-40'" \
    "${sync_out}" "--sync leaves a matching profile alone"
  KITTY_DISPLAY_PROFILE_NAME=CR340HDM "${KITTY}" +launch \
    "${PROFILE_PY}" --sync "${DUMMY_PID}" --delay 0 >/dev/null 2>&1
  for _ in 1 2 3 4 5 6 7 8 9 10; do [[ -f "${marker}" ]] && break; sleep 0.2; done
  assert_eq "usr1" "$(cat "${marker}" 2>/dev/null)" "--sync sends SIGUSR1 on change"
else
  echo "[3/3] SKIP: kitty binary not found"
fi

echo
echo "Summary: ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
[[ "${FAIL_COUNT}" -eq 0 ]]
