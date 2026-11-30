#!/usr/bin/env bash
# ==============================================================================
# Nested-Tmux E2E Test Suite for tmux-notify v2 (tmux 3.8+ & <3.8 popup mode)
# ==============================================================================
# Exercises:
#   1. Unfocused floating pane above zoomed tiled pane + single-pane reuse
#   2. Cross-window follow preserving zoom + zero-subprocess hook guard when closed
#   3. Prefix + n toggle (focus / hide / history-when-empty), Enter -> pane jump,
#      --history floating pane, and archive-all auto-close
#   4. Zero-cost status daemon badge format + missing-venv legacy fallback
#   5. No-tmux-server SQLite ingest persistence + --popup-mode any-key dismiss
#   6. tmux <3.8 (e.g. 3.7b, the gMac's tmux before Homebrew's 3.8):
#      display-popup viewer reuse via SIGUSR1, Prefix + n reopen, archive-all
#      close, and history popup when empty
#
# Scenarios 1-3 run on tmux 3.8+ (floating panes) and scenario 6 on older tmux,
# so each run covers one set; point TMUX_BIN at the other tmux for the rest.
#
# Usage:
#   bash scripts/tests/test_tmux_notify_v2.sh
#   TMUX_BIN=/path/to/tmux-3.7b bash scripts/tests/test_tmux_notify_v2.sh
# ==============================================================================

set -uo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMUX_BIN="${TMUX_BIN:-tmux}"
TMUX_CONF="${TMUX_CONF:-${REPO_ROOT}/.tmux.conf}"
REAL_HOME="${HOME}"
REAL_VENV="${TMUX_NOTIFY_VENV:-${REAL_HOME}/.local/share/tmux-notify/venv}"
PASS_COUNT=0
FAIL_COUNT=0
unset TMUX TMUX_PANE

# macOS's per-user $TMPDIR (/var/folders/.../T/) is long enough to push the
# nested tmux socket paths below past the 104-byte sun_path limit; use /tmp.
if [[ "$(uname -s)" == "Darwin" ]]; then
  TEST_ROOT="$(mktemp -d "/tmp/test_tmux_notify_v2_XXXXXX")"
else
  TEST_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/test_tmux_notify_v2_XXXXXX")"
fi
declare -a ACTIVE_SOCKS=()

cleanup_suite() {
  local s
  for s in "${ACTIVE_SOCKS[@]}"; do
    "${TMUX_BIN}" -S "${s}" kill-server 2>/dev/null || true
  done
  rm -rf "${TEST_ROOT}" 2>/dev/null || true
}
trap cleanup_suite EXIT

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

assert_true() {
  local msg="$1"
  shift
  if "$@"; then
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "FAIL: ${msg}" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

# Same version regex as the ~/.tmux.conf 3.8+ %if guard and
# tmux_ctl.is_floating_supported().
tmux_supports_floating() {
  local version re
  version="$("${TMUX_BIN}" -V 2>/dev/null)"
  version="${version#tmux }"
  re='^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master)'
  [[ "${version}" =~ ${re} ]]
}

make_fake_home() {
  local case_dir="$1"
  local fake_home="${case_dir}/home"
  mkdir -p "${fake_home}/bin" "${fake_home}/scripts" "${case_dir}/runtime"
  ln -sf "${REPO_ROOT}/bin/tmux-notify" "${fake_home}/bin/tmux-notify"
  ln -sf "${REPO_ROOT}/scripts/tmux-simple-notification" "${fake_home}/scripts/tmux-simple-notification"
  if [[ -x "${REAL_HOME}/bin/fzf" ]]; then
    ln -sf "${REAL_HOME}/bin/fzf" "${fake_home}/bin/fzf"
  fi
  echo "${fake_home}"
}

run_pty_scenario() {
  local name="$1"
  local script_body="$2"
  local case_dir fake_home sock py_script output parsed item_name expected actual rc parse_rc
  case_dir="$(mktemp -d "${TEST_ROOT}/${name}_XXXXXX")"
  fake_home="$(make_fake_home "${case_dir}")"
  sock="${case_dir}/tmux.sock"
  ACTIVE_SOCKS+=("${sock}")
  py_script="${case_dir}/driver.py"

  cat > "${py_script}" <<PYEOF
import fcntl
import json
import os
import pty
import re
import select
import sqlite3
import struct
import subprocess
import sys
import termios
import time

TMUX_BIN = sys.argv[1]
TMUX_CONF = sys.argv[2]
FAKE_HOME = sys.argv[3]
SOCK = sys.argv[4]
CASE_DIR = sys.argv[5]
REAL_VENV = sys.argv[6]

DB_PATH = os.path.join(CASE_DIR, "notifications.db")
CFG_PATH = os.path.join(CASE_DIR, "config.toml")
RT_DIR = os.path.join(CASE_DIR, "runtime")
NOTIFY_BIN = os.path.join(FAKE_HOME, "bin", "tmux-notify")

base_env = os.environ.copy()
base_env.pop("TMUX", None)
base_env.pop("TMUX_PANE", None)
base_env["HOME"] = FAKE_HOME
base_env["TERM"] = "xterm-256color"
base_env["TMUX_NOTIFY_VENV"] = REAL_VENV
base_env["TMUX_NOTIFY_DB"] = DB_PATH
base_env["TMUX_NOTIFY_CONFIG"] = CFG_PATH
base_env["TMUX_NOTIFY_RUNTIME_DIR"] = RT_DIR
base_env["PATH"] = f"{os.path.join(FAKE_HOME, 'bin')}:{base_env.get('PATH', '')}"


def tmux(*args):
    return subprocess.run(
        [TMUX_BIN, "-S", SOCK, *args],
        capture_output=True,
        text=True,
        env=base_env,
    )


def notify(*args):
    t0 = time.monotonic()
    res = subprocess.run(
        [NOTIFY_BIN, *args],
        capture_output=True,
        text=True,
        env=notify_env,
    )
    return res, time.monotonic() - t0


def wait_until(pred, timeout=5.0, interval=0.05):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        val = pred()
        if val:
            return val
        time.sleep(interval)
    return pred()


def list_all_panes():
    r = tmux(
        "list-panes",
        "-a",
        "-F",
        "#{pane_id}\\t#{window_id}\\t#{pane_active}\\t#{pane_floating_flag}\\t#{window_zoomed_flag}\\t#{@notify_viewer}\\t#{pane_title}",
    )
    rows = []
    for ln in r.stdout.splitlines():
        if not ln.strip():
            continue
        parts = ln.split("\\t")
        if len(parts) < 7:
            continue
        rows.append({
            "pane_id": parts[0],
            "window_id": parts[1],
            "pane_active": parts[2],
            "floating": parts[3],
            "zoomed": parts[4],
            "notify_viewer": parts[5],
            "title": parts[6],
        })
    return rows


def viewer_panes(window_id=None):
    return [
        p for p in list_all_panes()
        if p["notify_viewer"] == "1" and (window_id is None or p["window_id"] == window_id)
    ]


def history_panes():
    return [
        p for p in list_all_panes()
        if p["floating"] == "1" and p["title"] == "Notification History"
    ]


def get_opt(opt_name):
    return tmux("show-options", "-gqv", opt_name).stdout.strip()


def active_viewer_pid_count():
    vdir = os.path.join(RT_DIR, "viewers")
    if not os.path.isdir(vdir):
        return 0
    return len([f for f in os.listdir(vdir) if f.isdigit()])


results = []


def check(desc, expected, actual):
    results.append({"name": desc, "expected": str(expected), "actual": str(actual)})


master, slave = pty.openpty()
fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
client = subprocess.Popen(
    [TMUX_BIN, "-S", SOCK, "-f", TMUX_CONF, "new-session", "-s", "v2test"],
    stdin=slave,
    stdout=slave,
    stderr=slave,
    env=base_env,
    close_fds=True,
)
os.close(slave)


def drain(duration=0.12):
    buf = b""
    deadline = time.monotonic() + duration
    while time.monotonic() < deadline:
        if select.select([master], [], [], 0.02)[0]:
            try:
                chunk = os.read(master, 65536)
            except OSError:
                break
            if not chunk:
                break
            buf += chunk
    return buf.decode("utf-8", "replace")


def send_keys(seq: bytes, wait: float = 0.15):
    os.write(master, seq)
    return drain(wait)


try:
    attached = wait_until(lambda: tmux("list-clients", "-F", "#{client_tty}").stdout.strip())
    if not attached:
        print(json.dumps({"error": "tmux client failed to attach"}))
        sys.exit(1)

    server_pid = tmux("display-message", "-p", "#{pid}").stdout.strip()
    notify_env = dict(base_env)
    notify_env["TMUX"] = f"{SOCK},{server_pid},0"

${script_body}

    print(json.dumps({"results": results}))
finally:
    tmux("kill-server")
    try:
        client.terminate()
        client.wait(timeout=2)
    except Exception:
        client.kill()
    try:
        os.close(master)
    except OSError:
        pass
PYEOF

  rc=0
  output="$(python3 "${py_script}" "${TMUX_BIN}" "${TMUX_CONF}" "${fake_home}" "${sock}" "${case_dir}" "${REAL_VENV}")" || rc=$?
  assert_eq "0" "${rc}" "${name}: PTY driver exited 0"
  if [[ -z "${output}" ]]; then
    assert_eq "non-empty JSON" "" "${name}: PTY driver produced output"
    "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
    return
  fi

  parse_rc=0
  parsed="$(python3 -c '
import json, sys
data = json.loads(sys.stdin.read())
if "error" in data:
    err = data["error"]
    print(f"driver error\tok\t{err}")
    sys.exit(0)
for r in data["results"]:
    name, expected, actual = r["name"], r["expected"], r["actual"]
    print(f"{name}\t{expected}\t{actual}")
' <<< "${output}")" || parse_rc=$?
  assert_eq "0" "${parse_rc}" "${name}: JSON parsed cleanly"

  if [[ -n "${parsed}" ]]; then
    while IFS=$'\t' read -r item_name expected actual; do
      assert_eq "${expected}" "${actual}" "${name}: ${item_name}"
    done <<< "${parsed}"
  else
    assert_eq "non-empty results" "" "${name}: produced assertions"
  fi

  "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
}

test_unfocused_floating_pane_above_zoom_and_single_pane_reuse() {
  run_pty_scenario "zoom_and_reuse" '
    p0 = tmux("display-message", "-t", "v2test", "-p", "#{pane_id}").stdout.strip()
    tmux("split-window", "-h", "-t", "v2test")
    tmux("select-pane", "-t", p0)
    tmux("resize-pane", "-Z", "-t", "v2test")
    drain(0.1)

    res1, elapsed1 = notify("--select-pane", p0, "--", "--history", "Body text")
    check("first notify exits 0", 0, res1.returncode)
    check("first notify non-blocking <1s", True, elapsed1 < 1.0)

    vp = wait_until(lambda: viewer_panes() if active_viewer_pid_count() >= 1 else [])
    check("exactly one @notify_viewer pane created", 1, len(vp))
    if vp:
        check("viewer pane is floating", "1", vp[0]["floating"])
        check("viewer pane is unfocused", "0", vp[0]["pane_active"])
    active_p0 = [p for p in list_all_panes() if p["pane_id"] == p0][0]
    check("tiled pane remains active", "1", active_p0["pane_active"])
    check("window remains zoomed", "1", active_p0["zoomed"])
    check("@notify_unread == 1", "1", get_opt("@notify_unread"))
    check("@notify_open == 1", "1", get_opt("@notify_open"))

    if vp:
        rendered1 = wait_until(lambda: "--history" in tmux("capture-pane", "-p", "-t", vp[0]["pane_id"]).stdout)
        check("viewer rendered --history literal title", True, bool(rendered1))

    res2, elapsed2 = notify("Second", "Arrived")
    check("second notify exits 0", 0, res2.returncode)
    check("second notify non-blocking <1s", True, elapsed2 < 1.0)
    unread2 = wait_until(lambda: get_opt("@notify_unread") == "2")
    check("@notify_unread == 2", True, bool(unread2))
    vp_after = viewer_panes()
    check("still only one @notify_viewer pane", 1, len(vp_after))
    if vp_after:
        check("reused exact same viewer pane ID", vp[0]["pane_id"], vp_after[0]["pane_id"])
        rendered2 = wait_until(lambda: "Second" in tmux("capture-pane", "-p", "-t", vp_after[0]["pane_id"]).stdout)
        check("viewer auto-switched to Second on SIGUSR1", True, bool(rendered2))
    active_p0_after = [p for p in list_all_panes() if p["pane_id"] == p0][0]
    check("tiled pane still active and zoomed after 2nd notify", ("1", "1"), (active_p0_after["pane_active"], active_p0_after["zoomed"]))
'
}

test_window_follow_preserves_zoom_and_zero_fork_when_closed() {
  run_pty_scenario "follow_and_hooks" '
    win1 = tmux("display-message", "-t", "v2test", "-p", "#{window_id}").stdout.strip()
    res, _ = notify("FollowTitle", "Follow body")
    check("notify exits 0", 0, res.returncode)
    vp1 = wait_until(lambda: viewer_panes(win1) if active_viewer_pid_count() >= 1 else [])
    check("viewer opened on window 1", 1, len(vp1))

    win2 = tmux("new-window", "-d", "-P", "-F", "#{window_id}", "-t", "v2test:").stdout.strip()
    tmux("split-window", "-h", "-t", win2)
    tmux("resize-pane", "-Z", "-t", win2)
    drain(0.1)

    tmux("select-window", "-t", win2)
    vp2 = wait_until(lambda: viewer_panes(win2) if not viewer_panes(win1) else [])
    check("viewer followed onto window 2", 1, len(vp2))
    check("old window 1 has 0 @notify_viewer panes", 0, len(viewer_panes(win1)))
    if vp2:
        check("followed viewer on window 2 is unfocused", "0", vp2[0]["pane_active"])
        check("followed viewer on window 2 is floating", "1", vp2[0]["floating"])
    win2_zoomed = tmux("display-message", "-t", win2, "-p", "#{window_zoomed_flag}").stdout.strip()
    check("window 2 remains zoomed after follow", "1", win2_zoomed)

    # Prefix + n focuses viewer, then Prefix + n hides viewer
    send_keys(b"\x01n")
    focused = wait_until(lambda: any(p["pane_active"] == "1" for p in viewer_panes(win2)))
    check("Prefix + n focuses viewer pane", True, bool(focused))

    send_keys(b"\x01n")
    hidden = wait_until(lambda: get_opt("@notify_open") == "0" and len(viewer_panes()) == 0)
    check("second Prefix + n hides viewer and clears @notify_open", True, bool(hidden))
    check("0 @notify_viewer panes remain", 0, len(viewer_panes()))

    expected_guard = "if-shell -F \"#{&&:#{@notify_open},#{&&:#{!:#{m:_*,#{session_name}}},#{!=:#{@hidden},1}}}\""
    hook_out = tmux("show-hooks", "-g", "after-select-window").stdout
    check("after-select-window hook guards run-shell with @notify_open and hidden filter", True, expected_guard in hook_out and "run-shell" in hook_out)
    sess_hook_out = tmux("show-hooks", "-g", "client-session-changed").stdout
    check("client-session-changed hook guards run-shell with @notify_open and hidden filter", True, expected_guard in sess_hook_out and "run-shell" in sess_hook_out)

    tmux("select-window", "-t", win1)
    drain(0.35)
    check("switching to win1 while closed spawns 0 viewers", 0, len(viewer_panes()))
    check("@notify_open stays 0", "0", get_opt("@notify_open"))
'
}

test_prefix_n_toggle_and_enter_select_pane_and_history_pane() {
  run_pty_scenario "toggle_jump_history" '
    p0 = tmux("display-message", "-t", "v2test", "-p", "#{pane_id}").stdout.strip()
    p1 = tmux("split-window", "-h", "-P", "-F", "#{pane_id}", "-t", "v2test").stdout.strip()
    tmux("select-pane", "-t", p1)
    drain(0.1)

    res, _ = notify("--select-pane", p0, "JumpTarget", "Press enter to focus p0")
    check("notify exits 0", 0, res.returncode)
    vp = wait_until(lambda: viewer_panes() if active_viewer_pid_count() >= 1 else [])
    check("viewer opened", 1, len(vp))

    # Hide viewer first so unread notification is hidden
    send_keys(b"\x01n")
    wait_until(lambda: any(p["pane_active"] == "1" for p in viewer_panes()))
    send_keys(b"\x01n")
    wait_until(lambda: get_opt("@notify_open") == "0" and len(viewer_panes()) == 0)

    # Prefix + n with unread notifications hidden opens viewer focused
    send_keys(b"\x01n")
    vp_focus = wait_until(lambda: viewer_panes() if active_viewer_pid_count() >= 1 else [])
    check("Prefix + n opens viewer", 1, len(vp_focus))
    if vp_focus:
        check("Prefix + n opens viewer focused", "1", vp_focus[0]["pane_active"])
        rendered = wait_until(lambda: "JumpTarget" in tmux("capture-pane", "-p", "-t", vp_focus[0]["pane_id"]).stdout)
        check("viewer renders JumpTarget before Enter", True, bool(rendered))

    # Press Enter -> jumps focus to originating pane p0
    send_keys(b"\r")
    jumped = wait_until(lambda: tmux("display-message", "-t", "v2test", "-p", "#{pane_id}").stdout.strip() == p0)
    check("Enter jumps focus to originating pane p0", True, bool(jumped))

    # --history opens separate floating pane ("Notification History")
    hres, _ = notify("--history")
    check("--history CLI exits 0", 0, hres.returncode)
    hp = wait_until(lambda: history_panes())
    check("--history opens separate Notification History floating pane", 1, len(hp))
    # Close history pane with Ctrl-g
    send_keys(b"\x07")
    closed_hp = wait_until(lambda: len(history_panes()) == 0)
    check("Ctrl-g closes Notification History pane", True, bool(closed_hp))

    # Focus viewer and archive all via Alt+Shift+E -> @notify_unread == 0, @notify_open == 0
    send_keys(b"\x01n")
    wait_until(lambda: any(p["pane_active"] == "1" for p in viewer_panes()))
    send_keys(b"\x1bE")
    emptied = wait_until(lambda: get_opt("@notify_unread") == "0" and get_opt("@notify_open") == "0" and len(viewer_panes()) == 0)
    check("archive all closes viewer and resets badges", True, bool(emptied))

    # Prefix + n when active queue is empty opens history pane instead of empty viewer
    send_keys(b"\x01n")
    hp2 = wait_until(lambda: history_panes())
    check("Prefix + n on empty queue opens Notification History pane", 1, len(hp2))
    check("Prefix + n on empty queue opens 0 viewer panes", 0, len(viewer_panes()))
    send_keys(b"\x07")
    wait_until(lambda: len(history_panes()) == 0)
'
}

test_status_daemon_badge_format_and_missing_venv_fallback() {
  local daemon_script="${REPO_ROOT}/scripts/tmux_status_daemon.sh"
  assert_true "tmux_status_daemon.sh passes bash -n" bash -n "${daemon_script}"
  assert_true "tmux_status_daemon.sh NEW_STATUS embeds @notify_urgent and @notify_unread conditionals" \
    grep -Fq 'NEW_STATUS='\''#{?#{>:#{@notify_urgent},0},' "${daemon_script}"
  assert_true "tmux_status_daemon.sh NEW_STATUS retains @notify_unread fallback conditional" \
    grep -Fq '#{?#{>:#{@notify_unread},0},' "${daemon_script}"

  # Verify tmux evaluates the exact badge snippet extracted from tmux_status_daemon.sh
  local dir sock badge_fmt out0 out3 out_urg_mix out_urg_only
  dir="$(mktemp -d "${TEST_ROOT}/badge_XXXXXX")"
  sock="${dir}/badge.sock"
  ACTIVE_SOCKS+=("${sock}")
  "${TMUX_BIN}" -S "${sock}" -f /dev/null new-session -d -s badge
  badge_fmt="$(python3 -c '
import re, sys
txt = open(sys.argv[1], encoding="utf-8").read()
m = re.search(r"NEW_STATUS='\''([^'\'']+)'\''", txt)
print(m.group(1) if m else "")
' "${daemon_script}")"
  assert_true "extracted non-empty badge format from tmux_status_daemon.sh" \
    test -n "${badge_fmt}"
  out0="$("${TMUX_BIN}" -S "${sock}" display-message -p "${badge_fmt}")"
  assert_eq "" "${out0}" "status badge expands to empty string when @notify_unread and @notify_urgent unset/0"
  "${TMUX_BIN}" -S "${sock}" set-option -g @notify_unread 3
  out3="$("${TMUX_BIN}" -S "${sock}" display-message -p "${badge_fmt}")"
  assert_true "status badge renders 🔔 3 when @notify_unread == 3 and @notify_urgent == 0" \
    grep -Fq "🔔 3" <<< "${out3}"
  assert_true "status badge uses yellow style when @notify_urgent == 0" \
    grep -Fq "bg=yellow" <<< "${out3}"
  "${TMUX_BIN}" -S "${sock}" set-option -g @notify_urgent 1
  out_urg_mix="$("${TMUX_BIN}" -S "${sock}" display-message -p "${badge_fmt}")"
  assert_true "status badge renders 🚨 1 when @notify_urgent == 1 and @notify_unread == 3" \
    grep -Fq "🚨 1" <<< "${out_urg_mix}"
  assert_true "status badge also shows 🔔 3 when unread > urgent" \
    grep -Fq "🔔 3" <<< "${out_urg_mix}"
  assert_true "status badge switches to red style when @notify_urgent > 0" \
    grep -Fq "bg=red" <<< "${out_urg_mix}"
  "${TMUX_BIN}" -S "${sock}" set-option -g @notify_unread 1
  out_urg_only="$("${TMUX_BIN}" -S "${sock}" display-message -p "${badge_fmt}")"
  assert_true "status badge renders 🚨 1 when @notify_urgent == @notify_unread == 1" \
    grep -Fq "🚨 1" <<< "${out_urg_only}"
  assert_eq "${out_urg_only}" "${out_urg_only//🔔/}" \
    "status badge omits redundant 🔔 count when all unread are urgent"
  "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true

  # Missing-venv fallback delegates to legacy script with setup hint on stderr
  local fb_home fb_out fb_err fb_rc=0
  fb_home="$(make_fake_home "${dir}")"
  fb_err="${dir}/fallback.err"
  fb_out="$(HOME="${fb_home}" TMUX_NOTIFY_VENV="/nonexistent/venv_missing" \
    "${fb_home}/bin/tmux-notify" --print-layout --client-size 120x40 "Fallback" "Works" \
    2>"${fb_err}")" || fb_rc=$?
  assert_eq "0" "${fb_rc}" "missing-venv fallback exits 0"
  assert_true "missing-venv fallback outputs legacy inline layout" \
    grep -Fq "30 3 inline" <<< "${fb_out}"
  assert_true "missing-venv fallback outputs body via legacy script" \
    grep -Fq " Works" <<< "${fb_out}"
  assert_true "missing-venv fallback prints setup_tmux_notify_venv.sh hint on stderr" \
    grep -Fq "setup_tmux_notify_venv.sh" "${fb_err}"

  # Missing-venv v2 control flags handling (tested against a stubbed legacy popup)
  local stub_root stub_link stub_log stub_phys flag cmd_out cmd_err cmd_rc stub_dump
  stub_root="${dir}/stub_root"
  stub_link="${dir}/stub_link"
  stub_log="${dir}/stub_invocations.jsonl"
  mkdir -p "${stub_root}/bin" "${stub_root}/scripts"
  cp "${REPO_ROOT}/bin/tmux-notify" "${stub_root}/bin/tmux-notify"
  chmod +x "${stub_root}/bin/tmux-notify"
  cat > "${stub_root}/scripts/tmux-simple-notification" <<'STUBEOF'
#!/usr/bin/env bash
python3 -c '
import json, os, sys
with open(os.environ["STUB_LOG"], "a", encoding="utf-8") as fh:
    fh.write(json.dumps({"exe": sys.argv[1], "args": sys.argv[2:]}) + "\n")
' "$0" "$@"
STUBEOF
  chmod +x "${stub_root}/scripts/tmux-simple-notification"
  ln -s "${stub_root}" "${stub_link}"
  stub_phys="$(cd "${stub_root}" && pwd -P)"

  # 1. --follow and --sync-badge exit 0 silently without invoking tmux-simple-notification
  for flag in --follow --sync-badge; do
    : > "${stub_log}"
    cmd_err="${dir}/err_${flag#--}.txt"
    cmd_rc=0
    cmd_out="$(HOME="${fb_home}" TMUX_NOTIFY_VENV="/nonexistent/venv_missing" STUB_LOG="${stub_log}" \
      "${stub_root}/bin/tmux-notify" "${flag}" 2>"${cmd_err}")" || cmd_rc=$?
    assert_eq "0" "${cmd_rc}" "missing-venv ${flag} exits 0"
    assert_eq "" "${cmd_out}" "missing-venv ${flag} produces empty stdout"
    assert_eq "" "$(cat "${cmd_err}")" "missing-venv ${flag} produces empty stderr"
    assert_eq "" "$(cat "${stub_log}")" "missing-venv ${flag} does not invoke tmux-simple-notification"
  done

  # 2. --toggle and --history emit setup hint to stderr and show setup-required modal
  for flag in --toggle --history; do
    : > "${stub_log}"
    cmd_err="${dir}/err_${flag#--}.txt"
    cmd_rc=0
    HOME="${fb_home}" TMUX_NOTIFY_VENV="/nonexistent/venv_missing" STUB_LOG="${stub_log}" \
      "${stub_root}/bin/tmux-notify" "${flag}" >/dev/null 2>"${cmd_err}" || cmd_rc=$?
    assert_eq "0" "${cmd_rc}" "missing-venv ${flag} exits 0"
    assert_true "missing-venv ${flag} prints setup_tmux_notify_venv.sh hint on stderr" \
      grep -Fq "setup_tmux_notify_venv.sh" "${cmd_err}"
    stub_dump="$(python3 -c '
import json, sys
lines = [json.loads(line) for line in open(sys.argv[1], encoding="utf-8") if line.strip()]
assert len(lines) == 1, f"expected 1 invocation, got {len(lines)}"
args = lines[0]["args"]
assert len(args) == 3 and args[0] == "--", f"unexpected args: {args}"
assert args[1] == "tmux-notify setup required", f"unexpected title: {args[1]}"
assert "setup_tmux_notify_venv.sh" in args[2], f"missing setup script in body: {args[2]}"
assert sys.argv[2] not in " ".join(args), f"raw flag leaked into popup: {args}"
print("OK")
' "${stub_log}" "${flag}" 2>&1)" || stub_dump="FAIL:${stub_dump}"
    assert_eq "OK" "${stub_dump}" "missing-venv ${flag} passes setup-required modal args without raw flag"
  done

  # 3. CLI/TUI-only flags exit 1 with stderr setup hint and do not invoke tmux-simple-notification
  for flag in --viewer --list-history --preview --delete-ids --delete-archived --inline; do
    : > "${stub_log}"
    cmd_err="${dir}/err_${flag#--}.txt"
    cmd_rc=0
    HOME="${fb_home}" TMUX_NOTIFY_VENV="/nonexistent/venv_missing" STUB_LOG="${stub_log}" \
      "${stub_root}/bin/tmux-notify" "${flag}" >/dev/null 2>"${cmd_err}" || cmd_rc=$?
    assert_eq "1" "${cmd_rc}" "missing-venv ${flag} exits 1"
    assert_true "missing-venv ${flag} prints setup_tmux_notify_venv.sh hint on stderr" \
      grep -Fq "setup_tmux_notify_venv.sh" "${cmd_err}"
    assert_eq "" "$(cat "${stub_log}")" "missing-venv ${flag} does not invoke tmux-simple-notification"
  done

  # 4. Normal ingest via symlinked parent dir resolves physical BASE_DIR (pwd -P) and forwards args
  : > "${stub_log}"
  cmd_err="${dir}/err_ingest.txt"
  cmd_rc=0
  HOME="${fb_home}" TMUX_NOTIFY_VENV="/nonexistent/venv_missing" STUB_LOG="${stub_log}" \
    "${stub_link}/bin/tmux-notify" --select-pane %1 --session main -- Build Done >/dev/null 2>"${cmd_err}" || cmd_rc=$?
  assert_eq "0" "${cmd_rc}" "missing-venv normal ingest exits 0"
  assert_true "missing-venv normal ingest prints setup hint on stderr" \
    grep -Fq "setup_tmux_notify_venv.sh" "${cmd_err}"
  stub_dump="$(python3 -c '
import json, sys
lines = [json.loads(line) for line in open(sys.argv[1], encoding="utf-8") if line.strip()]
assert len(lines) == 1, f"expected 1 invocation, got {len(lines)}"
expected_exe = sys.argv[2] + "/scripts/tmux-simple-notification"
actual_exe = lines[0]["exe"]
assert actual_exe == expected_exe, f"expected physical exe {expected_exe}, got {actual_exe}"
expected_args = ["--select-pane", "%1", "--session", "main", "--", "Build", "Done"]
actual_args = lines[0]["args"]
assert actual_args == expected_args, f"unexpected forwarded args: {actual_args}"
print("OK")
' "${stub_log}" "${stub_phys}" 2>&1)" || stub_dump="FAIL:${stub_dump}"
  assert_eq "OK" "${stub_dump}" "missing-venv normal ingest resolves pwd -P and forwards exact args"
}

test_no_tmux_server_ingest_persists_cleanly_and_popup_mode() {
  local dir fake_home empty_tmux db_path cfg_path rt_dir rc=0 row_check
  dir="$(mktemp -d "${TEST_ROOT}/offline_popup_XXXXXX")"
  fake_home="$(make_fake_home "${dir}")"
  empty_tmux="${dir}/empty_tmux"
  mkdir -p "${empty_tmux}"
  db_path="${dir}/notifications.db"
  cfg_path="${dir}/config.toml"
  rt_dir="${dir}/runtime"

  # 1. No tmux server ingest persists cleanly to SQLite and exits 0
  env -u TMUX -u TMUX_PANE \
    HOME="${fake_home}" \
    TMUX_TMPDIR="${empty_tmux}" \
    TMUX_NOTIFY_VENV="${REAL_VENV}" \
    TMUX_NOTIFY_DB="${db_path}" \
    TMUX_NOTIFY_CONFIG="${cfg_path}" \
    TMUX_NOTIFY_RUNTIME_DIR="${rt_dir}" \
    "${fake_home}/bin/tmux-notify" "Offline" "Persisted cleanly" || rc=$?
  assert_eq "0" "${rc}" "no-tmux-server ingest exits 0"

  row_check="$(python3 -c '
import sqlite3, sys
conn = sqlite3.connect(sys.argv[1])
rows = conn.execute("SELECT title, message, is_archived FROM notifications").fetchall()
print(len(rows), rows[0][0], rows[0][1], rows[0][2])
' "${db_path}")"
  assert_eq "1 Offline Persisted cleanly 0" "${row_check}" "offline notification persisted unarchived"

  # 2. Launch --viewer --popup-mode in isolated tmux PTY pane -> unbound key 'x' exits without archiving
  local sock="${dir}/popup.sock"
  ACTIVE_SOCKS+=("${sock}")
  local py_rc=0 py_out=""
  py_out="$(python3 - "${TMUX_BIN}" "${fake_home}" "${sock}" "${dir}" "${REAL_VENV}" <<'PYEOF'
import fcntl
import os
import pty
import select
import shlex
import sqlite3
import struct
import subprocess
import sys
import termios
import time

tmux_bin, fake_home, sock, case_dir, real_venv = sys.argv[1:6]
db_path = os.path.join(case_dir, "notifications.db")
cfg_path = os.path.join(case_dir, "config.toml")
rt_dir = os.path.join(case_dir, "runtime")
exit_file = os.path.join(case_dir, "viewer_exit.txt")
notify_bin = os.path.join(fake_home, "bin", "tmux-notify")

env = os.environ.copy()
env.pop("TMUX", None)
env.pop("TMUX_PANE", None)
env["HOME"] = fake_home
env["TERM"] = "xterm-256color"
env["TMUX_NOTIFY_VENV"] = real_venv
env["TMUX_NOTIFY_DB"] = db_path
env["TMUX_NOTIFY_CONFIG"] = cfg_path
env["TMUX_NOTIFY_RUNTIME_DIR"] = rt_dir

def tmux(*args):
    return subprocess.run([tmux_bin, "-S", sock, *args], capture_output=True, text=True, env=env)

launch_cmd = (
    f"{shlex.quote(notify_bin)} --viewer --popup-mode; "
    f"printf '%s' $? > {shlex.quote(exit_file)}.tmp && "
    f"mv {shlex.quote(exit_file)}.tmp {shlex.quote(exit_file)}; sleep 2"
)

master, slave = pty.openpty()
fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
client = subprocess.Popen(
    [tmux_bin, "-S", sock, "-f", "/dev/null", "new-session", "-s", "poptest", launch_cmd],
    stdin=slave,
    stdout=slave,
    stderr=slave,
    env=env,
    close_fds=True,
)
os.close(slave)

def wait_until(pred, timeout=5.0):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if select.select([master], [], [], 0.02)[0]:
            try:
                os.read(master, 65536)
            except OSError:
                pass
        val = pred()
        if val:
            return val
        time.sleep(0.05)
    return pred()

try:
    vdir = os.path.join(rt_dir, "viewers")
    mounted = wait_until(
        lambda: (
            os.path.isdir(vdir)
            and any(f.isdigit() for f in os.listdir(vdir))
            and "Offline" in tmux("capture-pane", "-p", "-t", "poptest").stdout
        )
    )
    if not mounted:
        print("FAIL_MOUNT")
        sys.exit(1)

    os.write(master, b"x")
    exited = wait_until(lambda: os.path.exists(exit_file))
    if not exited:
        print("FAIL_EXIT")
        sys.exit(1)

    rc_val = open(exit_file, encoding="utf-8").read().strip()
    conn = sqlite3.connect(db_path)
    is_arch = conn.execute("SELECT is_archived FROM notifications WHERE title = 'Offline'").fetchone()[0]
    print(f"{rc_val} {is_arch}")
finally:
    tmux("kill-server")
    try:
        client.terminate()
        client.wait(timeout=2)
    except Exception:
        client.kill()
    try:
        os.close(master)
    except OSError:
        pass
PYEOF
)" || py_rc=$?
  assert_eq "0" "${py_rc}" "popup-mode PTY driver exited 0"
  assert_eq "0 0" "${py_out}" "popup-mode unbound key x exits 0 without archiving notification"
}

test_jetski_notify_delegates_to_v2_tmux_notify() {
  local dir="${TEST_ROOT}/jetski_v2"
  local fake_home="${dir}/home"
  local db_path="${dir}/notifications.db"
  local runtime_dir="${dir}/runtime"
  local empty_tmux="${dir}/empty_tmux"
  mkdir -p "${fake_home}/bin" "${runtime_dir}" "${empty_tmux}"
  ln -s "${REPO_ROOT}/bin/tmux-notify" "${fake_home}/bin/tmux-notify"

  local rc1=0 rc2=0
  HOME="${fake_home}" TARGET_PANE="%15" TMUX_NOTIFY_VENV="${REAL_VENV}" \
    TMUX_NOTIFY_DB="${db_path}" TMUX_NOTIFY_CONFIG="${dir}/missing.toml" \
    TMUX_NOTIFY_RUNTIME_DIR="${runtime_dir}" TMUX_TMPDIR="${empty_tmux}" \
    env -u TMUX -u TMUX_PANE bash "${REPO_ROOT}/scripts/jetski-notify" "Single arg body" \
    || rc1=$?
  HOME="${fake_home}" TARGET_PANE="%16" TMUX_NOTIFY_VENV="${REAL_VENV}" \
    TMUX_NOTIFY_DB="${db_path}" TMUX_NOTIFY_CONFIG="${dir}/missing.toml" \
    TMUX_NOTIFY_RUNTIME_DIR="${runtime_dir}" TMUX_TMPDIR="${empty_tmux}" \
    env -u TMUX -u TMUX_PANE bash "${REPO_ROOT}/scripts/jetski-notify" "--CustomDashTitle" "Part1" "Part2" \
    || rc2=$?
  assert_eq "0" "${rc1}" "jetski-notify single-arg delegates cleanly to v2 tmux-notify"
  assert_eq "0" "${rc2}" "jetski-notify leading-dash title delegates cleanly to v2 tmux-notify"

  local rows
  rows="$("${REAL_VENV}/bin/python" - "${db_path}" <<'PYEOF'
import sqlite3, sys
conn = sqlite3.connect(sys.argv[1])
for r in conn.execute("SELECT title, message, source_pane FROM notifications ORDER BY id ASC"):
    print("|".join(str(x) for x in r))
PYEOF
)"
  assert_true "jetski-notify single-arg persists JETSKI NOTIFICATION + %15 in v2 DB" \
    grep -Fq -- "JETSKI NOTIFICATION|Single arg body|%15" <<< "${rows}"
  assert_true "jetski-notify leading-dash title persists title, body, and %16 in v2 DB" \
    grep -Fq -- "--CustomDashTitle|Part1 Part2|%16" <<< "${rows}"
}

# tmux <3.8 (e.g. 3.7b) shows the viewer in a display-popup. tmux
# cannot capture popup contents, so this reads what the popup draws on the PTY
# client. The second notify must find the live viewer through its PID file
# (checked with `ps` on macOS, which has no /proc) and wake it with SIGUSR1
# instead of starting another popup.
test_pre38_popup_viewer_reuse_and_prefix_n() {
  run_pty_scenario "popup_pre38" '
    seen = {"text": ""}

    def pty_shows(text, timeout=8.0):
        def _pred():
            seen["text"] += drain(0.1)
            return text in seen["text"]
        return wait_until(_pred, timeout=timeout)

    def viewer_pids():
        vdir = os.path.join(RT_DIR, "viewers")
        if not os.path.isdir(vdir):
            return []
        return [int(f) for f in os.listdir(vdir) if f.isdigit()]

    def pid_gone(pid):
        try:
            os.kill(pid, 0)
        except ProcessLookupError:
            return True
        except PermissionError:
            return False
        return False

    def wait_popup_closed(pids):
        # The viewer drops its PID file before it exits, and the popup keeps the
        # keyboard until then; wait for the process so Prefix + n reaches tmux.
        gone = wait_until(lambda: all(pid_gone(p) for p in pids))
        drain(0.3)
        return gone

    res1, elapsed1 = notify("AlphaTitle", "First body")
    check("first notify exits 0", 0, res1.returncode)
    check("first notify non-blocking <1s", True, elapsed1 < 1.0)
    mounted = wait_until(lambda: active_viewer_pid_count() == 1, timeout=10.0)
    check("one popup viewer registered", True, bool(mounted))
    check("popup viewer renders AlphaTitle", True, bool(pty_shows("AlphaTitle")))
    check("@notify_unread == 1", "1", get_opt("@notify_unread"))
    check("no floating viewer panes on tmux <3.8", 0, len(viewer_panes()))

    res2, elapsed2 = notify("BravoTitle", "Second body")
    check("second notify exits 0", 0, res2.returncode)
    check("second notify non-blocking <1s", True, elapsed2 < 1.0)
    check("SIGUSR1 re-renders the live popup with BravoTitle", True, bool(pty_shows("BravoTitle")))
    check("still exactly one popup viewer", 1, active_viewer_pid_count())
    unread2 = wait_until(lambda: get_opt("@notify_unread") == "2")
    check("@notify_unread == 2", True, bool(unread2))

    pids = viewer_pids()
    send_keys(b"q")
    closed = wait_until(lambda: active_viewer_pid_count() == 0)
    check("q hides the popup viewer", True, bool(closed and wait_popup_closed(pids)))

    seen["text"] = ""
    send_keys(b"\x01n")
    reopened = wait_until(lambda: active_viewer_pid_count() == 1, timeout=10.0)
    check("Prefix + n reopens the popup viewer", True, bool(reopened))
    check("reopened popup shows the newest notification", True, bool(pty_shows("BravoTitle")))

    pids = viewer_pids()
    send_keys(b"\x1bE")
    emptied = wait_until(lambda: active_viewer_pid_count() == 0 and get_opt("@notify_unread") == "0")
    check("archive all closes the popup and resets the badge", True, bool(emptied and wait_popup_closed(pids)))

    seen["text"] = ""
    send_keys(b"\x01n")
    check("Prefix + n on empty queue opens the Notification History popup", True, bool(pty_shows("Notification History")))
    check("Prefix + n on empty queue starts 0 viewers", 0, active_viewer_pid_count())
    send_keys(b"\x07")
'
}

# macOS callers outside a login shell (launchd agents, GUI apps) can run with
# launchd's PATH=/usr/bin:/bin, which misses Homebrew's /opt/homebrew/bin/tmux.
# A stub tmux in the fake ~/bin stands in for it.
test_macos_minimal_path_still_reaches_tmux() {
  if [[ "$(uname -s)" != "Darwin" ]]; then
    echo "SKIP: minimal-PATH tmux lookup check is macOS-only" >&2
    return 0
  fi
  local dir fake_home tmux_log rc=0
  dir="$(mktemp -d "${TEST_ROOT}/min_path_XXXXXX")"
  fake_home="$(make_fake_home "${dir}")"
  tmux_log="${dir}/tmux_calls.log"
  cat > "${fake_home}/bin/tmux" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" >> "${STUB_TMUX_LOG}"
exit 1
EOF
  chmod +x "${fake_home}/bin/tmux"

  env -u TMUX -u TMUX_PANE HOME="${fake_home}" PATH=/usr/bin:/bin \
    STUB_TMUX_LOG="${tmux_log}" TMUX_NOTIFY_VENV="${REAL_VENV}" \
    TMUX_NOTIFY_DB="${dir}/notifications.db" \
    TMUX_NOTIFY_CONFIG="${dir}/missing.toml" \
    TMUX_NOTIFY_RUNTIME_DIR="${dir}/runtime" \
    "${fake_home}/bin/tmux-notify" "MinPath" "Body" || rc=$?
  assert_eq "0" "${rc}" "minimal-PATH ingest exits 0"
  assert_true "minimal-PATH ingest still finds tmux to set @notify_unread" \
    grep -Fq "set-option -g @notify_unread 1" "${tmux_log}"
}

test_hidden_and_sidebar_sessions_are_ignored() {
  run_pty_scenario "hidden_sessions" '
    win1 = tmux("display-message", "-t", "v2test", "-p", "#{window_id}").stdout.strip()
    res, _ = notify("HiddenCheck", "Docked on v2test")
    check("initial notify exits 0", 0, res.returncode)
    vp1 = wait_until(lambda: viewer_panes(win1) if active_viewer_pid_count() >= 1 else [])
    check("viewer opened on v2test win1", 1, len(vp1))

    # Create hidden sessions (^_ prefix and @hidden=1) plus a second normal session
    sidebar_sess = "_jetski_sidebar_host_99_1_1"
    tmux("new-session", "-d", "-s", sidebar_sess)
    sidebar_w1 = tmux("display-message", "-t", f"={sidebar_sess}:", "-p", "#{window_id}").stdout.strip()
    sidebar_w2 = tmux("new-window", "-d", "-P", "-F", "#{window_id}", "-t", f"={sidebar_sess}:").stdout.strip()

    tmux("new-session", "-d", "-s", "_scratch")
    tmux("set-option", "-t", "=_scratch:", "@hidden", "1")
    scratch_w = tmux("display-message", "-t", "=_scratch:", "-p", "#{window_id}").stdout.strip()

    tmux("new-session", "-d", "-s", "hidden_utility")
    tmux("set-option", "-t", "=hidden_utility:", "@hidden", "1")
    hidden_w = tmux("display-message", "-t", "=hidden_utility:", "-p", "#{window_id}").stdout.strip()

    tmux("new-session", "-d", "-s", "work2")
    work2_w = tmux("display-message", "-t", "=work2:", "-p", "#{window_id}").stdout.strip()

    # Switching to _jetski_sidebar_* and selecting windows inside it must NOT pull viewer
    tmux("switch-client", "-t", f"={sidebar_sess}:")
    drain(0.25)
    check("viewer did not follow into _jetski_sidebar_*", 0, len(viewer_panes(sidebar_w1)))
    check("viewer stays docked on win1 after switching to sidebar", 1, len(viewer_panes(win1)))
    tmux("select-window", "-t", sidebar_w2)
    drain(0.25)
    check("viewer did not follow select-window inside _jetski_sidebar_*", 0, len(viewer_panes(sidebar_w2)))
    check("viewer stays docked on win1 after sidebar window switch", 1, len(viewer_panes(win1)))

    # Switching to _scratch must NOT pull viewer
    tmux("switch-client", "-t", "=_scratch:")
    drain(0.25)
    check("viewer did not follow into _scratch", 0, len(viewer_panes(scratch_w)))
    check("viewer stays docked on win1 after switching to _scratch", 1, len(viewer_panes(win1)))

    # Switching to @hidden=1 (non-underscore) must NOT pull viewer, even if --follow runs directly
    tmux("switch-client", "-t", "=hidden_utility:")
    drain(0.25)
    check("viewer did not follow into @hidden=1 session", 0, len(viewer_panes(hidden_w)))
    fres, _ = notify("--follow")
    check("explicit --follow on @hidden=1 exits 0", 0, fres.returncode)
    drain(0.2)
    check("explicit --follow leaves viewer out of @hidden=1 session", 0, len(viewer_panes(hidden_w)))
    check("explicit --follow keeps viewer docked on win1", 1, len(viewer_panes(win1)))

    # Switching to normal session work2 MUST follow properly
    tmux("switch-client", "-t", "=work2:")
    vp_work2 = wait_until(lambda: viewer_panes(work2_w) if not viewer_panes(win1) else [])
    check("viewer followed onto normal session work2", 1, len(vp_work2))
    check("win1 has 0 viewer panes after follow to work2", 0, len(viewer_panes(win1)))

    # Hide viewer, then attach a narrower sidebar client with newer activity and verify
    # an incoming notification targets work2 (not sidebar) with work2 dimensions.
    send_keys(b"\x01n")
    wait_until(lambda: any(p["pane_active"] == "1" for p in viewer_panes(work2_w)))
    send_keys(b"\x01n")
    wait_until(lambda: get_opt("@notify_open") == "0" and len(viewer_panes()) == 0)

    sb_master, sb_slave = pty.openpty()
    fcntl.ioctl(sb_slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 42, 0, 0))
    sb_client = subprocess.Popen(
        [TMUX_BIN, "-S", SOCK, "attach-session", "-t", f"={sidebar_sess}:"],
        stdin=sb_slave,
        stdout=sb_slave,
        stderr=sb_slave,
        env=base_env,
        close_fds=True,
    )
    os.close(sb_slave)
    try:
        wait_until(lambda: len(tmux("list-clients").stdout.splitlines()) >= 2)
        time.sleep(1.1)
        # Bump sidebar client activity strictly above work2 client activity
        os.write(sb_master, b"\r")
        time.sleep(0.15)
        while select.select([sb_master], [], [], 0.02)[0]:
            try:
                os.read(sb_master, 65536)
            except OSError:
                break

        res2, _ = notify("IncomingWork", "Must land on work2")
        check("incoming notify with active sidebar exits 0", 0, res2.returncode)
        vp_new = wait_until(lambda: viewer_panes(work2_w) if active_viewer_pid_count() >= 1 else [])
        check("incoming notification spawned on normal work2 client", 1, len(vp_new))
        check("incoming notification did NOT spawn in sidebar", 0, len(viewer_panes(sidebar_w1)) + len(viewer_panes(sidebar_w2)))
        if vp_new:
            pane_w = int(tmux("display-message", "-t", vp_new[0]["pane_id"], "-p", "#{pane_width}").stdout.strip())
            # Outer width 56 -> inner width 54 (sidebar is only 42 cols wide)
            check("viewer width uses work2 client width (>42), not narrow sidebar", True, pane_w > 42)

        # Verify jump_to_pane switches the work client, NEVER the more-recent sidebar client,
        # and detached visible session sizing does NOT leak narrow 42-col sidebar dimensions.
        tmux("new-session", "-d", "-s", "detached_target", "-x", "110", "-y", "35")
        det_pane = tmux("display-message", "-t", "=detached_target:", "-p", "#{pane_id}").stdout.strip()
        jump_check = subprocess.run(
            [
                os.path.join(REAL_VENV, "bin", "python"),
                "-c",
                (
                    "import os, sys; sys.path.insert(0, os.path.expanduser(sys.argv[1])); "
                    "from tmux_notify.config import load_config; "
                    "from tmux_notify.tmux_ctl import TmuxController; "
                    "ctl = TmuxController(load_config(), tmux_bin=sys.argv[2]); "
                    "sz = ctl.get_client_size(session=\"detached_target\"); "
                    "ok = ctl.jump_to_pane(sys.argv[3]); "
                    "print(f\"{sz[0]}x{sz[1]} {ok}\")"
                ),
                os.path.join(os.path.dirname(os.path.dirname(os.path.realpath(NOTIFY_BIN))), "lib"),
                TMUX_BIN,
                det_pane,
            ],
            capture_output=True,
            text=True,
            env=notify_env,
        )
        check("detached_target size != 42x40 sidebar and jump_to_pane succeeds", "110x35 True", jump_check.stdout.strip())
        clients_after_jump = dict(
            ln.split("\t")
            for ln in tmux("list-clients", "-F", "#{client_name}\t#{session_name}").stdout.splitlines()
            if "\t" in ln
        )
        check("jump_to_pane leaves sidebar client on _jetski_sidebar_*", True, sidebar_sess in clients_after_jump.values())
        check("jump_to_pane switched work client onto detached_target", True, "detached_target" in clients_after_jump.values())

        # Two normal work clients + custom prefix tmp- in config.toml:
        # switching active work client onto tmp-shell via real hook must keep viewer docked,
        # NOT yank it onto the other idle work client.
        with open(CFG_PATH, "w", encoding="utf-8") as cfh:
            cfh.write("[behavior]\nignore_session_prefixes = [\"_\", \"tmp-\"]\n")
        tmux("new-session", "-d", "-s", "tmp-shell")
        tmp_w = tmux("display-message", "-t", "=tmp-shell:", "-p", "#{window_id}").stdout.strip()
        tmux("new-session", "-d", "-s", "idle_work")
        idle_w = tmux("display-message", "-t", "=idle_work:", "-p", "#{window_id}").stdout.strip()
        # Attach a second idle work client on idle_work first, then dock viewer
        # on work2 (c1) so idle_work is genuinely idle before c1 switches to tmp-shell.
        c1_name = next(cn for cn, sn in clients_after_jump.items() if sn == "detached_target")
        w2_master, w2_slave = pty.openpty()
        fcntl.ioctl(w2_slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
        w2_client = subprocess.Popen(
            [TMUX_BIN, "-S", SOCK, "attach-session", "-t", "=idle_work:"],
            stdin=w2_slave,
            stdout=w2_slave,
            stderr=w2_slave,
            env=base_env,
            close_fds=True,
        )
        os.close(w2_slave)
        try:
            wait_until(lambda: len(tmux("list-clients").stdout.splitlines()) >= 3)
            # Wait for the idle_work attach hook to settle before docking on work2.
            wait_until(lambda: viewer_panes(idle_w))
            tmux("switch-client", "-c", c1_name, "-t", "=work2:")
            vp_w2 = wait_until(lambda: viewer_panes(work2_w) if not viewer_panes(idle_w) else [])
            check("viewer redocked on work2 before custom-prefix test", 1, len(vp_w2))
            tmux("switch-client", "-c", c1_name, "-t", "=tmp-shell:")
            drain(0.5)
            check("custom-prefix tmp-shell does not pull viewer", 0, len(viewer_panes(tmp_w)))
            check("custom-prefix switch does not yank viewer to idle_work", 0, len(viewer_panes(idle_w)))
            check("viewer remains docked on work2 after custom-prefix switch", 1, len(viewer_panes(work2_w)))
        finally:
            try:
                w2_client.terminate()
                w2_client.wait(timeout=2)
            except Exception:
                w2_client.kill()
            try:
                os.close(w2_master)
            except OSError:
                pass
    finally:
        try:
            sb_client.terminate()
            sb_client.wait(timeout=2)
        except Exception:
            sb_client.kill()
        try:
            os.close(sb_master)
        except OSError:
            pass
'

  # Verify Layer 1 zero-fork hook guard directly with a stubbed ~/bin/tmux-notify
  local dir fake_home sock hook_log py_rc=0 py_out=""
  dir="$(mktemp -d "${TEST_ROOT}/hook_zero_fork_XXXXXX")"
  fake_home="${dir}/home"
  sock="${dir}/hook.sock"
  hook_log="${dir}/follow_calls.log"
  ACTIVE_SOCKS+=("${sock}")
  mkdir -p "${fake_home}/bin"
  cat > "${fake_home}/bin/tmux-notify" <<'STUBEOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "${HOOK_CALL_LOG}"
STUBEOF
  chmod +x "${fake_home}/bin/tmux-notify"
  : > "${hook_log}"

  py_out="$(python3 - "${TMUX_BIN}" "${TMUX_CONF}" "${fake_home}" "${sock}" "${hook_log}" <<'PYEOF'
import fcntl
import os
import pty
import select
import struct
import subprocess
import sys
import termios
import time

tmux_bin, tmux_conf, fake_home, sock, hook_log = sys.argv[1:6]
env = os.environ.copy()
env.pop("TMUX", None)
env.pop("TMUX_PANE", None)
env["HOME"] = fake_home
env["TERM"] = "xterm-256color"
env["HOOK_CALL_LOG"] = hook_log

def tmux(*args):
    return subprocess.run([tmux_bin, "-S", sock, *args], capture_output=True, text=True, env=env)

def call_count():
    with open(hook_log, encoding="utf-8") as fh:
        return len([ln for ln in fh.read().splitlines() if ln.strip()])

master, slave = pty.openpty()
fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
client = subprocess.Popen(
    [tmux_bin, "-S", sock, "-f", tmux_conf, "new-session", "-s", "main"],
    stdin=slave,
    stdout=slave,
    stderr=slave,
    env=env,
    close_fds=True,
)
os.close(slave)

try:
    deadline = time.monotonic() + 5.0
    while time.monotonic() < deadline and not tmux("list-clients", "-F", "#{client_tty}").stdout.strip():
        time.sleep(0.05)

    tmux("set-environment", "-g", "HOOK_CALL_LOG", hook_log)
    tmux("set-option", "-g", "@notify_open", "1")
    tmux("new-session", "-d", "-s", "_jetski_sidebar_h_1_1_1")
    sb_w2 = tmux("new-window", "-d", "-P", "-F", "#{window_id}", "-t", "=_jetski_sidebar_h_1_1_1:").stdout.strip()
    tmux("new-session", "-d", "-s", "_scratch")
    tmux("new-session", "-d", "-s", "hidden_opt")
    tmux("set-option", "-t", "=hidden_opt:", "@hidden", "1")
    ho_w2 = tmux("new-window", "-d", "-P", "-F", "#{window_id}", "-t", "=hidden_opt:").stdout.strip()
    tmux("new-session", "-d", "-s", "normal2")
    n2_w2 = tmux("new-window", "-d", "-P", "-F", "#{window_id}", "-t", "=normal2:").stdout.strip()

    # Hidden transitions must trigger ZERO subprocess forks
    tmux("switch-client", "-t", "=_jetski_sidebar_h_1_1_1:")
    tmux("select-window", "-t", sb_w2)
    tmux("switch-client", "-t", "=_scratch:")
    tmux("switch-client", "-t", "=hidden_opt:")
    tmux("select-window", "-t", ho_w2)
    time.sleep(0.35)
    hidden_calls = call_count()

    # Normal transitions must trigger forks
    tmux("switch-client", "-t", "=normal2:")
    tmux("select-window", "-t", n2_w2)
    deadline = time.monotonic() + 3.0
    while time.monotonic() < deadline and call_count() < 2:
        time.sleep(0.05)
    normal_calls = call_count()
    print(f"{hidden_calls} {normal_calls}")
finally:
    tmux("kill-server")
    try:
        client.terminate()
        client.wait(timeout=2)
    except Exception:
        client.kill()
    try:
        os.close(master)
    except OSError:
        pass
PYEOF
)" || py_rc=$?
  assert_eq "0" "${py_rc}" "hook zero-fork PTY driver exited 0"
  local h_calls n_calls
  read -r h_calls n_calls <<< "${py_out}"
  assert_eq "0" "${h_calls}" "Layer 1 hook produces 0 forks across _jetski_sidebar_*, _scratch, and @hidden=1"
  assert_true "Layer 1 hook fires for normal session/window switches (got ${n_calls})" \
    test "${n_calls:-0}" -ge 2
}

test_smart_filtering_auto_archive_and_urgent_highlight() {
  run_pty_scenario "smart_filtering" '
    with open(CFG_PATH, "w", encoding="utf-8") as cfh:
        cfh.write(
            "[[rules]]\n"
            "name = \"gtd-inbox-pulse\"\n"
            "prefix = \"gtd-inbox\"\n"
            "action = \"archive\"\n"
            "\n"
            "[[rules]]\n"
            "name = \"gtd-session-window\"\n"
            "session = \"gtd\"\n"
            "window = \"inbox\"\n"
            "action = \"archive\"\n"
            "\n"
            "[[rules]]\n"
            "name = \"needs-input\"\n"
            "regex = \"approval required|needs your input\"\n"
            "tag = \"urgent\"\n"
        )

    # Create a real gtd session with an inbox window to verify live tmux origin resolution.
    tmux("new-session", "-d", "-s", "gtd", "-n", "inbox")
    gtd_pane = tmux("display-message", "-t", "=gtd:", "-p", "#{pane_id}").stdout.strip()

    # 1. Simulated gtd-inbox pulse -> auto-archived, unread/urgent unchanged, 0 viewers opened.
    res_gtd, elapsed_gtd = notify("gtd-inbox: synced", "Processed 3 inbox items")
    check("gtd-inbox pulse exits 0", 0, res_gtd.returncode)
    check("gtd-inbox pulse fast <1s (Stage 1 0 LLM cost)", True, elapsed_gtd < 1.0)
    drain(0.25)
    check("gtd-inbox pulse opens 0 viewer panes", 0, len(viewer_panes()))
    check("@notify_unread remains empty/0 after gtd-inbox pulse", True, get_opt("@notify_unread") in ("", "0"))
    check("@notify_urgent remains empty/0 after gtd-inbox pulse", True, get_opt("@notify_urgent") in ("", "0"))

    # 1b. Real tmux session+window origin rule -> auto-archived silently via --select-pane.
    res_origin, _ = notify("--select-pane", gtd_pane, "--", "Background Post-Process", "Done")
    check("session+window origin rule exits 0", 0, res_origin.returncode)
    drain(0.2)
    check("session+window origin rule opens 0 viewer panes", 0, len(viewer_panes()))
    check("@notify_unread still empty/0 after origin-archived pulse", True, get_opt("@notify_unread") in ("", "0"))

    conn = sqlite3.connect(DB_PATH)
    gtd_row = conn.execute(
        "SELECT title, is_archived FROM notifications WHERE title LIKE \"gtd-inbox%\""
    ).fetchone()
    origin_row = conn.execute(
        "SELECT title, is_archived, source_session FROM notifications WHERE title = \"Background Post-Process\""
    ).fetchone()
    conn.close()
    check("gtd-inbox persisted directly as is_archived=1", ("gtd-inbox: synced", 1), gtd_row)
    check("session+window origin pulse persisted as is_archived=1 with session gtd", ("Background Post-Process", 1, "gtd"), origin_row)

    hist_res, _ = notify("--list-history")
    check("gtd-inbox remains searchable in --list-history", True, "gtd-inbox: synced" in hist_res.stdout and "ARCH" in hist_res.stdout)

    # 2. Normal completion notice opens viewer with @notify_unread=1, @notify_urgent=0.
    res_norm, _ = notify("Build Done", "All unit tests passed")
    check("normal notify exits 0", 0, res_norm.returncode)
    vp = wait_until(lambda: viewer_panes() if active_viewer_pid_count() >= 1 else [])
    check("normal notify opens 1 viewer pane", 1, len(vp))
    check("@notify_unread == 1 after normal notify", "1", get_opt("@notify_unread"))
    check("@notify_urgent == 0 after normal notify", "0", get_opt("@notify_urgent"))

    # 3. Simulated blocking-input alert -> tagged urgent, @notify_urgent=1, promoted with [URGENT].
    res_urg, _ = notify("Agent Blocked", "Needs your input before running deploy")
    check("urgent notify exits 0", 0, res_urg.returncode)
    urg_synced = wait_until(lambda: get_opt("@notify_urgent") == "1" and get_opt("@notify_unread") == "2")
    check("@notify_urgent==1 and @notify_unread==2 after blocking alert", True, bool(urg_synced))

    if vp:
        rendered_urgent = wait_until(
            lambda: (
                "[URGENT]" in tmux("capture-pane", "-p", "-t", vp[0]["pane_id"]).stdout
                and "Agent Blocked" in tmux("capture-pane", "-p", "-t", vp[0]["pane_id"]).stdout
            ),
            timeout=5.0,
        )
        check("live viewer renders [URGENT] badge and Agent Blocked at top", True, bool(rendered_urgent))

    # 4. Focus viewer and archive all -> both @notify_unread and @notify_urgent reset to 0.
    send_keys(b"\x01n")
    wait_until(lambda: any(p["pane_active"] == "1" for p in viewer_panes()))
    send_keys(b"\x1bE")
    cleared = wait_until(
        lambda: len(viewer_panes()) == 0
        and get_opt("@notify_unread") == "0"
        and get_opt("@notify_urgent") == "0"
    )
    check("archive-all resets both @notify_unread and @notify_urgent to 0", True, bool(cleared))
'
}

main() {
  if ! command -v python3 >/dev/null 2>&1 || ! command -v "${TMUX_BIN}" >/dev/null 2>&1; then
    echo "FAIL: tmux and python3 are required" >&2
    return 1
  fi
  if tmux_supports_floating; then
    test_unfocused_floating_pane_above_zoom_and_single_pane_reuse
    test_window_follow_preserves_zoom_and_zero_fork_when_closed
    test_prefix_n_toggle_and_enter_select_pane_and_history_pane
    test_hidden_and_sidebar_sessions_are_ignored
    test_smart_filtering_auto_archive_and_urgent_highlight
  else
    echo "SKIP: floating-pane scenarios need tmux 3.8+ ($("${TMUX_BIN}" -V)); running the <3.8 popup scenario instead" >&2
    test_pre38_popup_viewer_reuse_and_prefix_n
  fi
  test_status_daemon_badge_format_and_missing_venv_fallback
  test_no_tmux_server_ingest_persists_cleanly_and_popup_mode
  test_jetski_notify_delegates_to_v2_tmux_notify
  test_macos_minimal_path_still_reaches_tmux
  echo "tmux-notify v2 E2E tests (${TMUX_BIN}): ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
  (( PASS_COUNT > 0 && FAIL_COUNT == 0 ))
}

main "$@"
