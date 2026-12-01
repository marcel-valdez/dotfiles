#!/usr/bin/env bash
# ==============================================================================
# Regression tests: ~/.tmux.conf repeat-mode & key-table guiding hints
# ==============================================================================
# Verifies, on an isolated tmux server (throwaway HOME, private socket, real
# 120x40 PTY client loaded with ~/.tmux.conf):
#   1. tmux 3.2+ version guard regex truth table (display-message -d & panning)
#   2. 100% coverage of all -r repeat bindings and switch-client -T entry keys
#      (both custom and built-in), with zero usage of display-message -N
#   3. Dynamic format expansion (floating vs tiled panes, escaped comma #, in
#      @hint_move)
#   4. End-to-end PTY hint lifecycle: repeat refresh, repeat-time expiration,
#      early-exit key pass-through, status-right daemon coexistence, untimed
#      -T move entry (-d 0) + menu opening + transition to timed nudge hint,
#      built-in viewport panning hints (S-Arrow / DC), and a SWAP WINDOW hint
#      that redraws the window list on every press
#   5. Idempotent double reload and clean show-messages
#
# On tmux <3.8 (e.g. 3.7b, the gMac's tmux before Homebrew's 3.8) the 3.8+
# parts of scenario 4 (Prefix + g / -T move and the floating-pane border hints)
# are replaced by <3.8 checks: no move-table binding, and a plain RESIZE hint
# even on a floating pane. Each run covers one set; point TMUX_BIN at the other
# tmux for the rest.
#
# Usage:
#   bash scripts/tests/test_tmux_mode_hints.sh
#   TMUX_CONF=/path/to/.tmux.conf bash scripts/tests/test_tmux_mode_hints.sh
#   TMUX_BIN=/path/to/tmux-3.7b bash scripts/tests/test_tmux_mode_hints.sh
# ==============================================================================

set -uo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMUX_BIN="${TMUX_BIN:-tmux}"
TMUX_CONF="${TMUX_CONF:-${REPO_ROOT}/.tmux.conf}"
PASS_COUNT=0
FAIL_COUNT=0
unset TMUX TMUX_PANE

TEST_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/test_tmux_mode_hints_XXXXXX")"
SERVER_SOCK=""

cleanup_suite() {
  if [[ -n "${SERVER_SOCK}" ]]; then
    "${TMUX_BIN}" -S "${SERVER_SOCK}" kill-server 2>/dev/null || true
  fi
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

make_fake_home() {
  mktemp -d "${TEST_ROOT}/home_XXXXXX"
}

# Same version regex as the ~/.tmux.conf 3.8+ %if guard (floating panes).
tmux_supports_floating() {
  local version re
  version="$("${TMUX_BIN}" -V 2>/dev/null)"
  version="${version#tmux }"
  re='^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master)'
  [[ "${version}" =~ ${re} ]]
}

test_tmux32_version_guard_regex() {
  local regex expected_line sock home actual ver
  regex='^(([4-9]|[1-9][0-9]+)\.|3\.([2-9]|[1-9][0-9]+)|next-3\.([2-9]|[1-9][0-9]+)|next-[4-9]|master)'
  expected_line="%if \"#{m/r:${regex},#{version}}\""

  if grep -Fqx "${expected_line}" "${TMUX_CONF}"; then
    assert_eq "present" "present" "tmux.conf contains exact 3.2+ %if version guard"
  else
    assert_eq "present" "missing" "tmux.conf contains exact 3.2+ %if version guard"
  fi

  home="$(make_fake_home)"
  sock="${TEST_ROOT}/regex32.sock"
  SERVER_SOCK="${sock}"
  HOME="${home}" "${TMUX_BIN}" -S "${sock}" -f /dev/null new-session -d -s regex32_chk

  for ver in 3.2 3.2a 3.3 3.7 3.8 3.10 4.0 10.0 next-3.2 next-3.8 next-4.0 master; do
    HOME="${home}" "${TMUX_BIN}" -S "${sock}" set-option -g @test_ver "${ver}"
    actual="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" display-message -p "#{m/r:${regex},#{@test_ver}}")"
    assert_eq "1" "${actual}" "3.2+ guard regex matches ${ver}"
  done

  for ver in 2.9a 3.0 3.1 3.1c next-3.1; do
    HOME="${home}" "${TMUX_BIN}" -S "${sock}" set-option -g @test_ver "${ver}"
    actual="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" display-message -p "#{m/r:${regex},#{@test_ver}}")"
    assert_eq "0" "${actual}" "3.2+ guard regex rejects ${ver}"
  done

  HOME="${home}" "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
  SERVER_SOCK=""
}

run_pty_suite() {
  local home sock output parsed name expected actual driver_rc parse_rc floating
  home="$(make_fake_home)"
  sock="${TEST_ROOT}/hints.sock"
  SERVER_SOCK="${sock}"

  cat > "${TEST_ROOT}/driver.py" <<'PYEOF'
import fcntl
import json
import os
import pty
import re
import select
import struct
import subprocess
import sys
import termios
import time

tmux_bin, tmux_conf, fake_home, sock, floating_arg = sys.argv[1:6]
# tmux 3.8+: the config binds Prefix + g / -T move and the floating border keys.
FLOATING = floating_arg == "1"

base_env = os.environ.copy()
base_env.pop("TMUX", None)
base_env.pop("TMUX_PANE", None)
base_env["HOME"] = fake_home
base_env["TERM"] = "xterm-256color"


def tmux(*args):
  return subprocess.run(
      [tmux_bin, "-S", sock, *args],
      capture_output=True,
      text=True,
      env=base_env,
  )


master, slave = pty.openpty()
fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))

client = subprocess.Popen(
    [tmux_bin, "-S", sock, "-f", tmux_conf, "new-session", "-s", "hinttest", "cat"],
    stdin=slave,
    stdout=slave,
    stderr=slave,
    env=base_env,
    close_fds=True,
)
os.close(slave)


def drain_plain(duration=0.14) -> str:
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
  return re.sub(
      rb"\x1b\[[0-9;?]*[a-zA-Z]|\x1b\][^\x07]*\x07|\x1b[()][AB012]",
      b"",
      buf,
  ).decode("utf-8", "replace")


def send_raw(seq: bytes, wait: float = 0.14) -> str:
  os.write(master, seq)
  return drain_plain(wait)


def check(results, name, expected, actual):
  results.append({"name": name, "expected": str(expected), "actual": str(actual)})


def client_table() -> str:
  return tmux("list-clients", "-F", "#{client_key_table}").stdout.strip()


def show_messages_errors() -> list[str]:
  r = tmux("show-messages")
  errs = []
  for ln in r.stdout.splitlines():
    low = ln.lower()
    if "error" in low or "invalid" in low or "unknown" in low or "can't" in low:
      errs.append(ln.strip())
  return errs


PREFIX = b"\x01"
KEYS = {
    "C-n": b"\x0e",
    "C-p": b"\x10",
    "M-Up": b"\x1b[1;3A",
    "M-Down": b"\x1b[1;3B",
    "M-Right": b"\x1b[1;3C",
    "M-Left": b"\x1b[1;3D",
    "C-Up": b"\x1b[1;5A",
    "C-Down": b"\x1b[1;5B",
    "C-Right": b"\x1b[1;5C",
    "C-Left": b"\x1b[1;5D",
    "C-S-Left": b"\x1b[1;6D",
    "S-Right": b"\x1b[1;2C",
    "DC": b"\x1b[3~",
}

try:
  attached = False
  for _ in range(80):
    if tmux("list-clients", "-F", "#{client_tty}").stdout.strip():
      attached = True
      break
    drain_plain(0.05)
  if not attached:
    print(json.dumps({"error": "tmux client failed to attach"}))
    sys.exit(1)

  results = []
  all_keys = tmux("list-keys").stdout.splitlines()

  # 1. Verify EVERY -r binding has display-message -d 1000 and NEVER -N
  #    (tmux <3.8 has 15: no C-S-Arrow border keys and no -T move nudges)
  min_repeat = 20 if FLOATING else 15
  repeat_lines = [ln for ln in all_keys if ln.startswith("bind-key -r ")]
  check(results, f"at least {min_repeat} repeatable bindings registered", True, len(repeat_lines) >= min_repeat)
  missing_hint = [ln for ln in repeat_lines if "display-message -d 1000" not in ln]
  check(results, "100% of -r bindings wire display-message -d 1000", [], missing_hint)
  has_n_flag = [ln for ln in all_keys if "display-message" in ln and " -N " in ln]
  check(results, "no display-message binding uses -N flag", [], has_n_flag)

  # Verify Prefix + g wires display-message -d 0 (tmux 3.8+ only)
  g_lines = [ln for ln in all_keys if "switch-client -T move" in ln]
  if FLOATING:
    check(
        results,
        "Prefix + g switches to move table with display-message -d 0",
        True,
        len(g_lines) == 1 and "display-message -d 0" in g_lines[0],
    )
  else:
    check(results, "<3.8: no switch-client -T move binding", [], g_lines)

  # Verify message-style matches customized ble.sh vbell error colors
  msg_style = tmux("show-options", "-gv", "message-style").stdout.strip()
  check(results, "message-style matches ble.sh vbell palette", "fg=#eedd82,bg=#1c1c1c,bold", msg_style.lower())

  # 2. Verify format expansion on tiled vs floating panes (including escaped #, in @hint_move)
  tiled_resize = tmux("display-message", "-p", "#{E:@hint_resize}").stdout.strip()
  tiled_move = tmux("display-message", "-p", "#{E:@hint_move}").stdout.strip()
  tiled_nudge = tmux("display-message", "-p", "#{E:@hint_move_nudge}").stdout.strip()
  check(results, "tiled @hint_resize shows resize pane", True, "resize pane" in tiled_resize and "left/top" not in tiled_resize)
  check(results, "tiled @hint_move shows floating pane only", True, "floating pane only" in tiled_move and "snap" not in tiled_move)
  check(results, "tiled @hint_move_nudge shows floating pane only", True, "floating pane only" in tiled_nudge)
  # SWAP WINDOW redraws status-left + the window list: status-format[0] minus status-right
  status_lw = tmux("show-options", "-gqv", "@hint_status_lw").stdout.strip()
  check(results, "@hint_status_lw keeps status-left and the window list, drops status-right", True,
        "status-left" in status_lw and "#{W:" in status_lw and "status-right" not in status_lw)

  # Create split pane and second window for interactive tests
  tmux("split-window", "-h", "cat")
  tmux("new-window", "-d", "cat")
  drain_plain(0.15)

  # 3. Tiled resize repeat: shows hint, repeats without prefix, expires cleanly after repeat-time
  w0 = int(tmux("display-message", "-p", "#{pane_width}").stdout.strip())
  out1 = send_raw(PREFIX + KEYS["C-Right"])
  w1 = int(tmux("display-message", "-p", "#{pane_width}").stdout.strip())
  check(results, "tiled Prefix + C-Right shows RESIZE hint", True, "RESIZE" in out1 and "resize pane" in out1)
  check(results, "tiled Prefix + C-Right stays in prefix repeat", "prefix", client_table())

  # Simulate tmux_status_daemon.sh updating status-right mid-repeat
  tmux("set", "-g", "status-right", "DAEMON_TICK_MARKER")
  out_daemon = drain_plain(0.12)
  check(results, "status-right update does not clobber active hint", False, "DAEMON_TICK_MARKER" in out_daemon)

  # Repeat C-Right without prefix
  out2 = send_raw(KEYS["C-Right"])
  w2 = int(tmux("display-message", "-p", "#{pane_width}").stdout.strip())
  check(results, "2nd C-Right resizes pane again during hint", True, w2 != w1 or w1 != w0)
  check(results, "2nd C-Right refreshes RESIZE hint", True, "RESIZE" in out2)

  # Wait past repeat-time (1000ms) -> exits repeat and restores status bar (with DAEMON_TICK_MARKER)
  time.sleep(1.05)
  out_exp = drain_plain(0.15)
  check(results, "repeat mode exits after repeat-time", "root", client_table())
  check(results, "status bar restored after repeat-time expires", True, "DAEMON_TICK_MARKER" in out_exp)

  # 4. Early exit: pressing normal key 'x' exits repeat, clears hint, and delivers 'x' to pane
  send_raw(PREFIX + KEYS["C-Right"])
  out_x = send_raw(b"x")
  cap = tmux("capture-pane", "-p").stdout
  check(results, "early exit 'x' returns to root table", "root", client_table())
  check(results, "early exit 'x' restores status bar immediately", True, "DAEMON_TICK_MARKER" in out_x)
  check(results, "early exit 'x' is delivered to pane (not swallowed)", True, "x" in cap)

  # 5. Cycle panes (C-n), swap pane (M-Up), swap window (M-Right), built-in pan viewport (S-Right & DC)
  out_cn = send_raw(PREFIX + KEYS["C-n"])
  check(results, "Prefix + C-n shows PANES cycle hint", True, "PANES" in out_cn and "C-n: next" in out_cn)
  time.sleep(1.1)
  drain_plain(0.1)

  out_swap_p = send_raw(PREFIX + KEYS["M-Up"])
  check(results, "Prefix + M-Up shows SWAP PANE hint", True, "SWAP PANE" in out_swap_p and "M-↑: up" in out_swap_p)
  time.sleep(1.1)
  drain_plain(0.1)

  out_swap_w = send_raw(PREFIX + KEYS["M-Right"])
  check(results, "Prefix + M-Right shows SWAP WINDOW hint", True, "SWAP WINDOW" in out_swap_w and "M-←: left" in out_swap_w)
  time.sleep(1.1)
  drain_plain(0.1)

  # 5b. tmux doesn't redraw the status bar while a message is up, so the SWAP WINDOW
  #     hint redraws the window list itself: every press must show the new order.
  home_window = tmux("display-message", "-p", "#{window_id}").stdout.strip()
  swap_names = ("sw-one", "sw-two", "sw-three")
  swap_ids = [tmux("new-window", "-P", "-F", "#{window_id}", "-n", n, "cat").stdout.strip() for n in swap_names]
  drain_plain(0.15)

  def window_order(out: str) -> list:
    # Order of the sw-* names in the last status line drawn (status-left "#S" starts it).
    frame = out[out.rfind("hinttest"):]
    return [n for _, n in sorted((frame.find(n), n) for n in swap_names if n in frame)]

  out_l1 = send_raw(PREFIX + KEYS["M-Left"])
  check(results, "1st M-Left: SWAP WINDOW hint shows the new window order", ["sw-one", "sw-three", "sw-two"], window_order(out_l1))
  out_l2 = send_raw(KEYS["M-Left"])
  check(results, "2nd M-Left: SWAP WINDOW hint shows the new window order", ["sw-three", "sw-one", "sw-two"], window_order(out_l2))
  check(results, "SWAP WINDOW hint shows its keys in place of status-right", True,
        "SWAP WINDOW" in out_l2 and "M-→: right" in out_l2 and "DAEMON_TICK_MARKER" not in out_l2)
  time.sleep(1.1)
  out_l_exp = drain_plain(0.15)
  check(results, "status bar keeps the swapped order after the hint expires", ["sw-three", "sw-one", "sw-two"], window_order(out_l_exp))
  for wid in swap_ids:
    tmux("kill-window", "-t", wid)
  tmux("select-window", "-t", home_window)
  drain_plain(0.15)

  out_pan = send_raw(PREFIX + KEYS["S-Right"])
  check(results, "built-in Prefix + S-Right shows PAN VIEWPORT hint", True, "PAN VIEWPORT" in out_pan and "S-←/→/↑/↓: pan 10" in out_pan)
  out_dc = send_raw(KEYS["DC"])
  check(results, "built-in repeatable DC keeps PAN VIEWPORT hint", True, "PAN VIEWPORT" in out_dc and "Del: reset" in out_dc)
  time.sleep(1.1)
  drain_plain(0.1)

  # 6. Floating pane tests: resize hint, -T move -d 0 persistence, menu ',', and timed nudge repeat
  #    (tmux 3.7 creates floating panes too, but only 3.8+ binds C-S-Arrow and -T move)
  tmux("new-pane", "-X", "25", "-Y", "6", "-x", "30", "-y", "10", "cat")
  drain_plain(0.15)

  float_resize = tmux("display-message", "-p", "#{E:@hint_resize}").stdout.strip()
  float_move = tmux("display-message", "-p", "#{E:@hint_move}").stdout.strip()
  check(results, "floating @hint_move renders literal comma in ,/.: menu", True, ",/.: menu" in float_move)

  if FLOATING:
    check(results, "floating @hint_resize mentions both border groups", True, "right/bottom border" in float_resize and "left/top border" in float_resize)

    out_fr = send_raw(PREFIX + KEYS["C-Right"])
    check(results, "floating Prefix + C-Right shows floating RESIZE hint", True, "left/top border" in out_fr)
    out_fl = send_raw(KEYS["C-S-Left"])
    check(results, "floating repeatable C-S-Left refreshes RESIZE hint", True, "left/top border" in out_fl)
    time.sleep(1.1)
    drain_plain(0.1)

    # Untimed Prefix + g (-d 0): persists past 1.1s
    out_g = send_raw(PREFIX + b"g")
    check(results, "Prefix + g enters move table", "move", client_table())
    check(results, "Prefix + g shows MOVE hint with ,/.: menu", True, "MOVE" in out_g and ",/.: menu" in out_g)
    time.sleep(1.15)
    out_g_wait = drain_plain(0.1)
    check(results, "Prefix + g stays in move table past repeat-time", "move", client_table())
    check(results, "Prefix + g -d 0 hint stays up past repeat-time", False, "DAEMON_TICK_MARKER" in out_g_wait)

    # Press C-Right inside move -> transitions to timed nudge hint, then expires after 1s
    out_nudge = send_raw(KEYS["C-Right"])
    check(results, "-T move C-Right shows timed nudge hint", True, "C-←/→/↑/↓: nudge 10" in out_nudge and "C-S-←/→/↑/↓: nudge 1" in out_nudge)
    time.sleep(1.1)
    out_nudge_exp = drain_plain(0.15)
    check(results, "-T move repeat exits after repeat-time", "root", client_table())
    check(results, "status bar restored after -T move repeat expires", True, "DAEMON_TICK_MARKER" in out_nudge_exp)

    # Press Prefix + g then ',' -> opens Move menu cleanly
    send_raw(PREFIX + b"g")
    out_menu = send_raw(b",")
    check(results, "Prefix + g then ',' opens built-in Move menu", True, "Top Left" in out_menu)
    send_raw(b"q")
  else:
    # <3.8: the hint offers only C-Arrows, and C-S-Left (unbound) ends the repeat.
    check(results, "<3.8: floating @hint_resize offers only C-Arrows", True, "resize pane" in float_resize and "left/top border" not in float_resize)
    out_fr = send_raw(PREFIX + KEYS["C-Right"])
    check(results, "<3.8: floating Prefix + C-Right shows plain RESIZE hint", True, "RESIZE" in out_fr and "resize pane" in out_fr and "left/top border" not in out_fr)
    send_raw(KEYS["C-S-Left"])
    check(results, "<3.8: C-S-Left ends the resize repeat", "root", client_table())
    time.sleep(1.1)
    drain_plain(0.1)

  # 7. Idempotent reload (twice) & clean show-messages
  r1 = tmux("source-file", tmux_conf)
  r2 = tmux("source-file", tmux_conf)
  check(results, "first reload exits 0", 0, r1.returncode)
  check(results, "first reload stderr empty", "", r1.stderr.strip())
  check(results, "second reload exits 0", 0, r2.returncode)
  check(results, "second reload stderr empty", "", r2.stderr.strip())
  check(results, "command-alias[100] preserved after reload", "display-message -d 1000", tmux("show-options", "-sv", "command-alias[100]").stdout.strip().split("=", 1)[-1])
  check(results, "command-alias[101] preserved after reload", "display-message -d 0", tmux("show-options", "-sv", "command-alias[101]").stdout.strip().split("=", 1)[-1])
  check(results, "no errors logged in show-messages", [], show_messages_errors())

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

  driver_rc=0
  floating=0
  if tmux_supports_floating; then
    floating=1
  fi
  output="$(python3 "${TEST_ROOT}/driver.py" "${TMUX_BIN}" "${TMUX_CONF}" "${home}" "${sock}" "${floating}")" || driver_rc=$?
  assert_eq "0" "${driver_rc}" "driver.py exited 0"
  if [[ -z "${output}" ]]; then
    assert_eq "non-empty json output" "" "driver.py produced output"
    "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
    SERVER_SOCK=""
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
  assert_eq "0" "${parse_rc}" "driver.py JSON parsed cleanly"

  while IFS=$'\t' read -r name expected actual; do
    assert_eq "${expected}" "${actual}" "${name}"
  done <<< "${parsed}"

  "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
  SERVER_SOCK=""
}

main() {
  if ! command -v python3 >/dev/null 2>&1 || ! command -v "${TMUX_BIN}" >/dev/null 2>&1; then
    echo "FAIL: tmux and python3 are required" >&2
    return 1
  fi
  test_tmux32_version_guard_regex
  if ! tmux_supports_floating; then
    echo "SKIP: Prefix + g / floating-border hint scenarios need tmux 3.8+ ($("${TMUX_BIN}" -V)); running the <3.8 checks instead" >&2
  fi
  run_pty_suite
  echo "tmux mode hints tests (${TMUX_BIN}): ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
  (( PASS_COUNT > 0 && FAIL_COUNT == 0 ))
}

main "$@"
