#!/usr/bin/env bash
# ==============================================================================
# Regression tests: ~/.tmux.conf tmux 3.8+ floating-pane keybindings & slots
# ==============================================================================
# Exercises, on an isolated tmux server (throwaway HOME, private socket, real
# 120x40 PTY client loaded with worktree .tmux.conf):
#   1. Parse-time tmux 3.8+ version guard regex truth table & presence in config
#   2. Prefix + n (tmux-notify --toggle, not next-window), unbound Prefix + p / b, and intact Prefix + C-n / C-p
#   3. -T move repeatable 10-cell (C-Arrow) & 1-cell (C-S-Arrow) bindings and
#      preserved tmux 3.8 built-in -T move bindings
#   4. Floating-pane movement (10-cell, repeatable chaining without re-pressing
#      Prefix + g, 1-cell, edge movement without corrupting dimensions, and
#      tiled-pane safety)
#   5. Floating-pane border resize bindings (Prefix + C-Arrow / C-S-Arrow),
#      functional resize on all 4 borders, min-size clamp, tiled-pane safety,
#      and idempotent config reload
#   6. tmux <3.8 (e.g. 3.7b, the gMac's tmux before Homebrew's 3.8): the %if
#      guard skips every floating-pane binding and hook, C-Arrows fall back to
#      plain resize-pane, and Prefix + n / p / C-n / C-p still apply
#
# Scenarios 2-5 run on tmux 3.8+ and scenario 6 on older tmux, so each run
# covers one set; point TMUX_BIN at the other tmux for the rest.
#
# Usage:
#   bash scripts/tests/test_tmux_floating_keybindings.sh
#   TMUX_CONF=/path/to/.tmux.conf bash scripts/tests/test_tmux_floating_keybindings.sh
#   TMUX_BIN=/path/to/tmux-3.7b bash scripts/tests/test_tmux_floating_keybindings.sh
# ==============================================================================

set -uo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMUX_BIN="${TMUX_BIN:-tmux}"
TMUX_CONF="${TMUX_CONF:-${REPO_ROOT}/.tmux.conf}"
PASS_COUNT=0
FAIL_COUNT=0
unset TMUX TMUX_PANE

# macOS's per-user $TMPDIR (/var/folders/.../T/) is long enough to push the
# tmux socket paths below past the 104-byte sun_path limit; use /tmp.
if [[ "$(uname -s)" == "Darwin" ]]; then
  TEST_ROOT="$(mktemp -d "/tmp/test_tmux_float_keys_XXXXXX")"
else
  TEST_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/test_tmux_float_keys_XXXXXX")"
fi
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

# Same version regex as the ~/.tmux.conf 3.8+ %if guard.
tmux_supports_floating() {
  local version re
  version="$("${TMUX_BIN}" -V 2>/dev/null)"
  version="${version#tmux }"
  re='^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master)'
  [[ "${version}" =~ ${re} ]]
}

test_version_guard_regex() {
  local regex expected_line sock home actual ver
  regex='^(([4-9]|[1-9][0-9]+)\.|3\.([89]|[1-9][0-9]+)|next-3\.([89]|[1-9][0-9]+)|next-[4-9]|master)'
  expected_line="%if \"#{m/r:${regex},#{version}}\""

  if grep -Fqx "${expected_line}" "${TMUX_CONF}"; then
    assert_eq "present" "present" "tmux.conf contains exact 3.8+ %if version guard"
  else
    assert_eq "present" "missing" "tmux.conf contains exact 3.8+ %if version guard"
  fi

  home="$(make_fake_home)"
  sock="${TEST_ROOT}/regex.sock"
  SERVER_SOCK="${sock}"
  HOME="${home}" "${TMUX_BIN}" -S "${sock}" -f /dev/null new-session -d -s regex_chk

  for ver in 3.8 3.8a 3.9 3.10 4.0 10.0 next-3.8 next-3.9 next-4.0 master; do
    HOME="${home}" "${TMUX_BIN}" -S "${sock}" set-option -g @test_ver "${ver}"
    actual="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" display-message -p "#{m/r:${regex},#{@test_ver}}")"
    assert_eq "1" "${actual}" "version guard regex matches ${ver}"
  done

  for ver in 2.9a 3.0 3.1 3.2a 3.6a 3.7 next-3.7; do
    HOME="${home}" "${TMUX_BIN}" -S "${sock}" set-option -g @test_ver "${ver}"
    actual="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" display-message -p "#{m/r:${regex},#{@test_ver}}")"
    assert_eq "0" "${actual}" "version guard regex rejects ${ver}"
  done

  HOME="${home}" "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
  SERVER_SOCK=""
}

write_driver_helper() {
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

tmux_bin = sys.argv[1]
tmux_conf = sys.argv[2]
fake_home = sys.argv[3]
sock = sys.argv[4]
mode = sys.argv[5] if len(sys.argv) > 5 else "move"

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
    [tmux_bin, "-S", sock, "-f", tmux_conf, "new-session", "-s", "floattest"],
    stdin=slave,
    stdout=slave,
    stderr=slave,
    env=base_env,
    close_fds=True,
)
os.close(slave)


def drain(duration=0.12) -> str:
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
      b" ",
      buf,
  ).decode("utf-8", "replace")


def send_keys_raw(seq: bytes, wait: float = 0.15) -> str:
  os.write(master, seq)
  return drain(wait)


def pane_geom(target: str = "floattest") -> tuple[int, int, int, int, int]:
  r = tmux(
      "display-message",
      "-t",
      target,
      "-p",
      "#{pane_floating_flag}|#{pane_left}|#{pane_top}|#{pane_width}|#{pane_height}",
  )
  parts = r.stdout.strip().split("|")
  return tuple(int(p) for p in parts)


def show_messages_errors() -> list[str]:
  r = tmux("show-messages")
  errs = []
  for ln in r.stdout.splitlines():
    low = ln.lower()
    if "error" in low or "invalid" in low or "unknown" in low or "can't" in low:
      errs.append(ln.strip())
  return errs


def check(results, name, expected, actual):
  results.append({"name": name, "expected": str(expected), "actual": str(actual)})


try:
  attached = False
  for _ in range(80):
    if tmux("list-clients", "-F", "#{client_tty}").stdout.strip():
      attached = True
      break
    drain(0.05)
  if not attached:
    print(json.dumps({"error": "tmux client failed to attach"}))
    sys.exit(1)

  results = []

  def find_binding(lines, table, key):
    pat = re.compile(rf"^bind-key\s+(?:-r\s+)?-T\s+{re.escape(table)}\s+{re.escape(key)}\s+(.*)$")
    for ln in lines:
      m = pat.match(ln)
      if m:
        return ln
    return ""

  PREFIX = b"\x01"
  KEYS = {
      "C-Up": b"\x1b[1;5A",
      "C-Down": b"\x1b[1;5B",
      "C-Right": b"\x1b[1;5C",
      "C-Left": b"\x1b[1;5D",
      "C-S-Up": b"\x1b[1;6A",
      "C-S-Down": b"\x1b[1;6B",
      "C-S-Right": b"\x1b[1;6C",
      "C-S-Left": b"\x1b[1;6D",
  }

  if mode == "move":
    # --- Key slots & -T move bindings ---
    prefix_lines = tmux("list-keys", "-T", "prefix").stdout.splitlines()

    n_line = find_binding(prefix_lines, "prefix", "n")
    check(results, "Prefix + n not bound to next-window", False, "next-window" in n_line)
    check(results, "Prefix + n bound to tmux-notify --toggle", True, "tmux-notify --toggle" in n_line)
    check(results, "Prefix + p is unbound", "<unbound>", find_binding(prefix_lines, "prefix", "p") or "<unbound>")
    check(results, "Prefix + b is unbound", "<unbound>", find_binding(prefix_lines, "prefix", "b") or "<unbound>")

    cn_line = find_binding(prefix_lines, "prefix", "C-n")
    cp_line = find_binding(prefix_lines, "prefix", "C-p")
    check(results, "Prefix + C-n keeps select-pane -Z -t :.+", True, "select-pane -Z -t :.+" in cn_line)
    check(results, "Prefix + C-p keeps select-pane -Z -t :.-", True, "select-pane -Z -t :.-" in cp_line)

    move_lines = tmux("list-keys", "-T", "move").stdout.splitlines()
    expected_move = [
        ("C-Left", "move-pane -L 10"),
        ("C-Right", "move-pane -R 10"),
        ("C-Up", "move-pane -U 10"),
        ("C-Down", "move-pane -D 10"),
        ("C-S-Left", "move-pane -L 1"),
        ("C-S-Right", "move-pane -R 1"),
        ("C-S-Up", "move-pane -U 1"),
        ("C-S-Down", "move-pane -D 1"),
    ]
    for key, cmd in expected_move:
      ln = find_binding(move_lines, "move", key)
      ok = (
          ln != ""
          and " -r " in ln
          and "#{pane_floating_flag}" in ln
          and cmd in ln
          and "floating_pane_flag" not in ln
      )
      check(results, f"-T move -r {key} registered with {cmd}", True, ok)

    for builtin_key in ("0", "1", "2", "3", "4", "Up", "Down", "Left", "Right"):
      ln = find_binding(move_lines, "move", builtin_key)
      check(results, f"-T move built-in {builtin_key} intact", True, ln != "")

    # --- Functional floating-pane move tests ---
    tiled_pane_id = tmux("display-message", "-t", "floattest", "-p", "#{pane_id}").stdout.strip()
    tmux("new-pane", "-t", "floattest", "-X", "40", "-Y", "15", "-x", "30", "-y", "10")
    drain(0.15)
    float_pane_id = tmux("display-message", "-t", "floattest", "-p", "#{pane_id}").stdout.strip()

    fl, init_l, init_t, init_w, init_h = pane_geom("floattest")
    check(results, "created floating pane has pane_floating_flag == 1", 1, fl)

    # 1. Repeatable chaining: Prefix + g, C-Right, then C-Right again WITHOUT Prefix + g (10-cell steps)
    send_keys_raw(PREFIX + b"g")
    send_keys_raw(KEYS["C-Right"])
    send_keys_raw(KEYS["C-Right"])
    check(
        results,
        "Prefix + g then repeatable C-Right x2 shifts left by +20",
        (1, init_l + 20, init_t, init_w, init_h),
        pane_geom("floattest"),
    )

    # Exit repeat-time cleanly before next Prefix + g sequence
    time.sleep(1.15)

    # 2. 10-cell C-Left, C-Up, C-Down (repeatable inside single Prefix + g)
    send_keys_raw(PREFIX + b"g")
    send_keys_raw(KEYS["C-Left"])
    check(
        results,
        "Prefix + g then C-Left shifts left by -10",
        (1, init_l + 10, init_t, init_w, init_h),
        pane_geom("floattest"),
    )
    send_keys_raw(KEYS["C-Up"])
    check(
        results,
        "repeatable C-Up shifts top by -10",
        (1, init_l + 10, init_t - 10, init_w, init_h),
        pane_geom("floattest"),
    )
    send_keys_raw(KEYS["C-Down"])
    check(
        results,
        "repeatable C-Down shifts top by +10",
        (1, init_l + 10, init_t, init_w, init_h),
        pane_geom("floattest"),
    )

    time.sleep(1.15)

    # 3. 1-cell C-S-Right, C-S-Down, C-S-Left, C-S-Up
    cur_l, cur_t = init_l + 10, init_t
    send_keys_raw(PREFIX + b"g")
    send_keys_raw(KEYS["C-S-Right"])
    check(
        results,
        "Prefix + g then C-S-Right shifts left by +1",
        (1, cur_l + 1, cur_t, init_w, init_h),
        pane_geom("floattest"),
    )
    send_keys_raw(KEYS["C-S-Down"])
    check(
        results,
        "repeatable C-S-Down shifts top by +1",
        (1, cur_l + 1, cur_t + 1, init_w, init_h),
        pane_geom("floattest"),
    )
    send_keys_raw(KEYS["C-S-Left"])
    check(
        results,
        "repeatable C-S-Left shifts left by -1",
        (1, cur_l, cur_t + 1, init_w, init_h),
        pane_geom("floattest"),
    )
    send_keys_raw(KEYS["C-S-Up"])
    check(
        results,
        "repeatable C-S-Up shifts top by -1",
        (1, cur_l, cur_t, init_w, init_h),
        pane_geom("floattest"),
    )

    time.sleep(1.15)

    # 4. Left-edge boundary move: move-pane -X 2 -Y 2 -> C-Left (10-cell step past 0)
    # Note: tmux 3.8 shifts pane_left cleanly past 0 (-7) without error or dimension changes.
    tmux("move-pane", "-t", float_pane_id, "-X", "2", "-Y", "2")
    drain(0.1)
    edge_fl, edge_l, edge_t, edge_w, edge_h = pane_geom(float_pane_id)
    check(results, "move-pane -X 2 -Y 2 positions near left edge", (1, 3, 3, init_w, init_h), (edge_fl, edge_l, edge_t, edge_w, edge_h))
    send_keys_raw(PREFIX + b"g")
    send_keys_raw(KEYS["C-Left"])
    after_edge = pane_geom(float_pane_id)
    check(
        results,
        "C-Left near left edge keeps pane floating and dimensions intact",
        (1, True, 3, init_w, init_h),
        (after_edge[0], after_edge[1] <= 1, after_edge[2], after_edge[3], after_edge[4]),
    )
    send_keys_raw(KEYS["C-Right"])
    check(
        results,
        "C-Right after left-edge move restores pane_left == 3",
        (1, 3, 3, init_w, init_h),
        pane_geom(float_pane_id),
    )

    time.sleep(1.15)

    # 5. Tiled-pane safety: focus tiled pane, send Prefix + g then C-Right
    tmux("select-pane", "-t", tiled_pane_id)
    drain(0.1)
    tiled_before = pane_geom(tiled_pane_id)
    send_keys_raw(PREFIX + b"g")
    send_keys_raw(KEYS["C-Right"])
    tiled_after = pane_geom(tiled_pane_id)
    check(results, "tiled pane stays tiled after Prefix + g C-Right", 0, tiled_after[0])
    check(results, "tiled pane geometry unchanged after Prefix + g C-Right", tiled_before, tiled_after)
    check(results, "no tmux errors logged in show-messages", [], show_messages_errors())

  elif mode == "resize":
    tmux("new-pane", "-t", "floattest", "-X", "40", "-Y", "15", "-x", "30", "-y", "10")
    drain(0.15)
    fl, init_l, init_t, init_w, init_h = pane_geom("floattest")
    check(results, "resize test floating pane created", (1, 41, 16, 28, 8), (fl, init_l, init_t, init_w, init_h))

    # 1. Right/bottom via Prefix + C-Right (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-Right"])
    send_keys_raw(KEYS["C-Right"])
    check(
        results,
        "Prefix + C-Right x2 expands right border by +2",
        (1, init_l, init_t, init_w + 2, init_h),
        pane_geom("floattest"),
    )
    time.sleep(1.15)

    # 2. Prefix + C-Left (x2 repeatable) — regression check for tmux 3.8 floating_pane_flag bug
    send_keys_raw(PREFIX + KEYS["C-Left"])
    send_keys_raw(KEYS["C-Left"])
    check(
        results,
        "Prefix + C-Left x2 shrinks right border back to init_w",
        (1, init_l, init_t, init_w, init_h),
        pane_geom("floattest"),
    )
    time.sleep(1.15)

    # 3. Prefix + C-Down (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-Down"])
    send_keys_raw(KEYS["C-Down"])
    check(
        results,
        "Prefix + C-Down x2 expands bottom border by +2",
        (1, init_l, init_t, init_w, init_h + 2),
        pane_geom("floattest"),
    )
    time.sleep(1.15)

    # 4. Prefix + C-Up (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-Up"])
    send_keys_raw(KEYS["C-Up"])
    check(
        results,
        "Prefix + C-Up x2 shrinks bottom border back to init_h",
        (1, init_l, init_t, init_w, init_h),
        pane_geom("floattest"),
    )
    time.sleep(1.15)

    # 5. Left/top via Prefix + C-S-Left (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-S-Left"])
    send_keys_raw(KEYS["C-S-Left"])
    g = pane_geom("floattest")
    check(
        results,
        "Prefix + C-S-Left x2 expands left border by -2 while keeping right edge constant",
        (1, init_l - 2, init_t, init_w + 2, init_h, init_l + init_w),
        (*g, g[1] + g[3]),
    )
    time.sleep(1.15)

    # 6. Prefix + C-S-Right (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-S-Right"])
    send_keys_raw(KEYS["C-S-Right"])
    g = pane_geom("floattest")
    check(
        results,
        "Prefix + C-S-Right x2 shrinks left border back while keeping right edge constant",
        (1, init_l, init_t, init_w, init_h, init_l + init_w),
        (*g, g[1] + g[3]),
    )
    time.sleep(1.15)

    # 7. Prefix + C-S-Up (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-S-Up"])
    send_keys_raw(KEYS["C-S-Up"])
    g = pane_geom("floattest")
    check(
        results,
        "Prefix + C-S-Up x2 expands top border by -2 while keeping bottom edge constant",
        (1, init_l, init_t - 2, init_w, init_h + 2, init_t + init_h),
        (*g, g[2] + g[4]),
    )
    time.sleep(1.15)

    # 8. Prefix + C-S-Down (x2 repeatable)
    send_keys_raw(PREFIX + KEYS["C-S-Down"])
    send_keys_raw(KEYS["C-S-Down"])
    g = pane_geom("floattest")
    check(
        results,
        "Prefix + C-S-Down x2 shrinks top border back while keeping bottom edge constant",
        (1, init_l, init_t, init_w, init_h, init_t + init_h),
        (*g, g[2] + g[4]),
    )
    check(results, "no tmux errors logged in show-messages (resize)", [], show_messages_errors())

  elif mode == "clamp_tiled_reload":
    # 1. Min-size shrink clamp: small floating pane (-x 6 -y 4), Prefix + C-S-Right 10x
    tmux("new-pane", "-t", "floattest", "-X", "40", "-Y", "15", "-x", "6", "-y", "4")
    drain(0.15)
    small_pane_id = tmux("display-message", "-t", "floattest", "-p", "#{pane_id}").stdout.strip()
    s_fl, s_l, s_t, s_w, s_h = pane_geom(small_pane_id)
    check(results, "small floating pane created", 1, s_fl)

    send_keys_raw(PREFIX + KEYS["C-S-Right"], wait=0.05)
    for _ in range(4):
      send_keys_raw(KEYS["C-S-Right"], wait=0.05)
    time.sleep(1.15)
    send_keys_raw(PREFIX + KEYS["C-S-Right"], wait=0.05)
    for _ in range(4):
      send_keys_raw(KEYS["C-S-Right"], wait=0.05)
    drain(0.1)

    exists_rc = tmux("display-message", "-t", small_pane_id, "-p", "#{pane_id}").returncode
    check(results, "small floating pane still exists after 10x C-S-Right", 0, exists_rc)
    a_fl, a_l, a_t, a_w, a_h = pane_geom(small_pane_id)
    check(results, "small floating pane stays floating after shrink clamp", 1, a_fl)
    check(results, "small floating pane right edge unchanged after shrink clamp", s_l + s_w, a_l + a_w)
    check(results, "small floating pane width >= 1 after shrink clamp", True, a_w >= 1)

    tmux("kill-pane", "-t", small_pane_id)
    drain(0.1)

    # 2. Tiled pane safety: split horizontally into 2 tiled panes, focus left pane
    left_tiled_id = tmux("display-message", "-t", "floattest", "-p", "#{pane_id}").stdout.strip()
    tmux("split-window", "-h", "-t", "floattest")
    tmux("select-pane", "-t", left_tiled_id)
    drain(0.1)
    t_fl, t_l, t_t, t_w, t_h = pane_geom(left_tiled_id)
    check(results, "left tiled pane has pane_floating_flag == 0", 0, t_fl)

    time.sleep(1.15)
    send_keys_raw(PREFIX + KEYS["C-Right"])
    check(
        results,
        "tiled pane Prefix + C-Right increases width by 1",
        (0, t_l, t_t, t_w + 1, t_h),
        pane_geom(left_tiled_id),
    )
    time.sleep(1.15)

    send_keys_raw(PREFIX + KEYS["C-Left"])
    check(
        results,
        "tiled pane Prefix + C-Left restores original width",
        (0, t_l, t_t, t_w, t_h),
        pane_geom(left_tiled_id),
    )
    time.sleep(1.15)

    send_keys_raw(PREFIX + KEYS["C-S-Left"])
    check(
        results,
        "tiled pane Prefix + C-S-Left leaves geometry unchanged and tiled",
        (0, t_l, t_t, t_w, t_h),
        pane_geom(left_tiled_id),
    )
    time.sleep(1.15)

    send_keys_raw(PREFIX + KEYS["C-S-Up"])
    check(
        results,
        "tiled pane Prefix + C-S-Up leaves geometry unchanged and tiled",
        (0, t_l, t_t, t_w, t_h),
        pane_geom(left_tiled_id),
    )

    # 3. Idempotent reload: source-file tmux_conf twice
    r1 = tmux("source-file", tmux_conf)
    r2 = tmux("source-file", tmux_conf)
    check(results, "first source-file exits 0", 0, r1.returncode)
    check(results, "first source-file produces zero stderr", "", r1.stderr.strip())
    check(results, "second source-file exits 0", 0, r2.returncode)
    check(results, "second source-file produces zero stderr", "", r2.stderr.strip())

    prefix_lines = tmux("list-keys", "-T", "prefix").stdout.splitlines()
    n_line = find_binding(prefix_lines, "prefix", "n")
    check(results, "after reload Prefix + n not bound to next-window", False, "next-window" in n_line)
    check(results, "after reload Prefix + n still bound to tmux-notify --toggle", True, "tmux-notify --toggle" in n_line)
    check(results, "after reload Prefix + p still unbound", "<unbound>", find_binding(prefix_lines, "prefix", "p") or "<unbound>")
    check(results, "after reload Prefix + b still unbound", "<unbound>", find_binding(prefix_lines, "prefix", "b") or "<unbound>")

    csl_line = find_binding(prefix_lines, "prefix", "C-S-Left")
    check(
        results,
        "after reload Prefix + C-S-Left still bound with pane_floating_flag",
        True,
        csl_line != "" and "#{pane_floating_flag}" in csl_line and "resize-pane -L 1" in csl_line,
    )

    move_lines = tmux("list-keys", "-T", "move").stdout.splitlines()
    mcl_line = find_binding(move_lines, "move", "C-Left")
    check(
        results,
        "after reload -T move C-Left still bound with pane_floating_flag",
        True,
        mcl_line != "" and "#{pane_floating_flag}" in mcl_line and "move-pane -L 10" in mcl_line,
    )
    check(results, "no tmux errors logged in show-messages (clamp_tiled_reload)", [], show_messages_errors())

  else:
    print(json.dumps({"error": f"unknown mode: {mode}"}))
    sys.exit(1)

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
}

run_driver_scenario() {
  local mode="$1"
  local home sock output parsed name expected actual driver_rc parse_rc
  home="$(make_fake_home)"
  sock="${TEST_ROOT}/float_${mode}.sock"
  SERVER_SOCK="${sock}"

  driver_rc=0
  output="$(python3 "${TEST_ROOT}/driver.py" "${TMUX_BIN}" "${TMUX_CONF}" "${home}" "${sock}" "${mode}")" || driver_rc=$?
  assert_eq "0" "${driver_rc}" "driver.py (${mode}) exited 0"
  if [[ -z "${output}" ]]; then
    assert_eq "non-empty json output" "" "driver.py (${mode}) produced output"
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
  assert_eq "0" "${parse_rc}" "driver.py (${mode}) JSON parsed cleanly"

  if [[ -z "${parsed}" ]]; then
    assert_eq "non-empty parsed results" "" "driver.py (${mode}) produced check results"
  else
    while IFS=$'\t' read -r name expected actual; do
      assert_eq "${expected}" "${actual}" "${name}"
    done <<< "${parsed}"
  fi

  "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
  SERVER_SOCK=""
}

test_key_slots_and_floating_move() {
  run_driver_scenario "move"
}

check_prefix_resize_binding() {
  local prefix_keys="$1"
  local key="$2"
  local require_flag="$3"
  local expect_cmd1="$4"
  local expect_cmd2="${5:-}"
  local line=""

  line="$(printf '%s\n' "${prefix_keys}" | grep -E "^bind-key[[:space:]]+-r[[:space:]]+-T[[:space:]]+prefix[[:space:]]+${key}[[:space:]]+" | head -n 1 || true)"
  assert_eq "present" "$( [[ -n "${line}" ]] && echo present || echo missing )" "-T prefix -r ${key} is bound"
  if [[ -z "${line}" ]]; then
    return
  fi
  if [[ "${require_flag}" == "yes" ]]; then
    assert_eq "yes" "$( [[ "${line}" == *'#{pane_floating_flag}'* ]] && echo yes || echo no )" "-T prefix ${key} uses #{pane_floating_flag}"
    assert_eq "no" "$( [[ "${line}" == *'floating_pane_flag'* ]] && echo yes || echo no )" "-T prefix ${key} does not use floating_pane_flag"
  fi
  assert_eq "yes" "$( [[ "${line}" == *"${expect_cmd1}"* ]] && echo yes || echo no )" "-T prefix ${key} contains ${expect_cmd1}"
  if [[ -n "${expect_cmd2}" ]]; then
    assert_eq "yes" "$( [[ "${line}" == *"${expect_cmd2}"* ]] && echo yes || echo no )" "-T prefix ${key} contains ${expect_cmd2}"
  fi
}

test_resize_bindings_installed() {
  local home sock prefix_keys
  home="$(make_fake_home)"
  sock="${TEST_ROOT}/resize_keys.sock"
  SERVER_SOCK="${sock}"
  HOME="${home}" "${TMUX_BIN}" -S "${sock}" -f "${TMUX_CONF}" new-session -d -s resize_keys
  prefix_keys="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" list-keys -T prefix)"

  check_prefix_resize_binding "${prefix_keys}" "C-Left"    "yes" "resize-pane -R -1" "resize-pane -L 1"
  check_prefix_resize_binding "${prefix_keys}" "C-Right"   "no"  "resize-pane -R 1"
  check_prefix_resize_binding "${prefix_keys}" "C-Up"      "yes" "resize-pane -D -1" "resize-pane -U 1"
  check_prefix_resize_binding "${prefix_keys}" "C-Down"    "no"  "resize-pane -D 1"
  check_prefix_resize_binding "${prefix_keys}" "C-S-Left"  "yes" "resize-pane -L 1"
  check_prefix_resize_binding "${prefix_keys}" "C-S-Right" "yes" "resize-pane -L -1"
  check_prefix_resize_binding "${prefix_keys}" "C-S-Up"    "yes" "resize-pane -U 1"
  check_prefix_resize_binding "${prefix_keys}" "C-S-Down"  "yes" "resize-pane -U -1"

  HOME="${home}" "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
  SERVER_SOCK=""
}

test_floating_pane_right_bottom_and_left_top_resize() {
  run_driver_scenario "resize"
}

test_resize_min_clamp_tiled_safety_and_idempotent_reload() {
  run_driver_scenario "clamp_tiled_reload"
}

# On tmux <3.8 the version guard must skip every floating-pane binding and the
# follow hooks, while the version-independent key slots still apply.
prefix_binding() {
  local prefix_keys="$1"
  local key="$2"
  printf '%s\n' "${prefix_keys}" \
    | grep -E "^bind-key[[:space:]]+(-r[[:space:]]+)?-T[[:space:]]+prefix[[:space:]]+${key}[[:space:]]+" \
    | head -n 1 || true
}

test_pre38_guard_skips_floating_bindings() {
  local home sock prefix_keys move_keys key dir line src_err hook
  home="$(make_fake_home)"
  sock="${TEST_ROOT}/pre38.sock"
  SERVER_SOCK="${sock}"
  HOME="${home}" "${TMUX_BIN}" -S "${sock}" -f "${TMUX_CONF}" new-session -d -s pre38
  prefix_keys="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" list-keys -T prefix)"

  line="$(prefix_binding "${prefix_keys}" n)"
  assert_eq "yes" "$( [[ "${line}" == *"tmux-notify --toggle"* ]] && echo yes || echo no )" \
    "<3.8: Prefix + n runs tmux-notify --toggle"
  assert_eq "" "$(prefix_binding "${prefix_keys}" p)" "<3.8: Prefix + p is unbound"
  line="$(prefix_binding "${prefix_keys}" C-n)"
  assert_eq "yes" "$( [[ "${line}" == *"select-pane -Z -t :.+"* ]] && echo yes || echo no )" \
    "<3.8: Prefix + C-n keeps select-pane -Z -t :.+"
  line="$(prefix_binding "${prefix_keys}" C-p)"
  assert_eq "yes" "$( [[ "${line}" == *"select-pane -Z -t :.-"* ]] && echo yes || echo no )" \
    "<3.8: Prefix + C-p keeps select-pane -Z -t :.-"

  for key in C-Left C-Right C-Up C-Down; do
    line="$(prefix_binding "${prefix_keys}" "${key}")"
    dir="${key#C-}"
    dir="${dir:0:1}"
    assert_eq "yes" "$( [[ "${line}" == *"resize-pane -${dir} 1"* && "${line}" != *pane_floating_flag* ]] && echo yes || echo no )" \
      "<3.8: Prefix + ${key} uses the plain resize-pane -${dir} 1 fallback"
  done
  for key in C-S-Left C-S-Right C-S-Up C-S-Down; do
    assert_eq "" "$(prefix_binding "${prefix_keys}" "${key}")" "<3.8: Prefix + ${key} is not bound"
  done

  move_keys="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" list-keys -T move 2>/dev/null || true)"
  assert_eq "no" "$( [[ "${move_keys}" == *"move-pane -L 1"* ]] && echo yes || echo no )" \
    "<3.8: no -T move floating-pane bindings"
  for hook in after-select-window client-session-changed; do
    line="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" show-hooks -g "${hook}" 2>/dev/null || true)"
    assert_eq "no" "$( [[ "${line}" == *"tmux-notify --follow"* ]] && echo yes || echo no )" \
      "<3.8: no ${hook} follow hook"
  done

  src_err="$(HOME="${home}" "${TMUX_BIN}" -S "${sock}" source-file "${TMUX_CONF}" 2>&1 >/dev/null)"
  assert_eq "" "${src_err}" "<3.8: re-sourcing .tmux.conf reports no errors"

  HOME="${home}" "${TMUX_BIN}" -S "${sock}" kill-server 2>/dev/null || true
  SERVER_SOCK=""
}

main() {
  if ! command -v python3 >/dev/null 2>&1 || ! command -v "${TMUX_BIN}" >/dev/null 2>&1; then
    echo "FAIL: tmux and python3 are required" >&2
    return 1
  fi
  test_version_guard_regex
  if tmux_supports_floating; then
    write_driver_helper
    test_key_slots_and_floating_move
    test_resize_bindings_installed
    test_floating_pane_right_bottom_and_left_top_resize
    test_resize_min_clamp_tiled_safety_and_idempotent_reload
  else
    echo "SKIP: floating-pane move/resize scenarios need tmux 3.8+ ($("${TMUX_BIN}" -V)); running the <3.8 guard checks instead" >&2
    test_pre38_guard_skips_floating_bindings
  fi
  echo "tmux floating keybinding tests (${TMUX_BIN}): ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
  (( PASS_COUNT > 0 && FAIL_COUNT == 0 ))
}

main "$@"
