#!/usr/bin/env bash
# ==============================================================================
# Regression tests: Unified hidden-session convention, filtered cycling, and
# _scratch popup (Task 08)
# ==============================================================================
# Exercises against isolated TMUX_TMPDIR tmux servers (private socket,
# throwaway HOME, real PTY clients loaded with ~/.tmux.conf):
#   1. CLI validation & fail-fast error handling in tmux-cycle-session.sh
#   2. ~/.tmux.conf bindings for M-PPage, M-NPage, and Prefix + N (_scratch)
#   3. Filtered forward/backward cycling skipping ^_ and @hidden=1 sessions
#      while keeping mid-underscore, spaces, and @hidden=0 sessions visible
#   4. Wrap-around at list boundaries and recovery from inside hidden sessions
#   5. End-to-end M-NPage / M-PPage keybindings via PTY
#   6. Multi-client isolation (switching one client leaves sibling untouched,
#      even when TMUX_PANE points to another session)
#   7. Boundary cases: single visible session and zero visible sessions
#   8. Prefix + N popup creates _scratch with @hidden=1, attaches, and toggles
#      closed via detach-client while preserving _scratch in background
#   9. tmux-session-switcher.sh clean exit when all sessions are hidden
#
# Usage Example:
#   bash ~/scripts/tests/test_tmux_hidden_sessions.sh
#   TMUX_BIN=/usr/bin/tmux bash ~/scripts/tests/test_tmux_hidden_sessions.sh
# ==============================================================================

set -uo pipefail

TMUX_BIN="${TMUX_BIN:-tmux}"
TMUX_CONF="${TMUX_CONF:-${HOME}/.tmux.conf}"
CYCLE_SCRIPT="${CYCLE_SCRIPT:-${HOME}/scripts/tmux-cycle-session.sh}"
SWITCHER_SCRIPT="${SWITCHER_SCRIPT:-${HOME}/scripts/tmux-session-switcher.sh}"
PASS_COUNT=0
FAIL_COUNT=0
REAL_HOME="${HOME}"
unset TMUX TMUX_PANE

TEST_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/test_tmux_hidden_sessions_XXXXXX")"
# tmux puts its socket at $TMUX_TMPDIR/tmux-<uid>/default, and a socket path must
# fit in 104 bytes on macOS (108 on Linux). macOS's per-user $TMPDIR (realpath
# /private/var/folders/...) leaves too little room for that, so the TMUX_TMPDIR
# dirs live under a short /tmp root instead.
SOCK_ROOT="$(mktemp -d /tmp/tmux-hs.XXXXXX)"
ACTIVE_TMUX_TMPDIRS=()

cleanup_suite() {
  local td
  if (( ${#ACTIVE_TMUX_TMPDIRS[@]} > 0 )); then
    for td in "${ACTIVE_TMUX_TMPDIRS[@]}"; do
      TMUX_TMPDIR="${td}" "${TMUX_BIN}" kill-server 2>/dev/null || true
    done
  fi
  rm -rf "${TEST_ROOT}" "${SOCK_ROOT}" 2>/dev/null || true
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

assert_contains() {
  local haystack="$1"
  local needle="$2"
  local msg="$3"
  if [[ "${haystack}" == *"${needle}"* ]]; then
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "FAIL: ${msg} (expected substring '${needle}' in '${haystack}')" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

make_fake_home() {
  local home
  home="$(mktemp -d "${TEST_ROOT}/home_XXXXXX")"
  mkdir -p "${home}/scripts"
  ln -s "${CYCLE_SCRIPT}" "${home}/scripts/tmux-cycle-session.sh"
  ln -s "${SWITCHER_SCRIPT}" "${home}/scripts/tmux-session-switcher.sh"
  if [[ -e "${REAL_HOME}/bin" ]]; then
    ln -s "${REAL_HOME}/bin" "${home}/bin"
  fi
  if [[ -e "${REAL_HOME}/.tmux.conf.local" ]]; then
    ln -s "${REAL_HOME}/.tmux.conf.local" "${home}/.tmux.conf.local"
  fi
  echo "${home}"
}

test_cli_argument_validation() {
  local rc out empty_td
  empty_td="$(mktemp -d "${SOCK_ROOT}/empty_XXXXXX")"

  out="$("${CYCLE_SCRIPT}" 2>&1)"; rc=$?
  assert_eq "2" "${rc}" "missing direction exits 2"
  assert_contains "${out}" "Usage:" "missing direction prints usage"

  out="$("${CYCLE_SCRIPT}" sideways 2>&1)"; rc=$?
  assert_eq "2" "${rc}" "invalid direction exits 2"
  assert_contains "${out}" "invalid direction" "invalid direction prints contextual error"

  out="$("${CYCLE_SCRIPT}" next /dev/pts/1 extra 2>&1)"; rc=$?
  assert_eq "2" "${rc}" "too many arguments exits 2"
  assert_contains "${out}" "Usage:" "too many arguments prints usage"

  out="$("${CYCLE_SCRIPT}" next "" 2>&1)"; rc=$?
  assert_eq "2" "${rc}" "empty client_name in cycle script exits 2"
  assert_contains "${out}" "client_name must not be empty" "empty client_name logs contextual error"

  out="$(TMUX_TMPDIR="${empty_td}" "${CYCLE_SCRIPT}" next 2>&1)"; rc=$?
  assert_eq "1" "${rc}" "missing tmux server fails fast with exit 1"
  assert_contains "${out}" "failed to determine current session" "missing tmux server logs diagnostic error"

  # Detached server (0 attached clients): fails fast with clear diagnostic.
  local detached_td
  detached_td="$(mktemp -d "${SOCK_ROOT}/detached_XXXXXX")"
  ACTIVE_TMUX_TMPDIRS+=("${detached_td}")
  TMUX_TMPDIR="${detached_td}" "${TMUX_BIN}" -f /dev/null new-session -d -s solo
  out="$(TMUX_TMPDIR="${detached_td}" "${CYCLE_SCRIPT}" next 2>&1)"; rc=$?
  assert_eq "1" "${rc}" "detached server without client fails fast with exit 1"
  assert_contains "${out}" "no attached tmux client found" "detached server logs no-client error"

  out="$(TMUX_TMPDIR="${detached_td}" "${CYCLE_SCRIPT}" next /dev/pts/99999 2>&1)"; rc=$?
  assert_eq "1" "${rc}" "unknown client name fails fast with exit 1"
  assert_contains "${out}" "target client not found" "unknown client logs client-not-found error"

  # Switcher CLI argument & fail-fast tmux error handling.
  out="$("${SWITCHER_SCRIPT}" "" 2>&1)"; rc=$?
  assert_eq "2" "${rc}" "switcher empty client_name exits 2"
  assert_contains "${out}" "client_name must not be empty" "switcher empty client_name logs contextual error"

  out="$("${SWITCHER_SCRIPT}" /dev/pts/1 extra 2>&1)"; rc=$?
  assert_eq "2" "${rc}" "switcher too many arguments exits 2"
  assert_contains "${out}" "Usage:" "switcher too many arguments prints usage"

  out="$(TMUX_TMPDIR="${empty_td}" "${SWITCHER_SCRIPT}" 2>&1)"; rc=$?
  assert_eq "1" "${rc}" "switcher fails fast with exit 1 when tmux server is down"
  assert_contains "${out}" "failed to query current tmux session" "switcher logs diagnostic error when tmux is down"

  out="$(TMUX_TMPDIR="${detached_td}" "${SWITCHER_SCRIPT}" /dev/pts/99999 2>&1)"; rc=$?
  assert_eq "1" "${rc}" "switcher fails fast with exit 1 on unknown client"
  assert_contains "${out}" "target client not found" "switcher logs client-not-found error"
}

write_pty_driver() {
  cat > "${TEST_ROOT}/driver.py" <<'PYEOF'
import fcntl
import json
import os
import pty
import select
import struct
import subprocess
import sys
import termios
import time

tmux_bin = sys.argv[1]
tmux_conf = sys.argv[2]
fake_home = sys.argv[3]
tmux_tmpdir = sys.argv[4]
cycle_script = sys.argv[5]
switcher_script = sys.argv[6]
mode = sys.argv[7]

base_env = os.environ.copy()
base_env.pop("TMUX", None)
base_env.pop("TMUX_PANE", None)
base_env["HOME"] = fake_home
base_env["TMUX_TMPDIR"] = tmux_tmpdir
base_env["TERM"] = "xterm-256color"


def tmux(*args, env=None):
  return subprocess.run(
      [tmux_bin, *args],
      capture_output=True,
      text=True,
      env=env or base_env,
  )


def run_cycle(*args, env=None):
  return subprocess.run(
      [cycle_script, *args],
      capture_output=True,
      text=True,
      env=env or base_env,
  )


def spawn_client(session_args):
  master, slave = pty.openpty()
  fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 35, 120, 0, 0))
  proc = subprocess.Popen(
      [tmux_bin, *session_args],
      stdin=slave,
      stdout=slave,
      stderr=slave,
      env=base_env,
      close_fds=True,
  )
  os.close(slave)
  return master, proc


def drain(master, duration=0.12):
  out = b""
  deadline = time.monotonic() + duration
  while time.monotonic() < deadline:
    if select.select([master], [], [], 0.02)[0]:
      try:
        chunk = os.read(master, 65536)
      except OSError:
        break
      if not chunk:
        break
      out += chunk
  return out


def wait_for_clients(expected_count, master, timeout=4.0):
  deadline = time.monotonic() + timeout
  while time.monotonic() < deadline:
    lines = [
        ln for ln in tmux("list-clients", "-F", "#{client_name}|#{client_session}").stdout.splitlines()
        if ln.strip()
    ]
    if len(lines) >= expected_count:
      return lines
    drain(master, 0.05)
  return []


def client_session(client_name):
  out = tmux("list-clients", "-F", "#{client_name}\t#{client_session}").stdout
  for ln in out.splitlines():
    if "\t" in ln:
      cname, csess = ln.split("\t", 1)
      if cname == client_name:
        return csess
  return ""


def wait_for_session_change(client_name, expected, master, timeout=3.0):
  deadline = time.monotonic() + timeout
  last = ""
  while time.monotonic() < deadline:
    drain(master, 0.04)
    last = client_session(client_name)
    if last == expected:
      return last
  return last


def check(results, name, expected, actual):
  results.append({"name": name, "expected": str(expected), "actual": str(actual)})


results = []
procs = []
masters = []

try:
  if mode == "full":
    m1, p1 = spawn_client(["-f", tmux_conf, "new-session", "-s", "alpha"])
    masters.append(m1)
    procs.append(p1)
    clients = wait_for_clients(1, m1)
    if not clients:
      print(json.dumps({"error": "primary client failed to attach"}))
      sys.exit(1)
    c1 = clients[0].split("|", 1)[0]

    # Verify bindings installed by ~/.tmux.conf.
    root_keys = tmux("list-keys", "-T", "root").stdout
    prefix_keys = tmux("list-keys", "-T", "prefix").stdout
    check(
        results,
        "M-PPage bound to tmux-cycle-session.sh prev",
        True,
        any(" M-PPage " in ln and "tmux-cycle-session.sh" in ln and " prev " in ln for ln in root_keys.splitlines()),
    )
    check(
        results,
        "M-NPage bound to tmux-cycle-session.sh next",
        True,
        any(" M-NPage " in ln and "tmux-cycle-session.sh" in ln and " next " in ln for ln in root_keys.splitlines()),
    )
    check(
        results,
        "Prefix+N bound to _scratch with @hidden 1",
        True,
        any(" N " in ln and "_scratch" in ln and "@hidden 1" in ln for ln in prefix_keys.splitlines()),
    )

    # Create mixed visible & hidden sessions covering every rule branch.
    for name in [
        "_a_prefix",
        "_cider",
        "_jetski_dash",
        "_jetski_sidebar_tab1",
        "_z_prefix",
        "alpha_2",
        "beta",
        "mid_tagged",
        "my work",
        "z_tagged",
    ]:
      tmux("new-session", "-d", "-s", name)

    tmux("set-option", "-t", "=mid_tagged:", "@hidden", "1")
    tmux("set-option", "-t", "=z_tagged:", "@hidden", "1")
    tmux("set-option", "-t", "=beta:", "@hidden", "0")

    # 1. Forward cycle through visible sessions (alpha -> alpha_2 -> beta -> my work -> alpha).
    for expected in ["alpha_2", "beta", "my work", "alpha"]:
      r = run_cycle("next", c1)
      check(results, f"next -> {expected} (rc=0)", 0, r.returncode)
      check(results, f"next -> {expected}", expected, client_session(c1))

    # 2. Backward cycle through visible sessions (alpha -> my work -> beta -> alpha_2 -> alpha).
    for expected in ["my work", "beta", "alpha_2", "alpha"]:
      r = run_cycle("prev", c1)
      check(results, f"prev -> {expected} (rc=0)", 0, r.returncode)
      check(results, f"prev -> {expected}", expected, client_session(c1))

    # 3. Direct invocation without explicit client_name argument.
    r = run_cycle("next")
    check(results, "next without client_name exits 0", 0, r.returncode)
    check(results, "next without client_name moves alpha -> alpha_2", "alpha_2", client_session(c1))
    tmux("switch-client", "-c", c1, "-t", "=alpha:")

    # 4. Recovery from inside ^_ hidden session (_cider).
    tmux("switch-client", "-c", c1, "-t", "=_cider:")
    r = run_cycle("next", c1)
    check(results, "from _cider: next jumps to first visible (alpha)", "alpha", client_session(c1))

    tmux("switch-client", "-c", c1, "-t", "=_cider:")
    r = run_cycle("prev", c1)
    check(results, "from _cider: prev jumps to last visible (my work)", "my work", client_session(c1))

    # 5. Recovery from inside @hidden=1 hidden session (mid_tagged).
    tmux("switch-client", "-c", c1, "-t", "=mid_tagged:")
    r = run_cycle("next", c1)
    check(results, "from mid_tagged (@hidden=1): next jumps to first visible (alpha)", "alpha", client_session(c1))

    tmux("switch-client", "-c", c1, "-t", "=mid_tagged:")
    r = run_cycle("prev", c1)
    check(results, "from mid_tagged (@hidden=1): prev jumps to last visible (my work)", "my work", client_session(c1))

    # 6. End-to-end M-NPage (\x1b[6;3~) and M-PPage (\x1b[5;3~) via PTY.
    tmux("switch-client", "-c", c1, "-t", "=alpha:")
    drain(m1, 0.1)
    os.write(m1, b"\x1b[6;3~")
    check(results, "PTY M-NPage moves alpha -> alpha_2", "alpha_2", wait_for_session_change(c1, "alpha_2", m1))

    os.write(m1, b"\x1b[6;3~")
    check(results, "PTY M-NPage moves alpha_2 -> beta", "beta", wait_for_session_change(c1, "beta", m1))

    os.write(m1, b"\x1b[6;3~")
    check(results, "PTY M-NPage skips mid_tagged -> my work", "my work", wait_for_session_change(c1, "my work", m1))

    os.write(m1, b"\x1b[6;3~")
    check(results, "PTY M-NPage wraps my work -> alpha", "alpha", wait_for_session_change(c1, "alpha", m1))

    os.write(m1, b"\x1b[5;3~")
    check(results, "PTY M-PPage wraps alpha -> my work", "my work", wait_for_session_change(c1, "my work", m1))

    os.write(m1, b"\x1b[5;3~")
    check(results, "PTY M-PPage skips mid_tagged -> beta", "beta", wait_for_session_change(c1, "beta", m1))

    # 7. Multi-client isolation with poisoned TMUX_PANE pointing to another session.
    tmux("switch-client", "-c", c1, "-t", "=alpha:")
    m2, p2 = spawn_client(["attach-session", "-t", "=beta:"])
    masters.append(m2)
    procs.append(p2)
    clients2 = wait_for_clients(2, m2)
    c2 = [ln.split("|", 1)[0] for ln in clients2 if ln.split("|", 1)[0] != c1][0]
    beta_pane = tmux("display-message", "-t", "=beta:", "-p", "#{pane_id}").stdout.strip()
    poisoned_env = base_env.copy()
    poisoned_env["TMUX_PANE"] = beta_pane
    r = run_cycle("next", c1, env=poisoned_env)
    check(results, "multi-client next on c1 exits 0", 0, r.returncode)
    check(results, "multi-client next moves c1 from alpha -> alpha_2 despite TMUX_PANE in beta", "alpha_2", client_session(c1))
    check(results, "multi-client next leaves sibling c2 untouched on beta", "beta", client_session(c2))

    # Close c2 before testing Prefix + N popup on c1.
    tmux("detach-client", "-t", c2)
    drain(m2, 0.1)

    # 8. Prefix + N creates _scratch with @hidden=1, opens popup, and toggles closed.
    tmux("switch-client", "-c", c1, "-t", "=alpha:")
    drain(m1, 0.1)
    check(results, "_scratch does not exist before Prefix+N", 1, tmux("has-session", "-t", "=_scratch").returncode)

    # Send Prefix (C-a) + N to open _scratch popup.
    os.write(m1, b"\x01N")
    scratch_created = False
    deadline = time.monotonic() + 4.0
    while time.monotonic() < deadline:
      drain(m1, 0.08)
      if tmux("has-session", "-t", "=_scratch").returncode == 0:
        clients_on_scratch = tmux("list-clients", "-t", "=_scratch:", "-F", "#{client_name}").stdout.strip()
        if clients_on_scratch:
          scratch_created = True
          break
    check(results, "Prefix+N creates and attaches _scratch popup", True, scratch_created)
    hidden_val = tmux("show-option", "-t", "=_scratch:", "-qv", "@hidden").stdout.strip()
    check(results, "Prefix+N sets @hidden=1 on _scratch", "1", hidden_val)

    # Send Prefix (C-a) + N again inside popup to detach cleanly.
    os.write(m1, b"\x01N")
    popup_detached = False
    deadline = time.monotonic() + 4.0
    while time.monotonic() < deadline:
      drain(m1, 0.08)
      clients_on_scratch = tmux("list-clients", "-t", "=_scratch:", "-F", "#{client_name}").stdout.strip()
      if not clients_on_scratch:
        popup_detached = True
        break
    check(results, "second Prefix+N detaches _scratch popup cleanly", True, popup_detached)
    check(results, "_scratch session persists after popup detach", 0, tmux("has-session", "-t", "=_scratch").returncode)
    check(results, "outer client remains on alpha after _scratch detach", "alpha", client_session(c1))

    # Clear @hidden manually and re-open Prefix+N to verify idempotent reuse & re-tagging.
    scratch_id_before = tmux("display-message", "-t", "=_scratch:", "-p", "#{session_id}").stdout.strip()
    tmux("set-option", "-u", "-t", "=_scratch:", "@hidden")
    os.write(m1, b"\x01N")
    reattached = False
    deadline = time.monotonic() + 4.0
    while time.monotonic() < deadline:
      drain(m1, 0.08)
      if tmux("list-clients", "-t", "=_scratch:", "-F", "#{client_name}").stdout.strip():
        reattached = True
        break
    check(results, "Prefix+N reattaches existing _scratch popup", True, reattached)
    scratch_id_after = tmux("display-message", "-t", "=_scratch:", "-p", "#{session_id}").stdout.strip()
    check(results, "Prefix+N reuses existing _scratch session id", scratch_id_before, scratch_id_after)
    check(results, "Prefix+N re-applies @hidden=1 idempotently on reuse", "1", tmux("show-option", "-t", "=_scratch:", "-qv", "@hidden").stdout.strip())
    os.write(m1, b"\x01N")
    deadline = time.monotonic() + 4.0
    while time.monotonic() < deadline:
      drain(m1, 0.08)
      if not tmux("list-clients", "-t", "=_scratch:", "-F", "#{client_name}").stdout.strip():
        break

    # Confirm cycling still skips newly created _scratch.
    os.write(m1, b"\x1b[6;3~")
    check(results, "M-NPage skips _scratch after creation", "alpha_2", wait_for_session_change(c1, "alpha_2", m1))

  elif mode == "single_visible":
    m1, p1 = spawn_client(["-f", "/dev/null", "new-session", "-s", "only_vis"])
    masters.append(m1)
    procs.append(p1)
    clients = wait_for_clients(1, m1)
    c1 = clients[0].split("|", 1)[0]
    tmux("new-session", "-d", "-s", "_only_hid")
    tmux("new-session", "-d", "-s", "tagged_hid")
    tmux("set-option", "-t", "=tagged_hid:", "@hidden", "1")

    for direction in ["next", "prev"]:
      r = run_cycle(direction, c1)
      check(results, f"single visible: {direction} on only_vis exits 0", 0, r.returncode)
      check(results, f"single visible: {direction} stays on only_vis", "only_vis", client_session(c1))

    for hidden_sess in ["_only_hid", "tagged_hid"]:
      for direction in ["next", "prev"]:
        tmux("switch-client", "-c", c1, "-t", f"={hidden_sess}:")
        r = run_cycle(direction, c1)
        check(results, f"single visible from {hidden_sess}: {direction} exits 0", 0, r.returncode)
        check(results, f"single visible from {hidden_sess}: {direction} jumps to only_vis", "only_vis", client_session(c1))

  elif mode == "zero_visible":
    m1, p1 = spawn_client(["-f", "/dev/null", "new-session", "-s", "_only_hidden"])
    masters.append(m1)
    procs.append(p1)
    clients = wait_for_clients(1, m1)
    c1 = clients[0].split("|", 1)[0]
    tmux("new-session", "-d", "-s", "tagged_only")
    tmux("set-option", "-t", "=tagged_only:", "@hidden", "1")

    for direction in ["next", "prev"]:
      r = run_cycle(direction, c1)
      check(results, f"zero visible: {direction} exits 0 cleanly", 0, r.returncode)
      check(results, f"zero visible: {direction} leaves client on _only_hidden", "_only_hidden", client_session(c1))

    # Also verify tmux-session-switcher.sh exits cleanly when all sessions are hidden.
    sw = subprocess.run([switcher_script], capture_output=True, text=True, env=base_env)
    check(results, "tmux-session-switcher exits 0 when all sessions are hidden", 0, sw.returncode)
    sw_c = subprocess.run([switcher_script, c1], capture_output=True, text=True, env=base_env)
    check(results, "tmux-session-switcher with client_name exits 0 when all sessions are hidden", 0, sw_c.returncode)

  elif mode == "tricky_names":
    m1, p1 = spawn_client(["-f", "/dev/null", "new-session", "-s", "alpha"])
    masters.append(m1)
    procs.append(p1)
    clients = wait_for_clients(1, m1)
    c1 = clients[0].split("|", 1)[0]

    tricky_visible = [
        "$dollar",
        "-dash",
        " lead",
        "trail ",
        "a'quote",
        'b"dquote',
        "a+b[0]*",
        "0",
    ]
    tricky_hidden = ["_", "_ ", "_-dash", "h_tag", " -htag"]
    for s in tricky_visible + tricky_hidden:
      tmux("new-session", "-d", "-s", s)
    tmux("set-option", "-t", "=h_tag:", "@hidden", "1")
    tmux("set-option", "-t", "= -htag:", "@hidden", "1")

    expected_visible = set(["alpha"] + tricky_visible)
    visited_next = []
    for i in range(len(expected_visible)):
      r = run_cycle("next", c1)
      check(results, f"tricky_names next step {i} rc=0", 0, r.returncode)
      visited_next.append(client_session(c1))
    check(results, "tricky_names next visits all visible sessions", True, set(visited_next) == expected_visible)
    check(results, "tricky_names next visits zero hidden sessions", True, not any(h in visited_next for h in tricky_hidden))
    check(results, "tricky_names next wraps back to alpha", "alpha", visited_next[-1])

    visited_prev = []
    for i in range(len(expected_visible)):
      r = run_cycle("prev", c1)
      check(results, f"tricky_names prev step {i} rc=0", 0, r.returncode)
      visited_prev.append(client_session(c1))
    check(results, "tricky_names prev visits all visible sessions", True, set(visited_prev) == expected_visible)
    check(results, "tricky_names prev visits zero hidden sessions", True, not any(h in visited_prev for h in tricky_hidden))
    check(results, "tricky_names prev wraps back to alpha", "alpha", visited_prev[-1])

  elif mode == "multi_client_switcher":
    m1, p1 = spawn_client(["-f", tmux_conf, "new-session", "-s", "alpha"])
    masters.append(m1)
    procs.append(p1)
    clients1 = wait_for_clients(1, m1)
    c1 = clients1[0].split("|", 1)[0]
    tmux("new-session", "-d", "-s", "beta")
    tmux("new-session", "-d", "-s", "gamma")
    tmux("new-session", "-d", "-s", "_hidden_multi")

    m2, p2 = spawn_client(["attach-session", "-t", "=gamma:"])
    masters.append(m2)
    procs.append(p2)
    clients2 = wait_for_clients(2, m2)
    c2 = [ln.split("|", 1)[0] for ln in clients2 if ln.split("|", 1)[0] != c1][0]

    # Generate activity on c2 so c2 is the most recently active client, then
    # open Prefix + C-j on c1 (alpha) and keep typing on c2 while popup is open.
    os.write(m2, b" ")
    drain(m2, 0.15)
    os.write(m1, b"\x01\x0a")
    drain(m1, 0.7)
    os.write(m2, b" ")
    drain(m2, 0.15)
    os.write(m1, b"\x1b[B")  # Down: alpha -> beta
    drain(m1, 0.3)
    os.write(m1, b"\r")      # Enter
    check(results, "multi-client switcher moves c1 from alpha -> beta", "beta", wait_for_session_change(c1, "beta", m1))
    check(results, "multi-client switcher leaves active sibling c2 untouched on gamma", "gamma", client_session(c2))

    # Open Prefix + C-j on c1 (now on beta) while c2 is active on gamma, and press
    # Enter immediately: initial cursor must target c1's session (beta), not c2's.
    os.write(m2, b" ")
    drain(m2, 0.15)
    os.write(m1, b"\x01\x0a")
    drain(m1, 0.7)
    os.write(m1, b"\r")
    drain(m1, 0.4)
    check(results, "multi-client switcher initial cursor stays on c1 session (beta)", "beta", client_session(c1))
    check(results, "multi-client switcher Enter-only leaves sibling c2 on gamma", "gamma", client_session(c2))

  print(json.dumps({"results": results}))
finally:
  tmux("kill-server")
  for proc in procs:
    try:
      proc.terminate()
      proc.wait(timeout=2)
    except Exception:
      proc.kill()
  for m in masters:
    try:
      os.close(m)
    except OSError:
      pass
PYEOF
}

run_pty_mode() {
  local mode="$1"
  local home td output parsed name expected actual
  home="$(make_fake_home)"
  td="$(mktemp -d "${SOCK_ROOT}/${mode}_XXXXXX")"
  ACTIVE_TMUX_TMPDIRS+=("${td}")

  output="$(python3 "${TEST_ROOT}/driver.py" "${TMUX_BIN}" "${TMUX_CONF}" "${home}" "${td}" "${CYCLE_SCRIPT}" "${SWITCHER_SCRIPT}" "${mode}")"
  if [[ -z "${output}" ]]; then
    assert_eq "json output" "" "driver (${mode}) produced output"
    return
  fi

  parsed="$(python3 "${TEST_ROOT}/parse_results.py" <<< "${output}")"
  if [[ -z "${parsed}" ]]; then
    assert_eq "parsed output" "" "driver (${mode}) output parsed cleanly"
    return
  fi

  while IFS=$'\t' read -r name expected actual; do
    assert_eq "${expected}" "${actual}" "${name}"
  done <<< "${parsed}"
}

write_parser() {
  cat > "${TEST_ROOT}/parse_results.py" <<'PYEOF'
import json
import sys

data = json.loads(sys.stdin.read())
if "error" in data:
  print(f"driver error\tok\t{data['error']}")
  sys.exit(0)
for r in data["results"]:
  print(f"{r['name']}\t{r['expected']}\t{r['actual']}")
PYEOF
}

main() {
  if ! command -v python3 >/dev/null 2>&1 || ! command -v "${TMUX_BIN}" >/dev/null 2>&1; then
    echo "FAIL: tmux and python3 are required" >&2
    return 1
  fi
  test_cli_argument_validation
  write_pty_driver
  write_parser
  run_pty_mode "full"
  run_pty_mode "single_visible"
  run_pty_mode "zero_visible"
  run_pty_mode "tricky_names"
  run_pty_mode "multi_client_switcher"
  echo "tmux hidden-session convention tests (${TMUX_BIN}): ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
  (( PASS_COUNT > 0 && FAIL_COUNT == 0 ))
}

main "$@"
