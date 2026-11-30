#!/usr/bin/env bash
# ==============================================================================
# Regression tests: ~/bin/fif (migrated from ~/.bash_functions)
# ==============================================================================
# Exercises ~/bin/fif end-to-end against real fzf, ripgrep, rg-file, and sponge
# inside isolated temp workspaces and a Python PTY driver:
#   1. Migration & shell checks (executable, syntax, removed from .bash_functions, --help)
#   2. Missing-dependency error reporting (rg, fzf, sponge, rg-file)
#   3. Stdin ingestion (directory expansion, deduplication, no trailing newline, empty stdin)
#   4. Interactive RG search, initial query arg, Enter selection, Esc cancellation
#   5. Multi-stage narrowing (Ctrl-Space) & undo-filter (Ctrl-Delete + root safety)
#   6. Mode switching (Ctrl-F FZF filename mode <-> Ctrl-R RG content mode) & query restore
#   7. External actions: Ctrl-O (emacs-client) and Ctrl-/ (tmux batcat popup)
#   8. Temp directory cleanup (zero leaked TMPDIR/fif.* dirs) & DEBUG=1 stderr isolation
#
# Usage:
#   bash ~/scripts/tests/test_fif.sh
# ==============================================================================

set -uo pipefail

REPO_ROOT="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.." && pwd)"
FIF_BIN="${FIF_BIN:-${REPO_ROOT}/bin/fif}"
BASH_FUNCTIONS="${BASH_FUNCTIONS:-${REPO_ROOT}/.bash_functions}"
PASS_COUNT=0
FAIL_COUNT=0

TEST_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/test_fif_XXXXXX")"
cleanup_suite() {
  rm -rf -- "${TEST_ROOT}" 2>/dev/null || true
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
  local needle="$1"
  local haystack="$2"
  local msg="$3"
  if [[ "${haystack}" == *"${needle}"* ]]; then
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "FAIL: ${msg} (expected substring='${needle}', actual='${haystack}')" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

test_migration_and_cli() {
  assert_eq "yes" "$( [[ -x "${FIF_BIN}" ]] && echo yes || echo no )" "bin/fif exists and is executable"

  bash -n "${FIF_BIN}"
  assert_eq "0" "$?" "bin/fif passes bash -n syntax check"

  bash -n "${BASH_FUNCTIONS}"
  assert_eq "0" "$?" ".bash_functions passes bash -n syntax check"

  local fn_defined
  fn_defined="$(bash -c 'source "$1" 2>/dev/null; declare -F fif >/dev/null && echo yes || echo no' _ "${BASH_FUNCTIONS}")"
  assert_eq "no" "${fn_defined}" "fif is no longer defined as a function in .bash_functions"

  local resolved_type resolved_path
  resolved_type="$(PATH="${REPO_ROOT}/bin:${PATH}" bash -c 'source "$1" 2>/dev/null; type -t fif' _ "${BASH_FUNCTIONS}")"
  resolved_path="$(PATH="${REPO_ROOT}/bin:${PATH}" bash -c 'source "$1" 2>/dev/null; type -P fif' _ "${BASH_FUNCTIONS}")"
  assert_eq "file" "${resolved_type}" "fif resolves as an executable file after sourcing .bash_functions"
  assert_eq "${FIF_BIN}" "${resolved_path}" "fif resolves to ${FIF_BIN}"

  local help_out help_rc=0
  help_out="$("${FIF_BIN}" --help 2>&1)" || help_rc=$?
  assert_eq "0" "${help_rc}" "fif --help exits 0"
  assert_contains "Usage:" "${help_out}" "fif --help prints Usage"
  assert_contains "Ctrl-Space" "${help_out}" "fif --help documents Ctrl-Space"
  assert_contains "--no-emoji" "${help_out}" "fif --help documents --no-emoji"
  assert_contains "TERM_EMOJI" "${help_out}" "fif --help documents TERM_EMOJI"
}

make_path_without() {
  local omit="$1"
  local dir
  dir="$(mktemp -d "${TEST_ROOT}/path_no_${omit}_XXXXXX")"
  local cmd target
  for cmd in bash cat cp dirname find fzf head ln mktemp printf pwd rg rg-file rm sleep sort sponge tail tput wc; do
    [[ "${cmd}" == "${omit}" ]] && continue
    target="$(command -v "${cmd}" 2>/dev/null || true)"
    if [[ -n "${target}" ]]; then
      ln -sf "${target}" "${dir}/${cmd}"
    fi
  done
  echo "${dir}"
}

test_missing_dependencies() {
  local p out rc

  p="$(make_path_without rg)"
  rc=0
  out="$(PATH="${p}" "${FIF_BIN}" </dev/null 2>&1)" || rc=$?
  assert_eq "1" "${rc}" "missing rg exits 1"
  assert_contains "Ripgrep required" "${out}" "missing rg reports Ripgrep required"

  p="$(make_path_without fzf)"
  rc=0
  out="$(PATH="${p}" "${FIF_BIN}" </dev/null 2>&1)" || rc=$?
  assert_eq "1" "${rc}" "missing fzf exits 1"
  assert_contains "Fzf required" "${out}" "missing fzf reports Fzf required"

  p="$(make_path_without sponge)"
  rc=0
  out="$(PATH="${p}" "${FIF_BIN}" </dev/null 2>&1)" || rc=$?
  assert_eq "1" "${rc}" "missing sponge exits 1"
  assert_contains "Sponge required" "${out}" "missing sponge reports Sponge required"

  # Copy fif into an isolated directory without rg-file alongside it
  p="$(make_path_without rg-file)"
  local iso_dir
  iso_dir="$(mktemp -d "${TEST_ROOT}/iso_fif_XXXXXX")"
  cp "${FIF_BIN}" "${iso_dir}/fif"
  chmod +x "${iso_dir}/fif"
  rc=0
  out="$(PATH="${p}" "${iso_dir}/fif" </dev/null 2>&1)" || rc=$?
  assert_eq "1" "${rc}" "missing rg-file exits 1"
  assert_contains "rg-file required" "${out}" "missing rg-file reports rg-file required"
}

check_emoji_probe() {
  local expected="$1"
  local msg="$2"
  shift 2
  local actual
  actual="$(env -i PATH="/usr/local/bin:/usr/bin:/bin" "$@" bash -c 'source "$1"; supports_emoji && echo emoji || echo ascii' _ "${FIF_BIN}")"
  assert_eq "${expected}" "${actual}" "${msg}"
}

test_emoji_capability_detection() {
  # General TERM_EMOJI overrides win regardless of terminal/locale (case-insensitive)
  local val
  for val in 1 true TRUE yes on emoji; do
    check_emoji_probe "emoji" "TERM_EMOJI=${val} overrides dumb/C locale" \
      TERM_EMOJI="${val}" TERM=dumb LC_ALL=C
  done
  for val in 0 false FALSE no off ascii; do
    check_emoji_probe "ascii" "TERM_EMOJI=${val} overrides kitty/UTF-8" \
      TERM_EMOJI="${val}" TERM=xterm-kitty KITTY_WINDOW_ID=1 COLORTERM=truecolor LANG=en_US.UTF-8
  done
  check_emoji_probe "emoji" "TERM_EMOJI=auto falls through to kitty detection" \
    TERM_EMOJI=auto TERM=xterm-kitty LANG=en_US.UTF-8
  check_emoji_probe "ascii" "TERM_EMOJI=auto falls through to dumb fallback" \
    TERM_EMOJI=auto TERM=dumb LANG=en_US.UTF-8

  # Non-UTF-8 locale forces ASCII even with modern terminal vars
  check_emoji_probe "ascii" "LC_ALL=C falls back to ASCII even in kitty" \
    TERM=xterm-kitty KITTY_WINDOW_ID=1 COLORTERM=truecolor LC_ALL=C

  # Legacy / non-emoji terminals fall back to ASCII even under UTF-8
  check_emoji_probe "ascii" "TERM=linux falls back to ASCII" \
    TERM=linux COLORTERM=truecolor LANG=en_US.UTF-8
  check_emoji_probe "ascii" "TERM=dumb falls back to ASCII" \
    TERM=dumb COLORTERM=truecolor LANG=en_US.UTF-8
  check_emoji_probe "ascii" "TERM=vt100 falls back to ASCII" \
    TERM=vt100 LANG=en_US.UTF-8
  check_emoji_probe "ascii" "bare xterm-256color without modern signals falls back to ASCII" \
    TERM=xterm-256color LANG=en_US.UTF-8

  # Modern UTF-8 terminals enable emoji
  check_emoji_probe "emoji" "xterm-kitty + UTF-8 enables emoji" \
    TERM=xterm-kitty LANG=en_US.UTF-8
  check_emoji_probe "emoji" "KITTY_WINDOW_ID + UTF-8 enables emoji" \
    TERM=tmux-256color KITTY_WINDOW_ID=1 LANG=en_US.UTF-8
  check_emoji_probe "emoji" "WEZTERM_PANE + UTF-8 enables emoji" \
    TERM=tmux-256color WEZTERM_PANE=0 LANG=en_US.UTF-8
  check_emoji_probe "emoji" "COLORTERM=truecolor + UTF-8 enables emoji" \
    TERM=xterm-256color COLORTERM=truecolor LANG=en_US.UTF-8

  # Inside tmux (SSH/mosh without COLORTERM), inspect client capabilities via tmux
  local mock_tmux_dir="${TEST_ROOT}/mock_tmux_caps"
  mkdir -p "${mock_tmux_dir}"
  cat > "${mock_tmux_dir}/tmux" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "${MOCK_TMUX_CLIENT_INFO}"
EOF
  chmod +x "${mock_tmux_dir}/tmux"

  local actual
  actual="$(env -i PATH="${mock_tmux_dir}:/usr/bin:/bin" TERM=tmux-256color TMUX=/tmp/fake,1,0 \
    LANG=en_US.UTF-8 MOCK_TMUX_CLIENT_INFO='1|xterm-kitty|256,RGB,extkeys' \
    bash -c 'source "$1"; supports_emoji && echo emoji || echo ascii' _ "${FIF_BIN}")"
  assert_eq "emoji" "${actual}" "tmux client with UTF-8 + RGB/kitty enables emoji"

  actual="$(env -i PATH="${mock_tmux_dir}:/usr/bin:/bin" TERM=tmux-256color TMUX=/tmp/fake,1,0 \
    LANG=en_US.UTF-8 MOCK_TMUX_CLIENT_INFO='0|linux|' \
    bash -c 'source "$1"; supports_emoji && echo emoji || echo ascii' _ "${FIF_BIN}")"
  assert_eq "ascii" "${actual}" "tmux client without UTF-8 falls back to ASCII"
}

run_interactive_suite() {
  local fixture_dir="${TEST_ROOT}/fixtures"
  local tmp_sub="${TEST_ROOT}/fif_tmpdir"
  local mock_bin="${TEST_ROOT}/mock_bin"
  mkdir -p "${fixture_dir}/subdir" "${tmp_sub}" "${mock_bin}"

  printf 'apple common_token\n' > "${fixture_dir}/alpha.txt"
  printf 'banana common_token unique_beta\n' > "${fixture_dir}/beta.txt"
  printf 'cherry common_token unique_gamma\n' > "${fixture_dir}/subdir/gamma.txt"
  printf 'delta_only --no-emoji\n' > "${fixture_dir}/delta.txt"
  : > "${fixture_dir}/empty.txt"

  cat > "${mock_bin}/emacs-client" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" > "${MOCK_EMACS_LOG}"
EOF
  chmod +x "${mock_bin}/emacs-client"

  cat > "${mock_bin}/tmux" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" > "${MOCK_TMUX_LOG}"
EOF
  chmod +x "${mock_bin}/tmux"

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

fif_bin, fixture_dir, tmp_sub, mock_bin, repo_bin = sys.argv[1:6]


def strip_ansi(data: bytes) -> str:
  return re.sub(
      rb"\x1b\[[0-9;?]*[a-zA-Z]|\x1b\][^\x07]*\x07|\x1b[()][AB012]",
      b"",
      data,
  ).decode("utf-8", "replace")


def run_fif(stdin_text: str, steps: list, args=None, extra_env=None, unset_env=None, prepend_mock=False):
  """Run fif attached to a controlling PTY for /dev/tty with piped stdin/stdout/stderr."""
  args = args or []
  master, slave = pty.openpty()
  fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 30, 120, 0, 0))

  env = os.environ.copy()
  env["TERM"] = "xterm-256color"
  env["TMPDIR"] = tmp_sub
  path_parts = []
  if prepend_mock:
    path_parts.append(mock_bin)
  path_parts.append(repo_bin)
  path_parts.append(env.get("PATH", ""))
  env["PATH"] = ":".join(path_parts)
  if unset_env:
    for k in unset_env:
      env.pop(k, None)
  if extra_env:
    env.update(extra_env)

  def setup_ctty():
    os.setsid()
    fcntl.ioctl(slave, termios.TIOCSCTTY, 0)

  proc = subprocess.Popen(
      [fif_bin, *args],
      stdin=subprocess.PIPE,
      stdout=subprocess.PIPE,
      stderr=subprocess.PIPE,
      cwd=fixture_dir,
      env=env,
      preexec_fn=setup_ctty,
      close_fds=True,
  )
  os.close(slave)
  os.set_blocking(master, False)

  # Feed file list on stdin and close stdin so fif finishes reading and launches fzf.
  assert proc.stdin is not None
  proc.stdin.write(stdin_text.encode("utf-8"))
  proc.stdin.close()

  tty_buf = bytearray()

  def drain(dur: float) -> str:
    chunk_all = bytearray()
    deadline = time.monotonic() + dur
    while time.monotonic() < deadline:
      if select.select([master], [], [], 0.02)[0]:
        try:
          data = os.read(master, 65536)
        except OSError:
          break
        if not data:
          break
        tty_buf.extend(data)
        chunk_all.extend(data)
    return strip_ansi(bytes(chunk_all))

  def wait_for_text(needle: str, timeout: float = 3.0) -> bool:
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
      drain(0.05)
      if needle in strip_ansi(bytes(tty_buf)):
        return True
      if proc.poll() is not None:
        return needle in strip_ansi(bytes(tty_buf))
    return False

  wait_for_text("[RG MODE]", timeout=4.0)
  drain(0.15)

  for action in steps:
    kind = action[0]
    if kind == "send":
      os.write(master, action[1])
      drain(action[2] if len(action) > 2 else 0.15)
    elif kind == "sleep":
      drain(action[1])
    elif kind == "wait":
      wait_for_text(action[1], timeout=action[2] if len(action) > 2 else 3.0)

  try:
    out_b, err_b = proc.communicate(timeout=5)
  except subprocess.TimeoutExpired:
    proc.kill()
    out_b, err_b = proc.communicate()
  finally:
    drain(0.05)
    try:
      os.close(master)
    except OSError:
      pass

  return {
      "rc": proc.returncode,
      "stdout": out_b.decode("utf-8", "replace"),
      "stderr": err_b.decode("utf-8", "replace"),
      "tty": strip_ansi(bytes(tty_buf)),
  }


def check(results, name, expected, actual):
  results.append({"name": name, "expected": str(expected), "actual": str(actual)})


def leftover_tmp_dirs() -> list[str]:
  return [e for e in os.listdir(tmp_sub) if e.startswith("fif.")]


ALL_INPUT = "alpha.txt\nbeta.txt\nsubdir\ndelta.txt\nempty.txt\n"
results = []

# 1. Directory expansion + deduplication + no trailing newline + Enter selection
r = run_fif(
    "beta.txt\nsubdir\nalpha.txt\nalpha.txt\ndelta.txt",
    [("wait", "subdir/gamma.txt", 3.0), ("send", b"\r", 0.1)],
)
check(results, "basic select exits 0", 0, r["rc"])
check(results, "basic select returns first sorted file (alpha.txt)", "alpha.txt", r["stdout"].strip())
check(results, "directory subdir expanded to subdir/gamma.txt", True, "subdir/gamma.txt" in r["tty"])
check(results, "temp dir cleaned up after Enter", [], leftover_tmp_dirs())

# 2. Cancel with Esc
r = run_fif(ALL_INPUT, [("send", b"\x1b", 0.1)])
check(results, "Esc cancel exits 130", 130, r["rc"])
check(results, "Esc cancel outputs nothing", "", r["stdout"].strip())
check(results, "temp dir cleaned up after Esc", [], leftover_tmp_dirs())

# 3. RG content search dynamically filters to matching file
r = run_fif(
    ALL_INPUT,
    [("send", b"unique_gamma", 0.65), ("send", b"\r", 0.1)],
)
check(results, "RG search exits 0", 0, r["rc"])
check(results, "RG search finds subdir/gamma.txt", "subdir/gamma.txt", r["stdout"].strip())

# 4. Initial query argument pre-filters immediately
r = run_fif(
    ALL_INPUT,
    [("wait", "beta.txt", 3.0), ("sleep", 0.2), ("send", b"\r", 0.1)],
    args=["unique_beta"],
)
check(results, "initial query exits 0", 0, r["rc"])
check(results, "initial query pre-filters to beta.txt", "beta.txt", r["stdout"].strip())

# 5. Multi-stage narrowing with Ctrl-Space (\x00)
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"common_token", 0.65),
        ("send", b"\x00", 0.35),          # Ctrl-Space: lock matches (alpha, beta, gamma)
        ("send", b"delta_only", 0.55),    # delta.txt was excluded -> should NOT match!
        ("send", b"\x15", 0.45),          # Ctrl-U: clear query
        ("send", b"unique_beta", 0.65),   # beta.txt IS in narrowed set -> matches!
        ("send", b"\r", 0.1),
    ],
)
check(results, "multi-stage Ctrl-Space exits 0", 0, r["rc"])
check(results, "multi-stage Ctrl-Space updates prompt history", True, "common_token >" in r["tty"])
check(results, "multi-stage Ctrl-Space narrows to beta.txt", "beta.txt", r["stdout"].strip())

# 6. Undo filter with Ctrl-Delete (\x1b[3;5~) restores excluded files
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"unique_beta", 0.65),
        ("send", b"\x00", 0.35),          # Ctrl-Space: narrow to beta.txt only
        ("send", b"\x1b[3;5~", 0.35),     # Ctrl-Delete: pop back to all files
        ("send", b"delta_only", 0.65),    # delta.txt should be searchable again!
        ("send", b"\r", 0.1),
    ],
)
check(results, "Ctrl-Delete undo exits 0", 0, r["rc"])
check(results, "Ctrl-Delete undo restores delta.txt", "delta.txt", r["stdout"].strip())

# 6b. Pressing Ctrl-Delete at root level does not break history or results
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"\x1b[3;5~", 0.25),
        ("send", b"\x1b[3;5~", 0.25),
        ("send", b"unique_gamma", 0.65),
        ("send", b"\r", 0.1),
    ],
)
check(results, "Ctrl-Delete at root stays safe (exits 0)", 0, r["rc"])
check(results, "Ctrl-Delete at root preserves searchable list", "subdir/gamma.txt", r["stdout"].strip())

# 7a. Switch to FZF filename mode with Ctrl-F (\x06) and match by filename
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"\x06", 0.25),          # Ctrl-F: FZF mode
        ("send", b"delta", 0.25),         # fuzzy filename match
        ("send", b"\r", 0.1),
    ],
)
check(results, "Ctrl-F FZF mode exits 0", 0, r["rc"])
check(results, "Ctrl-F displays [FZF MODE] header", True, "[FZF MODE]" in r["tty"])
check(results, "Ctrl-F filename search picks delta.txt", "delta.txt", r["stdout"].strip())

# 7b. Switch RG -> FZF -> RG with Ctrl-R (\x12) restores RG query and results
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"unique_beta", 0.65),
        ("send", b"\x06", 0.25),          # Ctrl-F: switch to FZF mode
        ("send", b"delta", 0.25),         # type different FZF query
        ("send", b"\x12", 0.55),          # Ctrl-R: return to RG mode -> restores unique_beta!
        ("send", b"\r", 0.1),
    ],
)
check(results, "Ctrl-R round-trip exits 0", 0, r["rc"])
check(results, "Ctrl-R restores RG query & selects beta.txt", "beta.txt", r["stdout"].strip())

# 7c. Filter in FZF mode (Ctrl-Space) then switch back to RG mode (Ctrl-R):
# list must remain populated immediately (never 0/0) without needing to type.
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"\x06", 0.25),          # Ctrl-F: switch to FZF mode
        ("send", b"beta", 0.25),          # filter filename in FZF mode
        ("send", b"\x00", 0.35),          # Ctrl-Space: lock filtered list to beta.txt
        ("send", b"\x12", 0.45),          # Ctrl-R: back to RG mode -> must still show beta.txt!
        ("send", b"\r", 0.15),
    ],
)
check(results, "FZF Ctrl-Space -> Ctrl-R exits 0", 0, r["rc"])
check(results, "FZF Ctrl-Space -> Ctrl-R never drops to 0/0", False, "0/0" in r["tty"])
check(results, "FZF Ctrl-Space -> Ctrl-R immediately shows beta.txt", "beta.txt", r["stdout"].strip())

# 7d. Stale RG query from before Ctrl-Space in FZF mode must not wipe list on Ctrl-R
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"common_token", 0.65),  # RG query matches alpha, beta, gamma
        ("send", b"\x06", 0.25),          # Ctrl-F: FZF mode (saves common_token to rg_query_file)
        ("send", b"beta", 0.25),          # FZF narrow to beta.txt
        ("send", b"\x00", 0.35),          # Ctrl-Space: lock working set to beta.txt & clear queries
        ("send", b"\x12", 0.45),          # Ctrl-R: back to RG mode with empty query -> shows beta.txt
        ("send", b"\r", 0.15),
    ],
)
check(results, "RG -> FZF Ctrl-Space -> Ctrl-R exits 0", 0, r["rc"])
check(results, "RG -> FZF Ctrl-Space -> Ctrl-R never drops to 0/0", False, "0/0" in r["tty"])
check(results, "RG -> FZF Ctrl-Space -> Ctrl-R clears stale pre-filter RG query", False, "beta > common_token" in r["tty"])
check(results, "RG -> FZF Ctrl-Space -> Ctrl-R immediately shows beta.txt", "beta.txt", r["stdout"].strip())

# 7f. Prompt filter markers in emoji mode (RG -> 🔍, FZF -> 📄) and undo with Ctrl-Delete
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"common_token", 0.65),
        ("send", b"\x00", 0.35),          # Ctrl-Space in RG mode -> > 🔍 common_token >
        ("send", b"\x06", 0.25),          # Ctrl-F -> FZF mode
        ("send", b"beta", 0.25),
        ("send", b"\x00", 0.35),          # Ctrl-Space in FZF mode -> > 🔍 common_token > 📄 beta >
        ("send", b"\x1b[3;5~", 0.35),     # Ctrl-Delete pops FZF filter back to > 🔍 common_token >
        ("send", b"\r", 0.15),
    ],
    extra_env={"TERM_EMOJI": "1"},
)
check(results, "emoji mode chained filter exits 0", 0, r["rc"])
check(results, "emoji mode tags RG filter with 🔍", True, "> 🔍 common_token >" in r["tty"])
check(results, "emoji mode tags FZF filter with 📄", True, "> 🔍 common_token > 📄 beta >" in r["tty"])
check(results, "emoji mode Ctrl-Delete restores alpha.txt at top", "alpha.txt", r["stdout"].strip())

# 7g. Prompt filter markers auto-fallback to pure ASCII ([R] / [F]) on non-emoji terminal
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"common_token", 0.65),
        ("send", b"\x00", 0.35),          # Ctrl-Space in RG mode -> > [R] common_token >
        ("send", b"\x06", 0.25),          # Ctrl-F -> FZF mode
        ("send", b"beta", 0.25),
        ("send", b"\x00", 0.35),          # Ctrl-Space in FZF mode -> > [R] common_token > [F] beta >
        ("send", b"\r", 0.15),
    ],
    extra_env={"TERM": "xterm-256color"},
    unset_env=[
        "TERM_EMOJI", "COLORTERM", "KITTY_WINDOW_ID", "WEZTERM_PANE",
        "WEZTERM_EXECUTABLE", "TERM_PROGRAM", "TMUX", "WT_SESSION",
        "KONSOLE_VERSION", "GNOME_TERMINAL_SCREEN", "VTE_VERSION",
    ],
)
check(results, "ASCII fallback mode exits 0", 0, r["rc"])
check(results, "ASCII fallback tags RG filter with [R]", True, "> [R] common_token >" in r["tty"])
check(results, "ASCII fallback tags FZF filter with [F]", True, "> [R] common_token > [F] beta >" in r["tty"])
check(results, "ASCII fallback selects beta.txt", "beta.txt", r["stdout"].strip())

# 7h. CLI --no-emoji takes precedence over TERM_EMOJI=1 and works with initial query
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"\x00", 0.35),          # Ctrl-Space locks initial RG query common_token with [R]
        ("send", b"\x06", 0.25),          # Ctrl-F -> FZF mode
        ("send", b"beta", 0.25),
        ("send", b"\x00", 0.35),          # Ctrl-Space locks FZF query with [F]
        ("send", b"\r", 0.15),
    ],
    args=["--no-emoji", "common_token"],
    extra_env={"TERM_EMOJI": "1"},
)
check(results, "--no-emoji overrides TERM_EMOJI=1 (exits 0)", 0, r["rc"])
check(results, "--no-emoji uses [R] and [F] despite TERM_EMOJI=1", True, "> [R] common_token > [F] beta >" in r["tty"])
check(results, "--no-emoji never renders emoji markers", False, "🔍" in r["tty"] or "📄" in r["tty"])
check(results, "--no-emoji + initial query selects beta.txt", "beta.txt", r["stdout"].strip())

# 7i. Separator '--' passes '--no-emoji' as literal initial query rather than CLI option
r = run_fif(
    ALL_INPUT,
    [
        ("wait", "delta.txt", 3.0),
        ("sleep", 0.2),
        ("send", b"\x00", 0.35),          # Ctrl-Space locks query '--no-emoji' with emoji marker
        ("send", b"\r", 0.15),
    ],
    args=["--", "--no-emoji"],
    extra_env={"TERM_EMOJI": "1"},
)
check(results, "'-- --no-emoji' exits 0", 0, r["rc"])
check(results, "'-- --no-emoji' keeps emoji enabled under TERM_EMOJI=1", True, "> 🔍 --no-emoji >" in r["tty"])
check(results, "'-- --no-emoji' searches literal '--no-emoji' and finds delta.txt", "delta.txt", r["stdout"].strip())

# 7e. RG (empty) -> Ctrl-F -> type filter (no Ctrl-Space) -> Ctrl-R restores full list immediately
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"\x06", 0.25),
        ("send", b"beta", 0.25),
        ("send", b"\x12", 0.45),
        ("send", b"\r", 0.15),
    ],
)
check(results, "RG(empty) -> FZF 'beta' -> Ctrl-R exits 0", 0, r["rc"])
check(results, "RG(empty) -> FZF 'beta' -> Ctrl-R never drops to 0/0", False, "0/0" in r["tty"])
check(results, "RG(empty) -> FZF 'beta' -> Ctrl-R restores alpha.txt at top", "alpha.txt", r["stdout"].strip())

# 8. Ctrl-O opens selected file via emacs-client and still cleans up TMPDIR
emacs_log = os.path.join(tmp_sub, "mock_emacs.log")
r = run_fif(
    ALL_INPUT,
    [("send", b"unique_beta", 0.65), ("send", b"\x0f", 0.25)],
    extra_env={"MOCK_EMACS_LOG": emacs_log},
    prepend_mock=True,
)
emacs_args = open(emacs_log).read().strip() if os.path.exists(emacs_log) else ""
check(results, "Ctrl-O exits 0 via mock emacs-client", 0, r["rc"])
check(results, "Ctrl-O invokes emacs-client with beta.txt", "beta.txt", emacs_args)
check(results, "temp dir cleaned up after Ctrl-O", [], leftover_tmp_dirs())

# 9. Ctrl-/ opens tmux display-popup with batcat for focused file
tmux_log = os.path.join(tmp_sub, "mock_tmux.log")
r = run_fif(
    ALL_INPUT,
    [
        ("send", b"unique_beta", 0.65),
        ("send", b"\x1f", 0.25),          # Ctrl-/
        ("send", b"\x1b", 0.15),          # Esc to exit fzf
    ],
    extra_env={"MOCK_TMUX_LOG": tmux_log},
    prepend_mock=True,
)
tmux_args = open(tmux_log).read().splitlines() if os.path.exists(tmux_log) else []
check(results, "Ctrl-/ invokes tmux display-popup", True, "display-popup" in tmux_args)
check(results, "Ctrl-/ popup targets beta.txt", True, "beta.txt" in tmux_args)

# 10. Empty stdin does not fall back to searching cwd
r = run_fif(
    "",
    [("send", b"common_token", 0.55), ("send", b"\r", 0.1)],
)
check(results, "empty stdin returns no files", "", r["stdout"].strip())
check(results, "temp dir cleaned up on empty stdin", [], leftover_tmp_dirs())

# 11. DEBUG=1 writes to stderr and does not pollute stdout
r = run_fif(
    ALL_INPUT,
    [("send", b"unique_beta", 0.65), ("send", b"\r", 0.1)],
    extra_env={"DEBUG": "1"},
)
check(results, "DEBUG=1 exits 0", 0, r["rc"])
check(results, "DEBUG=1 stdout contains only selected file", "beta.txt", r["stdout"].strip())
check(results, "DEBUG=1 writes debug logs to stderr", True, "fif: Start." in r["stderr"])
check(results, "no leftover temp dirs at end of suite", [], leftover_tmp_dirs())

print(json.dumps({"results": results}))
PYEOF

  local output parsed driver_rc=0 parse_rc=0 name expected actual
  output="$(python3 "${TEST_ROOT}/driver.py" "${FIF_BIN}" "${fixture_dir}" "${tmp_sub}" "${mock_bin}" "${REPO_ROOT}/bin")" || driver_rc=$?
  assert_eq "0" "${driver_rc}" "driver.py exited 0"

  parsed="$(python3 -c '
import json, sys
data = json.loads(sys.stdin.read())
for r in data["results"]:
    name, expected, actual = r["name"], r["expected"], r["actual"]
    print(f"{name}\t{expected}\t{actual}")
' <<< "${output}")" || parse_rc=$?
  assert_eq "0" "${parse_rc}" "driver.py JSON parsed cleanly"

  while IFS=$'\t' read -r name expected actual; do
    assert_eq "${expected}" "${actual}" "${name}"
  done <<< "${parsed}"
}

main() {
  if ! command -v python3 >/dev/null 2>&1; then
    echo "FAIL: python3 is required" >&2
    return 1
  fi
  test_migration_and_cli
  test_missing_dependencies
  test_emoji_capability_detection
  run_interactive_suite
  echo "fif tests (${FIF_BIN}): ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
  (( PASS_COUNT > 0 && FAIL_COUNT == 0 ))
}

main "$@"
