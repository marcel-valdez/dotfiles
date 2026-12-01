#!/usr/bin/env bash
# ==============================================================================
# Unit & E2E Test Suite: ble.sh Async Cached Tilde & User Completion
# ==============================================================================
# Verifies `~/lib/blesh_tilde_cache.sh` and its `~/.blerc` integration:
#   - Unit tests for cache freshness, atomic build, stale lock recovery,
#     portable `compgen -u` fallback (macOS/non-nsscache hosts), cold-cache
#     non-blocking `auto` mode vs. synchronous `tab` mode, bounded prefix/substr
#     lookups, case-insensitive matching, and negative/boundary inputs.
#   - Integration tests for `ble/complete/source:tilde`, `source:user`,
#     `_comp_compgen_tilde`, `_carapace_completer` auto-timeout, and re-source
#     idempotency.
#   - Live E2E `tmux` tests verifying that typing `cd ~`, `ls ~`, `echo ~`,
#     `emacs ~`, `cd ~a`, and `cd ~<prefix>` never freezes the REPL (<500ms),
#     typing `/monorepo` immediately after `~` registers without pause, and
#     explicit `[Tab]` completes tilde targets cleanly.
#
# Usage Example:
#   ~/scripts/tests/test_blesh_tilde_completion.sh
# ==============================================================================

set -euo pipefail

LIB_PATH="${HOME}/lib/blesh_tilde_cache.sh"
BLERC_PATH="${HOME}/.blerc"
BASHRC_PATH="${HOME}/.bashrc"
LIVE_USER="${USER:-$(id -un)}"
LIVE_PREFIX="${LIVE_USER:0:7}"
TEST_TMPDIR="$(mktemp -d /tmp/test_blesh_tilde.XXXXXX)"
TMUX_SOCK="test_blesh_tilde_$$"

cleanup() {
  tmux -L "${TMUX_SOCK}" kill-server >/dev/null 2>&1 || true
  rm -rf "${TEST_TMPDIR}"
}
trap cleanup EXIT

PASS_COUNT=0
FAIL_COUNT=0

run_test() {
  local test_name="$1"
  shift
  if "$@"; then
    echo "  [PASS] ${test_name}"
    PASS_COUNT=$((PASS_COUNT + 1))
  else
    echo "  [FAIL] ${test_name}" >&2
    FAIL_COUNT=$((FAIL_COUNT + 1))
  fi
}

now_ms() {
  date +%s%3N
}

wait_for_blesh_prompt() {
  local session_name="$1"
  for _ in $(seq 1 80); do
    if tmux -L "${TMUX_SOCK}" capture-pane -pt "${session_name}" 2>/dev/null | rg -q '\[Exit:'; then
      sleep 0.25
      return 0
    fi
    sleep 0.1
  done
  return 1
}

# ------------------------------------------------------------------------------
# 1. Unit Positive: build_cache_sync creates sorted, deduplicated cache
# ------------------------------------------------------------------------------
test_unit_build_cache_sync_sorts_and_dedups() {
  local dir="${TEST_TMPDIR}/t1"
  mkdir -p "${dir}"
  printf 'zebra:x:1001:1001::/home/zebra:/bin/bash\nalpha:x:1002:1002::/home/alpha:/bin/bash\n' > "${dir}/passwd"
  printf 'alpha:x:1002:1002::/home/alpha:/bin/bash\nalice_dev:x:1003:1003::/home/ad:/bin/bash\nalice_ops:x:1004:1004::/home/ao:/bin/bash\n' > "${dir}/passwd.cache"

  local out
  out="$(
    BLESH_TILDE_CACHE_DIR="${dir}/cache" \
    BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
    BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
    BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
    USER="alice_dev" \
    bash --norc --noprofile -c '
      set -euo pipefail
      source "'"${LIB_PATH}"'"
      blesh_tilde::build_cache_sync
      cat "${BLESH_TILDE_CACHE_FILE}"
    '
  )"
  local expected=$'alice_dev\nalice_ops\nalpha\nzebra'
  [[ "${out}" == "${expected}" ]]
}

# ------------------------------------------------------------------------------
# 2. Unit Positive: cache_is_fresh detects newer passwd / passwd.cache
# ------------------------------------------------------------------------------
test_unit_cache_freshness_invalidation() {
  local dir="${TEST_TMPDIR}/t2"
  mkdir -p "${dir}"
  printf 'root:x:0:0::/root:/bin/bash\n' > "${dir}/passwd"
  printf 'nss1:x:100:100::/home/nss1:/bin/bash\n' > "${dir}/passwd.cache"

  BLESH_TILDE_CACHE_DIR="${dir}/cache" \
  BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
  BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
  BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
  bash --norc --noprofile -c '
    set -euo pipefail
    source "'"${LIB_PATH}"'"
    ! blesh_tilde::cache_is_fresh
    blesh_tilde::build_cache_sync
    blesh_tilde::cache_is_fresh
    # Advance passwd.cache mtime into the future to force staleness.
    touch -d "+10 seconds" "${BLESH_TILDE_PASSWD_CACHE_FILE}"
    ! blesh_tilde::cache_is_fresh
  '
}

# ------------------------------------------------------------------------------
# 3. Unit Boundary: stale lock directory from dead PID is recovered cleanly
# ------------------------------------------------------------------------------
test_unit_stale_lock_recovery() {
  local dir="${TEST_TMPDIR}/t3"
  mkdir -p "${dir}/cache/.users.cache.lock"
  printf '99999999\n' > "${dir}/cache/.users.cache.lock/pid"
  printf 'alice:x:100:100::/home/alice:/bin/bash\n' > "${dir}/passwd"
  printf 'bob:x:101:101::/home/bob:/bin/bash\n' > "${dir}/passwd.cache"

  BLESH_TILDE_CACHE_DIR="${dir}/cache" \
  BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
  BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
  BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
  bash --norc --noprofile -c '
    set -euo pipefail
    source "'"${LIB_PATH}"'"
    blesh_tilde::build_cache_sync
    [[ -s "${BLESH_TILDE_CACHE_FILE}" ]]
    [[ ! -d "${BLESH_TILDE_CACHE_DIR}/.users.cache.lock" ]]
    grep -qx "bob" "${BLESH_TILDE_CACHE_FILE}"
  '
}

# ------------------------------------------------------------------------------
# 4. Unit Positive: cold cache in auto mode returns fast & triggers async build
# ------------------------------------------------------------------------------
test_unit_cold_cache_auto_mode_nonblocking_and_populates_async() {
  local dir="${TEST_TMPDIR}/t4"
  mkdir -p "${dir}"
  printf 'root:x:0:0::/root:/bin/bash\n' > "${dir}/passwd"
  printf 'nss_alpha:x:100:100::/home/na:/bin/bash\nnss_beta:x:101:101::/home/nb:/bin/bash\n' > "${dir}/passwd.cache"

  local t0 t1 elapsed out
  t0="$(now_ms)"
  out="$(
    BLESH_TILDE_CACHE_DIR="${dir}/cache" \
    BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
    BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
    BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
    USER="alice_dev" \
    bash --norc --noprofile -c '
      set -euo pipefail
      source "'"${LIB_PATH}"'"
      blesh_tilde::lookup_users "alice" 50 auto "~"
    '
  )"
  t1="$(now_ms)"
  elapsed=$((t1 - t0))

  [[ "${out}" == "~alice_dev" ]] || return 1
  (( elapsed < 300 )) || { echo "    cold auto lookup too slow: ${elapsed}ms" >&2; return 1; }

  # Wait briefly for async refresh to complete and verify warm cache works.
  for _ in $(seq 1 40); do
    [[ -s "${dir}/cache/users.cache" ]] && break
    sleep 0.05
  done
  [[ -s "${dir}/cache/users.cache" ]] || return 1

  local warm_out
  warm_out="$(
    BLESH_TILDE_CACHE_DIR="${dir}/cache" \
    BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
    BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
    BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
    bash --norc --noprofile -c '
      set -euo pipefail
      source "'"${LIB_PATH}"'"
      blesh_tilde::lookup_users "nss_" 50 auto "~"
    '
  )"
  [[ "${warm_out}" == $'~nss_alpha\n~nss_beta' ]]
}

# ------------------------------------------------------------------------------
# 5. Unit Positive: cold cache in tab mode builds sync and returns NSS matches
# ------------------------------------------------------------------------------
test_unit_cold_cache_tab_mode_builds_sync() {
  local dir="${TEST_TMPDIR}/t5"
  mkdir -p "${dir}"
  printf 'root:x:0:0::/root:/bin/bash\n' > "${dir}/passwd"
  printf 'nss_x1:x:100:100::/home/x1:/bin/bash\nnss_x2:x:101:101::/home/x2:/bin/bash\n' > "${dir}/passwd.cache"

  local out
  out="$(
    BLESH_TILDE_CACHE_DIR="${dir}/cache" \
    BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
    BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
    BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
    bash --norc --noprofile -c '
      set -euo pipefail
      source "'"${LIB_PATH}"'"
      blesh_tilde::lookup_users "nss_x" 50 tab "~"
    '
  )"
  [[ "${out}" == $'~nss_x1\n~nss_x2' ]] && [[ -s "${dir}/cache/users.cache" ]]
}

# ------------------------------------------------------------------------------
# 6. Unit Boundary: bare empty pattern on huge cache returns only local users
# ------------------------------------------------------------------------------
test_unit_bare_tilde_huge_cache_returns_local_only() {
  local dir="${TEST_TMPDIR}/t6"
  mkdir -p "${dir}/cache"
  printf 'root:x:0:0::/root:/bin/bash\nlocaluser:x:1000:1000::/home/lu:/bin/bash\n' > "${dir}/passwd"
  # Create a synthetic >100KB sorted cache file representing a huge NSS DB.
  awk 'BEGIN { for (i = 1; i <= 8000; i++) printf "nss_user_%06d\n", i }' > "${dir}/cache/users.cache"
  cp "${dir}/passwd" "${dir}/passwd.cache"
  touch -d "-10 seconds" "${dir}/passwd" "${dir}/passwd.cache"

  local out
  out="$(
    BLESH_TILDE_CACHE_DIR="${dir}/cache" \
    BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
    BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
    BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
    BLESH_TILDE_SMALL_CACHE_BYTES=1024 \
    USER="alice_dev" \
    bash --norc --noprofile -c '
      set -euo pipefail
      source "'"${LIB_PATH}"'"
      blesh_tilde::lookup_users "" 200 tab "~"
    '
  )"
  [[ "${out}" == $'~alice_dev\n~localuser\n~root' ]]
}

# ------------------------------------------------------------------------------
# 7. Unit Boundary: prefix limit cap & case-insensitive & substr matching
# ------------------------------------------------------------------------------
test_unit_query_caps_substr_and_icase() {
  local dir="${TEST_TMPDIR}/t7"
  mkdir -p "${dir}/cache"
  printf 'Alice\nalpha1\nalpha2\nalpha3\nalpha4\nalpha5\nbob_dev\nalice_dev\n' |
    LC_ALL=C sort -u > "${dir}/cache/users.cache"

  BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
  bash --norc --noprofile -c '
    set -euo pipefail
    source "'"${LIB_PATH}"'"

    # Prefix cap at 3
    n_capped="$(blesh_tilde::_query_cache_file "${BLESH_TILDE_CACHE_FILE}" "alpha" 3 "~" prefix 0 | wc -l)"
    [[ "${n_capped}" -eq 3 ]]

    # Substring match
    sub="$(blesh_tilde::_query_cache_file "${BLESH_TILDE_CACHE_FILE}" "_dev" 10 "~" substr 0)"
    [[ "${sub}" == $'\''~alice_dev\n~bob_dev'\'' ]]

    # Case-insensitive prefix match
    ic="$(blesh_tilde::_query_cache_file "${BLESH_TILDE_CACHE_FILE}" "al" 10 "~" prefix 1)"
    grep -qx "~Alice" <<< "${ic}"
    grep -qx "~alpha1" <<< "${ic}"

    # Negative: non-existent prefix yields empty output with exit 0
    miss="$(blesh_tilde::_query_cache_file "${BLESH_TILDE_CACHE_FILE}" "zzzzz_missing" 10 "~" prefix 0)"
    [[ -z "${miss}" ]]
  '
}

# ------------------------------------------------------------------------------
# 8. Unit Positive: bash_completion_tilde sets COMPREPLY with ~ first for bare ~
# ------------------------------------------------------------------------------
test_unit_bash_completion_tilde_ordering_and_negative() {
  local dir="${TEST_TMPDIR}/t8"
  mkdir -p "${dir}/cache"
  printf 'root:x:0:0::/root:/bin/bash\n' > "${dir}/passwd"
  printf 'alice_dev\nalice_ops\nroot\n' > "${dir}/cache/users.cache"
  cp "${dir}/passwd" "${dir}/passwd.cache"
  touch -d "-10 seconds" "${dir}/passwd" "${dir}/passwd.cache"

  BLESH_TILDE_CACHE_DIR="${dir}/cache" \
  BLESH_TILDE_CACHE_FILE="${dir}/cache/users.cache" \
  BLESH_TILDE_PASSWD_FILE="${dir}/passwd" \
  BLESH_TILDE_PASSWD_CACHE_FILE="${dir}/passwd.cache" \
  USER="alice_dev" \
  bash --norc --noprofile -c '
    set -euo pipefail
    source "'"${LIB_PATH}"'"

    # Bare ~ must put ~ first so auto-complete never flashes a random user.
    COMPREPLY=()
    comp_type="auto"
    blesh_tilde::bash_completion_tilde "~"
    [[ "${COMPREPLY[0]}" == "~" ]]
    [[ "${COMPREPLY[1]}" == "~+" ]]

    # Specific prefix ~alice_ returns matching users.
    COMPREPLY=()
    blesh_tilde::bash_completion_tilde "~alice_"
    [[ "${#COMPREPLY[@]}" -eq 2 ]]
    [[ "${COMPREPLY[0]}" == "~alice_dev" ]]

    # Negative: path containing slash returns 1 (defers to filename completion).
    COMPREPLY=()
    ! blesh_tilde::bash_completion_tilde "~/monorepo"

    # Negative: nonexistent user returns 1.
    COMPREPLY=()
    ! blesh_tilde::bash_completion_tilde "~no_such_user_999999"
  '
}

# ------------------------------------------------------------------------------
# 9. Integration: ~/.blerc config check + real NSS warm lookup speed
# ------------------------------------------------------------------------------
test_integration_blerc_and_real_nss_cache_speed() {
  rg -q 'bleopt complete_timeout_auto=500' "${BLERC_PATH}" || return 1
  rg -q 'blesh_tilde_cache\.sh' "${BLERC_PATH}" || return 1

  # Ensure real cache is built and query it against the live user DB.
  bash --norc --noprofile -c '
    set -euo pipefail
    source "'"${LIB_PATH}"'"
    blesh_tilde::build_cache_sync
  '

  local t0 t1 elapsed out
  t0="$(now_ms)"
  out="$(
    LIVE_PREFIX="${LIVE_PREFIX}" \
    bash --norc --noprofile -c '
      set -euo pipefail
      source "'"${LIB_PATH}"'"
      blesh_tilde::lookup_users "${LIVE_PREFIX}" 200 auto "~"
    '
  )"
  t1="$(now_ms)"
  elapsed=$((t1 - t0))

  grep -qx "~${LIVE_USER}" <<< "${out}" || return 1
  (( elapsed < 200 )) || { echo "    warm NSS lookup too slow: ${elapsed}ms" >&2; return 1; }
}

# ------------------------------------------------------------------------------
# 10. Integration: PTY benchmark of ble.sh auto-complete & Tab on live user DB
# ------------------------------------------------------------------------------
test_integration_pty_blesh_tilde_latencies_under_500ms() {
  LIVE_USER="${LIVE_USER}" LIVE_PREFIX="${LIVE_PREFIX}" python3 - << 'EOF'
import os, pty, select, subprocess, tempfile, time

live_user = os.environ["LIVE_USER"]
live_prefix = os.environ["LIVE_PREFIX"]

def run_case(line, mode="auto", cold=False, timeout=8):
    trigger = "ble/complete/auto-complete.impl" if mode == "auto" else "ble/widget/complete"
    cold_setup = ""
    if cold:
        cold_setup = (
            'export BLESH_TILDE_CACHE_DIR="$(mktemp -d /tmp/blesh_test_cold.XXXXXX)"\n'
            'export BLESH_TILDE_CACHE_FILE="${BLESH_TILDE_CACHE_DIR}/users.cache"\n'
        )
    rc_content = rf'''
export HISTFILE=/dev/null
{cold_setup}
source /usr/share/bash-completion/bash_completion
source /usr/share/blesh/ble.sh --noattach --rcfile ~/.blerc
ble-import core-complete
ble-import core-syntax
eval "$(carapace _carapace)"
source ~/.fzf.bash
bleopt complete_auto_history=0
{"rm -f \"${BLESH_TILDE_CACHE_FILE}\"" if cold else ""}

t0=$(date +%s%3N)
_ble_edit_str={line!r}
_ble_edit_ind=${{#_ble_edit_str}}
_ble_complete_ac_word=
{trigger}
rc=$?
t1=$(date +%s%3N)
printf 'RESULT|%d|%d|%s|%d\n' "$((t1 - t0))" "$rc" "${{_ble_complete_ac_word:-}}" "${{#_ble_complete_menu_items[@]}}"
{"rm -rf \"${BLESH_TILDE_CACHE_DIR}\"" if cold else ""}
exit 0
'''
    with tempfile.NamedTemporaryFile("w", suffix=".sh", delete=False) as f:
        f.write(rc_content)
        rc_path = f.name
    master, slave = pty.openpty()
    env = {
        "HOME": os.environ["HOME"],
        "PATH": "/usr/local/bin:/usr/bin:/bin",
        "TERM": "xterm-256color",
        "USER": live_user,
        "LANG": "en_US.UTF-8",
    }
    p = subprocess.Popen(
        ["bash", "--rcfile", rc_path, "-i"],
        stdin=slave, stdout=slave, stderr=slave, env=env,
        close_fds=True, start_new_session=True,
    )
    os.close(slave)
    t0 = time.monotonic()
    buf = bytearray()
    while time.monotonic() - t0 < timeout:
        r, _, _ = select.select([master], [], [], 0.1)
        if r:
            try:
                c = os.read(master, 4096)
                if not c:
                    break
                buf.extend(c)
                if b"RESULT|" in buf:
                    break
            except OSError:
                break
        if p.poll() is not None:
            break
    else:
        try:
            os.killpg(p.pid, 9)
        except OSError:
            pass
        os.close(master)
        os.unlink(rc_path)
        raise AssertionError(f"TIMEOUT for {line!r} ({mode}, cold={cold})")
    os.close(master)
    try:
        p.wait(timeout=2)
    except subprocess.TimeoutExpired:
        p.kill()
    os.unlink(rc_path)
    for l in buf.decode(errors="replace").splitlines():
        if l.startswith("RESULT|"):
            _, ms, rc, ac, menu = l.split("|", 4)
            return int(ms), int(rc), ac, int(menu)
    raise AssertionError(f"No RESULT for {line!r}: {buf.decode(errors='replace')[-200:]!r}")

user_cmd = f"cd ~{live_prefix}"
# All auto-complete tilde cases must finish strictly under 500ms.
for line in ["cd ~", "ls ~", "echo ~", "emacs ~", f"cd ~{live_user[0]}", user_cmd, "cd ~zzz"]:
    ms, rc, ac, menu = run_case(line, mode="auto", cold=False)
    assert ms < 500, f"{line!r} auto took {ms}ms (>= 500ms)"
    if line == user_cmd:
        assert ac == f"~{live_user}", f"expected ~{live_user}, got {ac!r}"

# Cold-cache auto-complete must also finish strictly under 500ms.
ms, rc, ac, menu = run_case("cd ~", mode="auto", cold=True)
assert ms < 500, f"cold 'cd ~' auto took {ms}ms (>= 500ms)"

# Tab completion on bare ~ and ~<prefix> (both warm and cold) must succeed fast.
ms, rc, ac, menu = run_case("cd ~", mode="tab", cold=False)
assert ms < 1500 and menu > 0, f"'cd ~' tab failed: {ms}ms menu={menu}"

ms, rc, ac, menu = run_case(user_cmd, mode="tab", cold=True)
assert ms < 3000 and (menu >= 1 or ac == f"~{live_user}"), (
    f"cold {user_cmd!r} tab failed: {ms}ms menu={menu} ac={ac!r}"
)
EOF
}

# ------------------------------------------------------------------------------
# 11. Integration: idempotency when re-sourcing blesh_tilde_cache.sh live
# ------------------------------------------------------------------------------
test_integration_idempotent_install_hooks() {
  LIVE_USER="${LIVE_USER}" LIVE_PREFIX="${LIVE_PREFIX}" python3 - << 'EOF'
import os, pty, select, subprocess, tempfile, time

live_user = os.environ["LIVE_USER"]
live_prefix = os.environ["LIVE_PREFIX"]

rc_content = rf'''
export HISTFILE=/dev/null
source /usr/share/bash-completion/bash_completion
source /usr/share/blesh/ble.sh --noattach --rcfile ~/.blerc
ble-import core-complete
ble-import core-syntax
eval "$(carapace _carapace)"
source ~/.fzf.bash
# Re-source and re-install hooks multiple times; must remain clean & working.
source ~/lib/blesh_tilde_cache.sh
blesh_tilde::install_hooks
blesh_tilde::install_hooks

bleopt complete_auto_history=0
_ble_edit_str='cd ~{live_prefix}'
_ble_edit_ind=${{#_ble_edit_str}}
_ble_complete_ac_word=
ble/complete/auto-complete.impl
printf 'IDEM|%s\n' "${{_ble_complete_ac_word:-}}"
exit 0
'''
with tempfile.NamedTemporaryFile("w", suffix=".sh", delete=False) as f:
    f.write(rc_content)
    rc_path = f.name
master, slave = pty.openpty()
env = {
    "HOME": os.environ["HOME"],
    "PATH": "/usr/local/bin:/usr/bin:/bin",
    "TERM": "xterm-256color",
    "USER": live_user,
    "LANG": "en_US.UTF-8",
}
p = subprocess.Popen(
    ["bash", "--rcfile", rc_path, "-i"],
    stdin=slave, stdout=slave, stderr=slave, env=env,
    close_fds=True, start_new_session=True,
)
os.close(slave)
buf = bytearray()
t0 = time.monotonic()
while time.monotonic() - t0 < 10:
    r, _, _ = select.select([master], [], [], 0.1)
    if r:
        try:
            c = os.read(master, 4096)
            if not c:
                break
            buf.extend(c)
            if b"IDEM|" in buf:
                break
        except OSError:
            break
    if p.poll() is not None:
        break
os.close(master)
try:
    p.wait(timeout=2)
except subprocess.TimeoutExpired:
    p.kill()
os.unlink(rc_path)
expected = f"IDEM|~{live_user}".encode()
assert expected in buf, f"Unexpected output: {buf.decode(errors='replace')[-200:]!r}"
EOF
}

# ------------------------------------------------------------------------------
# 12. E2E Live Tmux: typing `cd ~` then `/monorepo` never freezes the REPL
# ------------------------------------------------------------------------------
test_e2e_tmux_typing_tilde_never_freezes_repl() {
  local sess="e2e_tilde_typing"
  tmux -L "${TMUX_SOCK}" -f /dev/null new-session -d -s "${sess}" -x 120 -y 30 \
    "env TMUX_PANE=%0 bash --rcfile '${BASHRC_PATH}' -i"
  wait_for_blesh_prompt "${sess}" || return 1

  # Type `cd ~`, pause 80ms so ble.sh auto-complete triggers, then type `/monorepo`.
  local t0 t1 elapsed
  t0="$(now_ms)"
  tmux -L "${TMUX_SOCK}" send-keys -t "${sess}" 'cd ~'
  sleep 0.08
  tmux -L "${TMUX_SOCK}" send-keys -t "${sess}" '/monorepo'

  local seen=0 pane_text=""
  for _ in $(seq 1 40); do
    pane_text="$(tmux -L "${TMUX_SOCK}" capture-pane -pt "${sess}" 2>/dev/null || true)"
    if printf '%s\n' "${pane_text}" | rg -q '^\$ cd ~/monorepo'; then
      seen=1
      break
    fi
    sleep 0.025
  done
  t1="$(now_ms)"
  elapsed=$((t1 - t0))
  tmux -L "${TMUX_SOCK}" kill-session -t "${sess}" 2>/dev/null || true

  if (( seen == 0 )); then
    echo "    Expected '\$ cd ~/monorepo' on prompt, got:" >&2
    printf '%s\n' "${pane_text}" | tail -n 8 >&2
    return 1
  fi
  if (( elapsed >= 500 )); then
    echo "    REPL froze for ${elapsed}ms (>= 500ms) while typing 'cd ~/monorepo'" >&2
    return 1
  fi
}

# ------------------------------------------------------------------------------
# 13. E2E Live Tmux: typing `ls ~` then `/monorepo` never freezes the REPL
# ------------------------------------------------------------------------------
test_e2e_tmux_typing_ls_tilde_never_freezes_repl() {
  local sess="e2e_ls_tilde"
  tmux -L "${TMUX_SOCK}" -f /dev/null new-session -d -s "${sess}" -x 120 -y 30 \
    "env TMUX_PANE=%0 bash --rcfile '${BASHRC_PATH}' -i"
  wait_for_blesh_prompt "${sess}" || return 1

  local t0 t1 elapsed
  t0="$(now_ms)"
  tmux -L "${TMUX_SOCK}" send-keys -t "${sess}" 'ls ~'
  sleep 0.08
  tmux -L "${TMUX_SOCK}" send-keys -t "${sess}" '/monorepo'

  local seen=0 pane_text=""
  for _ in $(seq 1 40); do
    pane_text="$(tmux -L "${TMUX_SOCK}" capture-pane -pt "${sess}" 2>/dev/null || true)"
    if printf '%s\n' "${pane_text}" | rg -q '^\$ ls ~/monorepo'; then
      seen=1
      break
    fi
    sleep 0.025
  done
  t1="$(now_ms)"
  elapsed=$((t1 - t0))
  tmux -L "${TMUX_SOCK}" kill-session -t "${sess}" 2>/dev/null || true

  if (( seen == 0 )); then
    echo "    Expected '\$ ls ~/monorepo' on prompt, got:" >&2
    printf '%s\n' "${pane_text}" | tail -n 8 >&2
    return 1
  fi
  if (( elapsed >= 500 )); then
    echo "    REPL froze for ${elapsed}ms (>= 500ms) while typing 'ls ~/monorepo'" >&2
    return 1
  fi
}

# ------------------------------------------------------------------------------
# 14. E2E Live Tmux: `cd ~<prefix><Tab>` opens/completes cleanly without hanging
# ------------------------------------------------------------------------------
test_e2e_tmux_tilde_tab_completion_works() {
  local sess="e2e_tilde_tab"
  tmux -L "${TMUX_SOCK}" -f /dev/null new-session -d -s "${sess}" -x 120 -y 30 \
    "env TMUX_PANE=%0 bash --rcfile '${BASHRC_PATH}' -i"
  wait_for_blesh_prompt "${sess}" || return 1

  local t0 t1 elapsed
  t0="$(now_ms)"
  tmux -L "${TMUX_SOCK}" send-keys -t "${sess}" "cd ~${LIVE_PREFIX}" Tab

  local seen=0 pane_text=""
  for _ in $(seq 1 40); do
    pane_text="$(tmux -L "${TMUX_SOCK}" capture-pane -pt "${sess}" 2>/dev/null || true)"
    if printf '%s\n' "${pane_text}" | rg -Fq "~${LIVE_USER}"; then
      seen=1
      break
    fi
    sleep 0.05
  done
  t1="$(now_ms)"
  elapsed=$((t1 - t0))
  tmux -L "${TMUX_SOCK}" kill-session -t "${sess}" 2>/dev/null || true

  if (( seen == 0 )); then
    echo "    Expected '~${LIVE_USER}' after Tab, got:" >&2
    printf '%s\n' "${pane_text}" | tail -n 10 >&2
    return 1
  fi
  if (( elapsed >= 2000 )); then
    echo "    Tab completion on 'cd ~${LIVE_PREFIX}' took too long: ${elapsed}ms" >&2
    return 1
  fi
}

echo "Running ble.sh async tilde & user completion test suite..."
run_test "build_cache_sync builds sorted deduplicated cache" \
  test_unit_build_cache_sync_sorts_and_dedups
run_test "cache_is_fresh invalidates when passwd.cache mtime advances" \
  test_unit_cache_freshness_invalidation
run_test "build_cache_sync recovers stale lock from dead PID" \
  test_unit_stale_lock_recovery
run_test "cold cache auto mode returns fast (<300ms) and warms cache async" \
  test_unit_cold_cache_auto_mode_nonblocking_and_populates_async
run_test "cold cache tab mode builds cache sync and returns NSS users" \
  test_unit_cold_cache_tab_mode_builds_sync
run_test "bare ~ on huge cache returns local users only (no NSS spam)" \
  test_unit_bare_tilde_huge_cache_returns_local_only
run_test "query respects prefix cap, substring, case-insensitive, and miss" \
  test_unit_query_caps_substr_and_icase
run_test "bash_completion_tilde orders ~ first and rejects slashes/misses" \
  test_unit_bash_completion_tilde_ordering_and_negative
run_test ".blerc sets 500ms timeout and warm NSS lookup runs <200ms" \
  test_integration_blerc_and_real_nss_cache_speed
run_test "PTY ble.sh tilde auto-complete (<500ms) and Tab completion" \
  test_integration_pty_blesh_tilde_latencies_under_500ms
run_test "re-sourcing blesh_tilde_cache.sh and install_hooks is idempotent" \
  test_integration_idempotent_install_hooks
run_test "E2E tmux: typing 'cd ~' then '/monorepo' never freezes REPL (<500ms)" \
  test_e2e_tmux_typing_tilde_never_freezes_repl
run_test "E2E tmux: typing 'ls ~' then '/monorepo' never freezes REPL (<500ms)" \
  test_e2e_tmux_typing_ls_tilde_never_freezes_repl
run_test "E2E tmux: 'cd ~<prefix><Tab>' completes current user promptly" \
  test_e2e_tmux_tilde_tab_completion_works

echo ""
echo "Summary: ${PASS_COUNT} passed, ${FAIL_COUNT} failed."
[[ ${FAIL_COUNT} -eq 0 ]]
