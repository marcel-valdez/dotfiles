#!/usr/bin/env bash
# test_agent_notify.sh: Unit tests for ~/scripts/agent_notify.sh origin-pane
# forwarding, conversation ID propagation, and receiver-gated channel delivery.
#
# Usage:
#   bash ~/scripts/tests/test_agent_notify.sh

set -euo pipefail

SCRIPT_UNDER_TEST="${HOME}/scripts/agent_notify.sh"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "${TMP_DIR}"' EXIT

PASS_CNT=0
FAIL_CNT=0

assert_contains() {
  local file="$1"
  local needle="$2"
  local label="$3"
  if grep -F -q -- "${needle}" "${file}" 2>/dev/null; then
    echo "  [PASS] ${label}"
    PASS_CNT=$((PASS_CNT + 1))
  else
    echo "  [FAIL] ${label} (missing '${needle}' in ${file})"
    [[ -f "${file}" ]] && cat "${file}"
    FAIL_CNT=$((FAIL_CNT + 1))
  fi
}

assert_empty() {
  local file="$1"
  local label="$2"
  if [[ ! -s "${file}" ]]; then
    echo "  [PASS] ${label}"
    PASS_CNT=$((PASS_CNT + 1))
  else
    echo "  [FAIL] ${label} (unexpected output in ${file})"
    cat "${file}"
    FAIL_CNT=$((FAIL_CNT + 1))
  fi
}

FAKE_HOME="${TMP_DIR}/home"
FAKE_BIN="${TMP_DIR}/bin"
mkdir -p "${FAKE_HOME}/lib" "${FAKE_HOME}/scripts" "${FAKE_BIN}"

# Minimal log_lib.sh stub
cat > "${FAKE_HOME}/lib/log_lib.sh" <<'EOF'
log::debug() { :; }
log::info() { :; }
log::warn() { :; }
log::error() { :; }
EOF

# Stub osc99_notify.sh
cat > "${FAKE_HOME}/scripts/osc99_notify.sh" <<'EOF'
#!/usr/bin/env bash
printf '%s|%s\n' "$1" "$2" >> "${TEST_OSC_LOG}"
EOF
chmod +x "${FAKE_HOME}/scripts/osc99_notify.sh"

# Stub ps + tmux
cat > "${FAKE_BIN}/ps" <<'EOF'
#!/usr/bin/env bash
echo "pts/42"
EOF
chmod +x "${FAKE_BIN}/ps"

cat > "${FAKE_BIN}/tmux" <<'EOF'
#!/usr/bin/env bash
if [[ "$1" == "list-panes" ]]; then
  printf '/dev/pts/42\tdev-sess\tagent win\t%%42\n'
  exit 0
fi
exit 0
EOF
chmod +x "${FAKE_BIN}/tmux"

# Stub tmux-notify recording argv and returning configurable JSON decision
cat > "${FAKE_BIN}/tmux-notify" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "${TEST_TN_LOG}"
tier="${MOCK_TIER:-NOTIFY_NORMAL}"
ext="true"
arch="false"
rd="false"
case "${tier}" in
  SILENT_ARCHIVE) ext="false"; arch="true" ;;
  NOTIFY_READ) ext="false"; rd="true" ;;
esac
printf '{"classification":"%s","archived":%s,"is_read":%s,"external_allowed":%s,"tags":[],"summary":"%s"}\n' \
  "${tier}" "${arch}" "${rd}" "${ext}" "${MOCK_SUMMARY:-}"
EOF
chmod +x "${FAKE_BIN}/tmux-notify"

# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0003
# Governing: docs/openspec/specs/agent-notification-filter/spec.md#req-0004
echo "=== Test 1: Forwards --select-pane, --session, --conversation-id, --emit-decision and fires OSC 99 on NOTIFY_NORMAL ==="
TN_LOG="${TMP_DIR}/tn1.log"
OSC_LOG="${TMP_DIR}/osc1.log"
HOME="${FAKE_HOME}" PATH="${FAKE_BIN}:${PATH}" \
  TEST_TN_LOG="${TN_LOG}" TEST_OSC_LOG="${OSC_LOG}" \
  MOCK_TIER="NOTIFY_NORMAL" \
  ANTIGRAVITY_CONVERSATION_ID="11111111-2222-3333-4444-555555555555" \
  TMUX_PANE="" DISPLAY="" \
  bash "${SCRIPT_UNDER_TEST}" "Build Done" "All tests passed"
sleep 0.3
assert_contains "${TN_LOG}" "--emit-decision" "passes --emit-decision"
assert_contains "${TN_LOG}" "--select-pane %42" "passes --select-pane %42"
assert_contains "${TN_LOG}" "--session dev-sess" "passes --session dev-sess"
assert_contains "${TN_LOG}" "--conversation-id 11111111-2222-3333-4444-555555555555" "passes --conversation-id"
assert_contains "${OSC_LOG}" "Build Done" "dispatches OSC 99 on NOTIFY_NORMAL"

echo "=== Test 2: SILENT_ARCHIVE and NOTIFY_READ suppress OSC 99 ==="
for tier in SILENT_ARCHIVE NOTIFY_READ; do
  TN_LOG="${TMP_DIR}/tn_${tier}.log"
  OSC_LOG="${TMP_DIR}/osc_${tier}.log"
  HOME="${FAKE_HOME}" PATH="${FAKE_BIN}:${PATH}" \
    TEST_TN_LOG="${TN_LOG}" TEST_OSC_LOG="${OSC_LOG}" \
    MOCK_TIER="${tier}" \
    TMUX_PANE="%77" DISPLAY="" \
    bash "${SCRIPT_UNDER_TEST}" "Quiet ${tier}" "Background step"
  sleep 0.3
  assert_empty "${OSC_LOG}" "${tier} suppresses OSC 99"
done

echo "=== Test 3: --urgent forwards --tag urgent and dispatches OSC 99 ==="
TN_LOG="${TMP_DIR}/tn_urgent.log"
OSC_LOG="${TMP_DIR}/osc_urgent.log"
HOME="${FAKE_HOME}" PATH="${FAKE_BIN}:${PATH}" \
  TEST_TN_LOG="${TN_LOG}" TEST_OSC_LOG="${OSC_LOG}" \
  MOCK_TIER="NOTIFY_URGENT" \
  TMUX_PANE="%77" DISPLAY="" \
  bash "${SCRIPT_UNDER_TEST}" --urgent "Action Required" "Run sudo check"
sleep 0.3
assert_contains "${TN_LOG}" "--tag urgent" "--urgent forwards --tag urgent"
assert_contains "${OSC_LOG}" "Action Required" "dispatches OSC 99 on NOTIFY_URGENT"

echo "=== Test 4: Fails open to OSC 99 when tmux-notify fails or is absent ==="
OSC_LOG="${TMP_DIR}/osc_failopen.log"
FAIL_BIN="${TMP_DIR}/fail_bin"
mkdir -p "${FAIL_BIN}"
cp "${FAKE_BIN}/ps" "${FAKE_BIN}/tmux" "${FAIL_BIN}/"
cat > "${FAIL_BIN}/tmux-notify" <<'EOF'
#!/usr/bin/env bash
exit 1
EOF
chmod +x "${FAIL_BIN}/tmux-notify"
HOME="${FAKE_HOME}" PATH="${FAIL_BIN}:/usr/bin:/bin" \
  TEST_OSC_LOG="${OSC_LOG}" \
  TMUX_PANE="%77" DISPLAY="" \
  bash "${SCRIPT_UNDER_TEST}" "FailOpen Err" "Still notifies on receiver failure"
sleep 0.3
assert_contains "${OSC_LOG}" "FailOpen Err" "fails open to OSC 99 when tmux-notify exits non-zero"

OSC_LOG_MISSING="${TMP_DIR}/osc_missing.log"
NO_TN_BIN="${TMP_DIR}/no_tn_bin"
mkdir -p "${NO_TN_BIN}"
cp "${FAKE_BIN}/ps" "${FAKE_BIN}/tmux" "${NO_TN_BIN}/"
HOME="${FAKE_HOME}" PATH="${NO_TN_BIN}:/usr/bin:/bin" \
  TEST_OSC_LOG="${OSC_LOG_MISSING}" \
  TMUX_PANE="%77" DISPLAY="" \
  bash "${SCRIPT_UNDER_TEST}" "FailOpen Absent" "Still notifies when receiver absent"
sleep 0.3
assert_contains "${OSC_LOG_MISSING}" "FailOpen Absent" "fails open to OSC 99 when tmux-notify is absent"

echo "=== Test 5: Leads OSC 99 body with receiver summary when non-empty ==="
TN_LOG="${TMP_DIR}/tn_sum.log"
OSC_LOG="${TMP_DIR}/osc_sum.log"
HOME="${FAKE_HOME}" PATH="${FAKE_BIN}:${PATH}" \
  TEST_TN_LOG="${TN_LOG}" TEST_OSC_LOG="${OSC_LOG}" \
  MOCK_TIER="NOTIFY_NORMAL" \
  MOCK_SUMMARY="ASRF transpiler: passed tests, ready for review." \
  TMUX_PANE="%77" DISPLAY="" \
  bash "${SCRIPT_UNDER_TEST}" "Build Done" "Raw details here"
sleep 0.3
assert_contains "${OSC_LOG}" "Build Done|ASRF transpiler: passed tests, ready for review." "leads OSC 99 body with receiver summary"

echo "agent_notify tests: ${PASS_CNT} passed, ${FAIL_CNT} failed"
(( FAIL_CNT == 0 ))
