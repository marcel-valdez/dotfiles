#!/usr/bin/env bash
# Bootstrap the dedicated virtualenv for the tmux-notify Textual package.
set -euo pipefail

VENV_DIR="${TMUX_NOTIFY_VENV:-${HOME}/.local/share/tmux-notify/venv}"

if [[ ! -x "${VENV_DIR}/bin/python" ]]; then
  mkdir -p "$(dirname "${VENV_DIR}")"
  if python3 -c 'import ensurepip' >/dev/null 2>&1; then
    python3 -m venv "${VENV_DIR}"
  elif command -v virtualenv >/dev/null 2>&1; then
    virtualenv -p python3 "${VENV_DIR}"
  else
    echo "Error: neither python3 ensurepip nor virtualenv is available" >&2
    exit 1
  fi
fi

"${VENV_DIR}/bin/pip" install --quiet --upgrade pip
"${VENV_DIR}/bin/pip" install --quiet textual pytest pytest-asyncio

"${VENV_DIR}/bin/python" -c '
import importlib.metadata as md
for pkg in ("textual", "rich", "pytest", "pytest-asyncio"):
    print(f"{pkg}=={md.version(pkg)}")
'
