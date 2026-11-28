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
# tomli backports tomllib (stdlib from 3.11) for macOS /usr/bin/python3 (3.9).
"${VENV_DIR}/bin/pip" install --quiet textual pytest pytest-asyncio \
  'tomli; python_version < "3.11"'

"${VENV_DIR}/bin/python" -c '
import importlib.metadata as md
import sys
pkgs = ["textual", "rich", "pytest", "pytest-asyncio"]
if sys.version_info < (3, 11):
    pkgs.append("tomli")
for pkg in pkgs:
    print(f"{pkg}=={md.version(pkg)}")
'
