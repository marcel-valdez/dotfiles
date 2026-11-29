#!/usr/bin/env bash
# Bootstrap the dedicated virtualenv for the tmux-notify Textual package.
set -euo pipefail

VENV_DIR="${TMUX_NOTIFY_VENV:-${HOME}/.local/share/tmux-notify/venv}"

_find_pip_with_python_flag() {
  local candidate
  for candidate in pip3 pip; do
    if command -v "${candidate}" >/dev/null 2>&1 &&
      "${candidate}" --help 2>/dev/null | grep -Fq -- '--python'; then
      printf '%s\n' "${candidate}"
      return 0
    fi
  done
  return 1
}

if [[ ! -x "${VENV_DIR}/bin/python" ]]; then
  mkdir -p "$(dirname "${VENV_DIR}")"
  if python3 -c 'import ensurepip' >/dev/null 2>&1; then
    python3 -m venv "${VENV_DIR}"
  elif command -v virtualenv >/dev/null 2>&1; then
    virtualenv -p python3 "${VENV_DIR}"
  elif PIP_BIN="$(_find_pip_with_python_flag)"; then
    python3 -m venv --without-pip "${VENV_DIR}"
    "${PIP_BIN}" --python "${VENV_DIR}/bin/python" install --quiet pip
  else
    echo "Error: neither python3 ensurepip, virtualenv, nor pip --python is available" >&2
    exit 1
  fi
fi

if [[ ! -x "${VENV_DIR}/bin/pip" ]]; then
  if PIP_BIN="$(_find_pip_with_python_flag)"; then
    "${PIP_BIN}" --python "${VENV_DIR}/bin/python" install --quiet pip
  else
    echo "Error: pip missing in '${VENV_DIR}' and no host pip --python available" >&2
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
