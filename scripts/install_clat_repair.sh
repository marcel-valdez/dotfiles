#!/bin/bash
# ==============================================================================
# install_clat_repair.sh: install or remove the clat-repair LaunchDaemon
# ==============================================================================
# Copies (never symlinks: launchd runs these as root, so they must not be
# user-writable)
#   ~/scripts/clat_repair.sh
#     -> /Library/PrivilegedHelperTools/com.marcelvaldez.clat-repair.sh (755)
#   ~/.config/launchd/com.marcelvaldez.clat-repair.plist
#     -> /Library/LaunchDaemons/com.marcelvaldez.clat-repair.plist      (644)
# as root:wheel and (re)loads the daemon. Re-run it after changing either file.
#
# Usage:
#   sudo ~/scripts/install_clat_repair.sh               install or update
#   sudo ~/scripts/install_clat_repair.sh --uninstall   unload and remove
#   install_clat_repair.sh --prefix DIR --no-launchctl  (tests: no root)
#
# Log: /var/log/clat-repair.log    Test: ~/scripts/tests/test_clat_repair.sh
# ==============================================================================

set -euo pipefail

LABEL="com.marcelvaldez.clat-repair"
HELPER="/Library/PrivilegedHelperTools/${LABEL}.sh"
PLIST="/Library/LaunchDaemons/${LABEL}.plist"
# Resolved from this file, not $HOME (sudo may not keep it).
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SRC_SCRIPT="${SCRIPT_DIR}/clat_repair.sh"
SRC_PLIST="${SCRIPT_DIR}/../.config/launchd/${LABEL}.plist"

prefix=""
use_launchctl=1
uninstall=0
while [[ $# -gt 0 ]]; do
  case "$1" in
    --prefix) prefix="$2"; shift 2 ;;
    --no-launchctl) use_launchctl=0; shift ;;
    --uninstall) uninstall=1; shift ;;
    -h|--help) awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); if ($0 !~ /^=+$/) print; next } NR > 1 { exit }' "$0"; exit 0 ;;
    *) echo "unknown argument: $1 (see --help)" >&2; exit 2 ;;
  esac
done

owner_args=()
if [[ "$(id -u)" == "0" ]]; then
  owner_args=(-o root -g wheel)
elif [[ -z "${prefix}" ]]; then
  echo "install_clat_repair.sh: run it with sudo" >&2
  exit 1
fi

if (( uninstall )); then
  if (( use_launchctl )); then
    launchctl bootout "system/${LABEL}" 2>/dev/null || true
  fi
  rm -f "${prefix}${PLIST}" "${prefix}${HELPER}"
  echo "Removed ${LABEL} (kept /var/log/clat-repair.log)."
  exit 0
fi

for src in "${SRC_SCRIPT}" "${SRC_PLIST}"; do
  [[ -f "${src}" ]] || { echo "missing ${src}" >&2; exit 1; }
done
plutil -lint "${SRC_PLIST}" > /dev/null

install -d ${owner_args[@]+"${owner_args[@]}"} -m 755 \
  "${prefix}$(dirname "${HELPER}")" "${prefix}$(dirname "${PLIST}")"
install ${owner_args[@]+"${owner_args[@]}"} -m 755 "${SRC_SCRIPT}" "${prefix}${HELPER}"
install ${owner_args[@]+"${owner_args[@]}"} -m 644 "${SRC_PLIST}" "${prefix}${PLIST}"

if (( use_launchctl )); then
  launchctl bootout "system/${LABEL}" 2>/dev/null || true
  launchctl enable "system/${LABEL}"
  launchctl bootstrap system "${PLIST}"
fi
echo "Installed ${LABEL}: ${prefix}${HELPER}, ${prefix}${PLIST}."
