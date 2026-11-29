#!/usr/bin/env bash
set -euo pipefail

CONFIG_PATH="${CAM_WATCHER_CONFIG:-/etc/cam-watcher/config.toml}"
SRE_TIMER="cam-watcher-sre.timer"
SRE_SERVICE="cam-watcher-sre.service"

usage() {
    cat <<EOF
Usage: $(basename "$0") [toggle|on|off|status]

Toggles Cam Watcher camera daemon(s) and the Autonomous SRE timer on or off.
  toggle  (default) Stop & disable if active/enabled; otherwise enable & start.
  on      Enable and start configured camera services and ${SRE_TIMER}.
  off     Stop and disable ${SRE_TIMER} and all camera services.
  status  Show current active/enabled state without making changes.
EOF
}

get_configured_camera_units() {
    python3 - "$CONFIG_PATH" <<'PY'
import pathlib
import sys
import tomllib

cfg_path = pathlib.Path(sys.argv[1])
units: list[str] = []
if cfg_path.is_file():
    try:
        data = tomllib.loads(cfg_path.read_text(encoding="utf-8"))
        for name, cam in data.get("cameras", {}).items():
            if isinstance(cam, dict) and cam.get("enabled", True):
                units.append(f"cam-watcher@{name}.service")
    except Exception:
        pass

if not units:
    units = ["cam-watcher@upstairs.service"]

for unit in sorted(set(units)):
    print(unit)
PY
}

get_all_camera_units() {
    {
        get_configured_camera_units
        systemctl list-units --all --no-legend --plain 'cam-watcher@*.service' 2>/dev/null \
            | awk '{print $1}' || true
        systemctl list-unit-files --no-legend --plain 'cam-watcher@*.service' 2>/dev/null \
            | awk '$2 == "enabled" {print $1}' || true
    } | grep -E '^cam-watcher@[^[:space:]]+\.service$' | sort -u || true
}

is_unit_on() {
    local unit="$1"
    systemctl is-active --quiet "$unit" 2>/dev/null && return 0
    systemctl is-enabled --quiet "$unit" 2>/dev/null && return 0
    return 1
}

any_service_on() {
    is_unit_on "$SRE_TIMER" && return 0
    local unit
    while IFS= read -r unit; do
        [[ -n "$unit" ]] || continue
        is_unit_on "$unit" && return 0
    done < <(get_all_camera_units)
    return 1
}

print_status() {
    local unit active enabled
    printf "%-32s %-10s %s\n" "UNIT" "ACTIVE" "ENABLED"
    printf "%-32s %-10s %s\n" "----" "------" "-------"
    while IFS= read -r unit; do
        [[ -n "$unit" ]] || continue
        active="$(systemctl is-active "$unit" 2>/dev/null || true)"
        enabled="$(systemctl is-enabled "$unit" 2>/dev/null || true)"
        printf "%-32s %-10s %s\n" "$unit" "${active:-unknown}" "${enabled:-unknown}"
    done < <(
        get_all_camera_units
        echo "$SRE_TIMER"
    )
}

turn_off() {
    local -a cam_units=()
    mapfile -t cam_units < <(get_all_camera_units)

    echo "Stopping and disabling Cam Watcher services..."
    # Disable/stop SRE timer first so it cannot restart camera services mid-shutdown
    sudo systemctl disable --now "$SRE_TIMER"
    sudo systemctl stop "$SRE_SERVICE" 2>/dev/null || true
    if (( ${#cam_units[@]} > 0 )); then
        sudo systemctl disable --now "${cam_units[@]}"
    fi
    echo
    echo "Cam Watcher is now OFF."
    print_status
}

turn_on() {
    local -a cam_units=()
    mapfile -t cam_units < <(get_configured_camera_units)

    echo "Enabling and starting Cam Watcher services..."
    if (( ${#cam_units[@]} > 0 )); then
        sudo systemctl enable --now "${cam_units[@]}"
    fi
    sudo systemctl enable --now "$SRE_TIMER"
    echo
    echo "Cam Watcher is now ON."
    print_status
}

ACTION="${1:-toggle}"
case "$ACTION" in
    toggle)
        if any_service_on; then
            turn_off
        else
            turn_on
        fi
        ;;
    on|start|enable)
        turn_on
        ;;
    off|stop|disable)
        turn_off
        ;;
    status)
        print_status
        ;;
    -h|--help|help)
        usage
        ;;
    *)
        echo "Unknown action: $ACTION" >&2
        usage >&2
        exit 2
        ;;
esac
