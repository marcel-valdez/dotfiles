#!/usr/bin/env bash
# ==============================================================================
# Regression tests: ~/.config/kitty/tab_bar.py tracks theme background dynamically
# ==============================================================================
# Checks that tab_bar.py derives the tab bar / theme background dynamically per
# draw_tab() call (via draw_data.default_bg, falling back to get_options())
# rather than hardcoding a single theme's hex color:
#   1. Hermetic unit tests (stubbed kitty modules, isolated from running kitty):
#      - active and inactive tabs reflect different theme backgrounds
#      - live updates to draw_data.default_bg take effect without reloading module
#      - alpha bits on Color values are masked to 24-bit RGB
#      - right-hand CPU temperature badge uses the dynamic background too
#      - None draw_data.default_bg falls back to get_options()
#   2. Real kitty +runpy integration tests (when kitty binary is available):
#      - Clear_Dark (#212734) and Apprentice (#323232) via real load_config
#      - explicit tab_bar_background override beats terminal background
#      - draw_data._replace(default_bg=...) updates cells without re-importing
#
# Usage:
#   bash ~/scripts/tests/test_kitty_tab_bar.sh
#   TAB_BAR_PY=/path/to/tab_bar.py KITTY=/path/to/kitty \
#     bash ~/scripts/tests/test_kitty_tab_bar.sh
# ==============================================================================

set -uo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
HOME_ROOT="$(cd "${SCRIPT_DIR}/../.." && pwd)"
TAB_BAR_PY="${TAB_BAR_PY:-${HOME_ROOT}/.config/kitty/tab_bar.py}"
KITTY_CONF_DIR="${KITTY_CONF_DIR:-${HOME_ROOT}/.config/kitty}"

if [[ -z "${KITTY:-}" ]]; then
  if [[ -x "/Applications/kitty.app/Contents/MacOS/kitty" ]]; then
    KITTY="/Applications/kitty.app/Contents/MacOS/kitty"
  elif command -v kitty >/dev/null 2>&1; then
    KITTY="$(command -v kitty)"
  else
    KITTY=""
  fi
fi

PASS_COUNT=0
FAIL_COUNT=0

TMP_BASE="${TMPDIR:-/tmp}"
TEST_ROOT="$(mktemp -d "${TMP_BASE%/}/test_kitty_tab_bar_XXXXXX")"
cleanup() {
  rm -rf "${TEST_ROOT}" 2>/dev/null || true
}
trap cleanup EXIT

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

echo "[1/2] Hermetic unit tests for ${TAB_BAR_PY}"
unit_out=""
unit_rc=0
unit_out="$(python3 - "${TAB_BAR_PY}" <<'PY'
import importlib.util
import sys
import types

tab_bar_path = sys.argv[1]


def as_rgb(x: int) -> int:
    return (x << 8) | 2


class FakeColor:
    def __init__(self, rgb: int, alpha: int = 0):
        self._val = (alpha << 24) | rgb

    def __int__(self) -> int:
        return self._val


class FakeCursor:
    def __init__(self):
        self.bg = 0
        self.fg = 0
        self.x = 0


class FakeScreen:
    def __init__(self, columns: int = 80):
        self.columns = columns
        self.cursor = FakeCursor()
        self.draws = []  # (x_start, text, fg, bg)

    def draw(self, text: str) -> None:
        self.draws.append((self.cursor.x, text, self.cursor.fg, self.cursor.bg))
        self.cursor.x += len(text)


class FakeOptions:
    def __init__(self, background: int, tab_bar_background=None):
        self.background = FakeColor(background)
        self.tab_bar_background = (
            None if tab_bar_background is None else FakeColor(tab_bar_background)
        )


current_opts = FakeOptions(0x212734)

kitty_pkg = types.ModuleType("kitty")
boss_mod = types.ModuleType("kitty.boss")
boss_mod.get_boss = lambda: types.SimpleNamespace(active_tab_manager=None)
fdt_mod = types.ModuleType("kitty.fast_data_types")
fdt_mod.add_timer = lambda *_a, **_kw: 1
fdt_mod.get_options = lambda: current_opts

tb_mod = types.ModuleType("kitty.tab_bar")
tb_mod.DrawData = object
tb_mod.ExtraData = object
tb_mod.TabBarData = object
tb_mod.Screen = FakeScreen
tb_mod.draw_title = lambda *_a, **_kw: None
tb_mod.as_rgb = as_rgb

sys.modules["kitty"] = kitty_pkg
sys.modules["kitty.boss"] = boss_mod
sys.modules["kitty.fast_data_types"] = fdt_mod
sys.modules["kitty.tab_bar"] = tb_mod

spec = importlib.util.spec_from_file_location("custom_tab_bar", tab_bar_path)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def check(cond, msg):
    if not cond:
        raise AssertionError(msg)


def check_draws(theme_rgb: int, is_active: bool, label: str, use_alpha: bool = False):
    expected = as_rgb(theme_rgb)
    alpha = 0x80 if use_alpha else 0
    screen = FakeScreen(80)
    dd = types.SimpleNamespace(default_bg=FakeColor(theme_rgb, alpha=alpha))
    tab = types.SimpleNamespace(is_active=is_active, title="work")
    mod.draw_tab(dd, screen, tab, 0, 20, 0, False, types.SimpleNamespace())
    sep = mod.SEPARATOR
    # Draws: [0]=left sep, [1]=title, [2]=right sep, [3]=trailing space
    check(len(screen.draws) >= 4, f"{label}: unexpected draws {screen.draws}")
    check(
        screen.draws[0][1] == sep and screen.draws[0][2] == expected,
        f"{label}: left separator fg={hex(screen.draws[0][2])} != {hex(expected)}",
    )
    check(
        screen.draws[2][1] == sep and screen.draws[2][3] == expected,
        f"{label}: right separator bg={hex(screen.draws[2][3])} != {hex(expected)}",
    )
    check(
        screen.draws[3][1] == " " and screen.draws[3][3] == expected,
        f"{label}: trailing space bg={hex(screen.draws[3][3])} != {hex(expected)}",
    )


try:
    # Check multiple themes consecutively on the SAME loaded module
    check_draws(0x212734, True, "active clear_dark")
    check_draws(0x323232, True, "active apprentice")
    check_draws(0x323232, False, "inactive apprentice")
    check_draws(0xFAFAFA, False, "inactive light theme")
    check_draws(0x123456, True, "alpha masked Color", use_alpha=True)

    # Fallback if draw_data.default_bg is None
    current_opts = FakeOptions(0xABCDEF)
    screen = FakeScreen(80)
    mod.draw_tab(
        types.SimpleNamespace(default_bg=None),
        screen,
        types.SimpleNamespace(is_active=True, title="fb"),
        0, 20, 0, False, types.SimpleNamespace(),
    )
    check(
        screen.draws[0][2] == as_rgb(0xABCDEF),
        f"fallback bg={hex(screen.draws[0][2])} != {hex(as_rgb(0xABCDEF))}",
    )

    # Right-side CPU temperature badge also uses dynamic theme bg
    orig_temp = mod.get_cpu_temp
    try:
        mod.get_cpu_temp = lambda: 60.0
        screen = FakeScreen(80)
        mod.draw_tab(
            types.SimpleNamespace(default_bg=FakeColor(0x445566)),
            screen,
            types.SimpleNamespace(is_active=False, title="t"),
            0, 20, 0, True, types.SimpleNamespace(),
        )
        temp_draw = screen.draws[-1]
        check(
            "60" in temp_draw[1] and temp_draw[3] == as_rgb(0x445566),
            f"cpu temp bg={hex(temp_draw[3])} != {hex(as_rgb(0x445566))}",
        )
    finally:
        mod.get_cpu_temp = orig_temp

    print("UNIT_OK")
except AssertionError as e:
    print(f"UNIT_FAIL: {e}")
    sys.exit(1)
PY
)" || unit_rc=$?
assert_eq "0" "${unit_rc}" "hermetic unit tests exited cleanly"
assert_eq "UNIT_OK" "${unit_out}" "hermetic unit assertions pass"

if [[ -n "${KITTY}" ]]; then
  echo "[2/2] Real kitty +runpy integration tests (${KITTY})"
  mkdir -p "${TEST_ROOT}/home/.config/kitty"
  cp "${KITTY_CONF_DIR}/Clear_Dark.conf" "${KITTY_CONF_DIR}/Apprentice.conf" \
    "${TEST_ROOT}/home/.config/kitty/"

  cat > "${TEST_ROOT}/clear_dark.conf" <<EOF
include ${TEST_ROOT}/home/.config/kitty/Clear_Dark.conf
EOF
  cat > "${TEST_ROOT}/apprentice.conf" <<EOF
include ${TEST_ROOT}/home/.config/kitty/Apprentice.conf
EOF
  cat > "${TEST_ROOT}/override_tab_bar_bg.conf" <<EOF
include ${TEST_ROOT}/home/.config/kitty/Apprentice.conf
tab_bar_background #123456
EOF

  integ_out=""
  integ_rc=0
  integ_out="$(HOME="${TEST_ROOT}/home" "${KITTY}" +runpy '
import runpy, sys
import kitty.config as kc
import kitty.fast_data_types as fdt
import kitty.tab_bar as tb

tab_bar_py = sys.argv[1]
clear_conf, appr_conf, over_conf = sys.argv[2:5]

def render_with_conf(conf_path, tab_bar_py, mod=None, override_color=None):
    import runpy
    import kitty.config as kc
    import kitty.fast_data_types as fdt
    import kitty.tab_bar as tb
    opts = kc.load_config(conf_path)
    fdt.set_options(opts)
    default_bg = opts.tab_bar_background or opts.background
    dd = tb.DrawData(
        0, "", 0, "", opts.tab_fade,
        opts.active_tab_foreground, opts.active_tab_background,
        opts.inactive_tab_foreground, opts.inactive_tab_background,
        default_bg,
        opts.tab_title_template, opts.active_tab_title_template,
        opts.tab_activity_symbol, opts.tab_powerline_style,
        "top", opts.tab_title_max_length, 1, 0, 1,
    )
    if override_color is not None:
        dd = dd._replace(default_bg=override_color)
    if mod is None:
        mod = runpy.run_path(tab_bar_py)
        # Prevent add_timer from segfaulting without a GUI event loop.
        mod["draw_tab"].__globals__["timer_id"] = 1
    s = tb.Screen(None, 1, 80)
    tbd = tb.TabBarData("t", False, False, 1, 1, 1, 1, "tall", False, None, None, None, None, 0, 0.0, 0, "", "")
    end_x = mod["draw_tab"](dd, s, tbd, 0, 20, 0, False, tb.ExtraData())
    line = s.line(0)
    left_fg = line.cursor_from(0).fg
    right_bg = line.cursor_from(end_x - 2).bg
    space_bg = line.cursor_from(end_x - 1).bg
    return mod, (left_fg, right_bg, space_bg)

def check(cond, msg):
    if not cond:
        raise AssertionError(msg)

try:
    mod, cols = render_with_conf(clear_conf, tab_bar_py)
    check(
        cols == (tb.as_rgb(0x212734), tb.as_rgb(0x212734), tb.as_rgb(0x212734)),
        f"Clear_Dark mismatch: {[hex(c) for c in cols]}",
    )

    _, cols = render_with_conf(appr_conf, tab_bar_py, mod=mod)
    check(
        cols == (tb.as_rgb(0x323232), tb.as_rgb(0x323232), tb.as_rgb(0x323232)),
        f"Apprentice mismatch: {[hex(c) for c in cols]}",
    )

    _, cols = render_with_conf(over_conf, tab_bar_py, mod=mod)
    check(
        cols == (tb.as_rgb(0x123456), tb.as_rgb(0x123456), tb.as_rgb(0x123456)),
        f"tab_bar_background override mismatch: {[hex(c) for c in cols]}",
    )

    # Live patch_colors behavior on the SAME loaded module
    _, cols = render_with_conf(appr_conf, tab_bar_py, mod=mod, override_color=fdt.Color(0xAB, 0xCD, 0xEF))
    check(
        cols == (tb.as_rgb(0xABCDEF), tb.as_rgb(0xABCDEF), tb.as_rgb(0xABCDEF)),
        f"live patch_colors mismatch: {[hex(c) for c in cols]}",
    )

    print("KITTY_INTEG_OK")
except AssertionError as e:
    print(f"KITTY_INTEG_FAIL: {e}")
    sys.exit(1)
' "${TAB_BAR_PY}" "${TEST_ROOT}/clear_dark.conf" "${TEST_ROOT}/apprentice.conf" "${TEST_ROOT}/override_tab_bar_bg.conf" 2>&1)" || integ_rc=$?
  assert_eq "0" "${integ_rc}" "kitty +runpy integration test exited cleanly"
  assert_eq "KITTY_INTEG_OK" "${integ_out}" "kitty +runpy integration assertions pass"
else
  echo "[2/2] SKIP: kitty binary not found"
fi

echo
echo "Summary: ${PASS_COUNT} passed, ${FAIL_COUNT} failed"
[[ "${FAIL_COUNT}" -eq 0 ]]
