"""Kitty watcher: re-applies per-display overrides after the monitor changes.

kitty.conf includes display_profile.py with `geninclude`, which picks
display-profiles/<main display>.conf whenever the config loads: at startup and
on reloads. This watcher handles switching monitors while kitty keeps running.
When a kitty window gains focus and macOS has rewritten its display-arrangement
file since the last check (it does whenever the set of displays changes), it
runs `display_profile.py --sync <kitty pid>` in the background. That reloads
the config (SIGUSR1) only if the main display now needs a different profile,
so cmd+= / cmd+- font-size changes survive everything else.

Usage Example:
  # Loaded for every window by os-macos.conf:
  #   watcher display_profile_watcher.py
"""

# Lazy annotations: keeps this module importable by macOS /usr/bin/python3
# (3.9) for the hermetic unit tests; a no-op under kitty's bundled Python.
from __future__ import annotations

from collections.abc import Mapping
import glob
import os
import subprocess
import sys
import time

# Written by macOS (WindowServer) whenever the display configuration changes.
ARRANGEMENT_GLOB = os.path.expanduser(
    "~/Library/Preferences/ByHost/com.apple.windowserver.displays.*.plist"
)
# Without that file, check at most this often.
FALLBACK_INTERVAL_S = 60.0
PROFILE_SCRIPT = os.path.join(
    os.path.dirname(
        os.path.abspath(
            globals().get("__file__")
            or os.path.expanduser("~/.config/kitty/display_profile_watcher.py")
        )
    ),
    "display_profile.py",
)

_last_mtime: float | None = None
_last_check = float("-inf")


def _arrangement_mtime() -> float | None:
  mtimes = []
  for path in glob.glob(ARRANGEMENT_GLOB):
    try:
      mtimes.append(os.stat(path).st_mtime)
    except OSError:
      pass
  return max(mtimes) if mtimes else None


def _display_setup_may_have_changed(now: float) -> bool:
  """True on the first call and whenever the arrangement file changed."""
  global _last_mtime, _last_check
  mtime = _arrangement_mtime()
  if mtime is None:
    changed = now - _last_check >= FALLBACK_INTERVAL_S
  else:
    changed = mtime != _last_mtime
    _last_mtime = mtime
  if changed:
    _last_check = now
  return changed


def on_focus_change(
    boss: object,
    window: object,
    data: Mapping[str, object],
) -> None:
  """Starts a background profile sync when the display setup changed.

  Args:
    boss: kitty Boss (unused).
    window: kitty Window whose focus changed (unused).
    data: Event dictionary; `focused` is True when the window gained focus.

  Usage Example:
    >>> # Invoked automatically by kitty on every focus change.
  """
  del boss, window
  if not data.get("focused"):
    return
  if not _display_setup_may_have_changed(time.monotonic()):
    return
  try:
    # sys.executable is the kitty binary here; `+launch` runs the script with
    # kitty's bundled Python.
    subprocess.Popen(
        [sys.executable, "+launch", PROFILE_SCRIPT, "--sync", str(os.getpid())],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        start_new_session=True,
    )
  except OSError:
    pass
