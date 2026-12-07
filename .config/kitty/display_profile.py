"""Per-display kitty overrides, chosen by the display that has the menu bar.

kitty.conf runs this script with `geninclude display_profile.py`, after
local.conf. The script prints display-profiles/<display name>.conf for the
main display (the one with the menu bar), e.g. display-profiles/CR340HDM.conf,
so settings such as text_composition_strategy can differ per monitor. When no
profile matches, it prints only a comment and the normal config applies.
Profiles are machine-local (git-ignored), like local.conf.

kitty runs .py geninclude scripts inside its own process, at startup and on
every config reload (ctrl+cmd+, or SIGUSR1). Each run records which profile it
applied, so `--sync` can tell whether kitty needs a reload after the monitor
changes; display_profile_watcher.py calls it.

Display names are the ones macOS reports (NSScreen.localizedName); `--status`
lists them.

Usage:
  geninclude display_profile.py                                  # kitty.conf
  kitty +launch ~/.config/kitty/display_profile.py --status
  kitty +launch ~/.config/kitty/display_profile.py --sync KITTY_PID [--delay S]

Environment overrides (for tests):
  KITTY_DISPLAY_PROFILE_NAME   main display name to use instead of asking
                               macOS ("" means unknown)
  KITTY_DISPLAY_PROFILE_DIR    profile directory (default: display-profiles/
                               next to this script)
  KITTY_DISPLAY_PROFILE_STATE  state directory (default:
                               ~/.cache/kitty_display_profile)
"""

# Lazy annotations: keeps this module importable by macOS /usr/bin/python3
# (3.9) for the hermetic unit tests; a no-op under kitty's bundled Python.
from __future__ import annotations

import os
import pathlib
import signal
import subprocess
import sys
import time

# JXA that prints the name of every screen, the main (menu-bar) screen first.
_JXA_SCREEN_NAMES = (
    'ObjC.import("AppKit");'
    "var s = $.NSScreen.screens, names = [];"
    "for (var i = 0; i < s.count; i++)"
    " names.push(s.objectAtIndex(i).localizedName.js);"
    'names.join("\\n")'
)
_OSASCRIPT = "/usr/bin/osascript"
_STATE_PREFIX = "active_"


def _script_path() -> pathlib.Path:
  # geninclude runs this file in-process with sys.argv[0] set to its path.
  return pathlib.Path(globals().get("__file__") or sys.argv[0]).resolve()


def profile_dir() -> pathlib.Path:
  override = os.environ.get("KITTY_DISPLAY_PROFILE_DIR")
  if override:
    return pathlib.Path(override)
  return _script_path().parent / "display-profiles"


def state_dir() -> pathlib.Path:
  override = os.environ.get("KITTY_DISPLAY_PROFILE_STATE")
  if override:
    return pathlib.Path(override)
  return pathlib.Path.home() / ".cache" / "kitty_display_profile"


def screen_names() -> list[str]:
  """Returns the display names, main (menu-bar) display first; [] if unknown."""
  override = os.environ.get("KITTY_DISPLAY_PROFILE_NAME")
  if override is not None:
    return [override] if override else []
  if sys.platform != "darwin" or not os.access(_OSASCRIPT, os.X_OK):
    return []
  try:
    out = subprocess.run(
        [_OSASCRIPT, "-l", "JavaScript", "-e", _JXA_SCREEN_NAMES],
        capture_output=True,
        text=True,
        timeout=3,
        check=False,
    ).stdout
  except (OSError, subprocess.SubprocessError):
    return []
  return [line.strip() for line in out.splitlines() if line.strip()]


def find_profile(display_name: str | None) -> pathlib.Path | None:
  """Returns display-profiles/<display_name>.conf (any letter case), if any."""
  if not display_name:
    return None
  wanted = display_name.replace("/", "_").casefold() + ".conf"
  try:
    entries = sorted(profile_dir().iterdir())
  except OSError:
    return None
  for entry in entries:
    if entry.name.casefold() == wanted and entry.is_file():
      return entry
  return None


def _key(profile: pathlib.Path | None) -> str:
  """Identifies an applied profile in the state file ("" = none)."""
  return str(profile) if profile else ""


def _state_file(pid: int) -> pathlib.Path:
  return state_dir() / f"{_STATE_PREFIX}{pid}"


def _pid_alive(pid: int) -> bool:
  try:
    os.kill(pid, 0)
  except ProcessLookupError:
    return False
  except PermissionError:
    return True
  return True


def record_active(pid: int, key: str) -> None:
  """Records that kitty `pid` loaded profile `key`; prunes dead kitty entries."""
  directory = state_dir()
  try:
    directory.mkdir(parents=True, exist_ok=True)
    for entry in directory.glob(_STATE_PREFIX + "*"):
      other = entry.name[len(_STATE_PREFIX):]
      if other.isdigit() and int(other) != pid and not _pid_alive(int(other)):
        entry.unlink(missing_ok=True)
    tmp = directory / f".{_STATE_PREFIX}{pid}.tmp"
    tmp.write_text(key + "\n", encoding="utf-8")
    tmp.replace(_state_file(pid))
  except OSError:
    pass


def read_active(pid: int) -> str | None:
  """Returns the profile key kitty `pid` last loaded, or None if unknown."""
  try:
    return _state_file(pid).read_text(encoding="utf-8").rstrip("\n")
  except OSError:
    return None


def geninclude_output(pid: int | None = None) -> str:
  """Returns the kitty config to include and records it as active for `pid`.

  Args:
    pid: kitty process that loads the output; defaults to this process, which
      is kitty itself when kitty runs this file through geninclude.

  Returns:
    A comment naming the main display, followed by its profile's contents.
  """
  names = screen_names()
  main = names[0] if names else None
  profile = find_profile(main)
  body = ""
  if profile is None:
    header = f"# display_profile.py: main display {main!r}: no profile"
  else:
    try:
      body = profile.read_text(encoding="utf-8")
      header = f"# display_profile.py: main display {main!r} -> {profile}"
    except OSError as e:
      header = f"# display_profile.py: cannot read {profile}: {e}"
      profile = None
  record_active(os.getpid() if pid is None else pid, _key(profile))
  return header + "\n" + body


def _send_reload(pid: int) -> None:
  os.kill(pid, signal.SIGUSR1)


def sync(pid: int, delay: float = 1.0) -> str:
  """Reloads kitty `pid` (SIGUSR1) if the main display needs another profile.

  Does nothing while the displays are unknown (e.g. mid-reconfiguration), so a
  transient empty screen list never drops a profile.

  Args:
    pid: the kitty process to check and reload.
    delay: seconds to wait first, letting a display change settle.

  Returns:
    A one-line description of what happened.
  """
  if delay > 0:
    time.sleep(delay)
  names = screen_names()
  if not names:
    return f"kitty {pid}: displays unknown, nothing to do"
  main = names[0]
  want = _key(find_profile(main))
  if read_active(pid) == want:
    return f"kitty {pid}: already using the profile for {main!r}"
  if not _pid_alive(pid):
    return f"kitty {pid}: not running"
  _send_reload(pid)
  return f"kitty {pid}: reloaded config for {main!r} ({want or 'no profile'})"


def status() -> str:
  """Describes the displays, their profiles and what running kittys loaded."""
  names = screen_names()
  out = ["Displays (main first):" if names else "Displays: unknown"]
  for i, name in enumerate(names):
    marker = "*" if i == 0 else " "
    out.append(f"  {marker} {name}: {find_profile(name) or 'no profile'}")
  out.append(f"Profile directory: {profile_dir()}")
  directory = state_dir()
  entries = sorted(directory.glob(_STATE_PREFIX + "*")) if directory.is_dir() else []
  for entry in entries:
    pid = entry.name[len(_STATE_PREFIX):]
    if pid.isdigit() and _pid_alive(int(pid)):
      out.append(f"kitty {pid} loaded: {read_active(int(pid)) or 'no profile'}")
  return "\n".join(out)


def main(argv: list[str]) -> int:
  if "--sync" in argv:
    try:
      pid = int(argv[argv.index("--sync") + 1])
      delay = float(argv[argv.index("--delay") + 1]) if "--delay" in argv else 1.0
    except (IndexError, ValueError):
      print("usage: display_profile.py --sync KITTY_PID [--delay SECONDS]",
            file=sys.stderr)
      return 2
    print(sync(pid, delay))
    return 0
  if "--status" in argv:
    print(status())
    return 0
  print(geninclude_output())
  return 0


if __name__ == "__main__":
  if len(sys.argv) > 1:
    sys.exit(main(sys.argv[1:]))
  # geninclude: runs inside kitty's process, so never raise or exit here.
  try:
    main([])
  except Exception as e:  # pylint: disable=broad-except
    print(f"# display_profile.py failed: {e}")
