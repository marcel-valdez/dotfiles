"""Python 3.9 compatibility shims for macOS /usr/bin/python3 (Xcode's 3.9).

The package targets Python 3.11+, but the gMac only ships 3.9:
  - ``tomllib`` is stdlib from 3.11; older interpreters use its ``tomli``
    backport, which setup_tmux_notify_venv.sh installs there.
  - ``dataclass(slots=True)`` needs 3.10; older interpreters get plain
    dataclasses (``frozen=True`` still blocks attribute assignment).
"""

from __future__ import annotations

import sys
from typing import Any

if sys.version_info >= (3, 11):
    import tomllib
else:
    import tomli as tomllib

DATACLASS_SLOTS: dict[str, Any] = (
    {"slots": True} if sys.version_info >= (3, 10) else {}
)

__all__ = ["DATACLASS_SLOTS", "tomllib"]
