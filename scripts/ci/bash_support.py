# SPDX-License-Identifier: AGPL-3.0-or-later
"""Locate the bash that the scripts/ci tests must use.

On Windows a bare `bash` in a subprocess call resolves to
`System32/bash.exe` (WSL) whatever PATH says, and WSL cannot open `C:/...`
paths. The tests need the Git for Windows bash instead.
"""

from __future__ import annotations

import os
import shutil
import subprocess
from pathlib import Path


def _find_bash() -> str | None:
    if os.name != "nt":
        return shutil.which("bash")
    if shutil.which("git") is None:
        return None
    # <root>/mingw64/libexec/git-core
    exec_path = subprocess.run(
        ["git", "--exec-path"], capture_output=True, text=True, check=True
    ).stdout.strip()
    candidate = Path(exec_path).parents[2] / "usr" / "bin" / "bash.exe"
    return str(candidate) if candidate.is_file() else None


BASH = _find_bash()


def bash_path(*first: Path | str, ambient: str | None = None) -> str:
    """PATH for a bash test: `first`, then bash's own tools, then `ambient`.

    The Git for Windows tools must precede System32, which has its own
    `find` and `sort`.
    """
    entries = [str(entry) for entry in first]
    if os.name == "nt" and BASH is not None:
        entries.append(str(Path(BASH).parent))
    entries.append(os.environ["PATH"] if ambient is None else ambient)
    return os.pathsep.join(entries)
