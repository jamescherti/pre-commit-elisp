#!/usr/bin/env python
#
# Author: James Cherti
# URL: https://github.com/jamescherti/pre-commit-elisp
#
# License:
# --------
# Copyright (C) 2025-2026 James Cherti
#
# Distributed under terms of the GNU General Public License version 3.
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.
#
"""The pre-commit-elisp library."""

import os
import subprocess
import sys
from pathlib import Path

SCRIPT_DIR = Path(__file__).resolve().parent

# Path to pre-commit-elisp.el (same directory as this script)
PRE_COMMIT_ELISP_LIB = str(SCRIPT_DIR / "pre-commit-elisp.el")

ENV = os.environ.copy()
ENV["PRE_COMMIT_ELISP_LIB"] = PRE_COMMIT_ELISP_LIB


def run_elisp(elisp_code: str) -> int:
    """Run the elisp_code Elisp code."""
    pre_commit_elisp_lib = ENV["PRE_COMMIT_ELISP_LIB"]
    if not Path(pre_commit_elisp_lib).exists():
        print(
            "Error: PRE_COMMIT_ELISP_LIB environment variable is not set "
            "or points to a non-existent file.",
            file=sys.stderr,
        )
        sys.exit(1)

    # Build Emacs command
    cmd = ["emacs", "--batch", "--eval", elisp_code, *sys.argv[1:]]

    # Run Emacs
    returncode = 0
    try:
        result = subprocess.run(cmd, env=ENV, check=True)
        returncode = result.returncode
    except subprocess.CalledProcessError as err:
        returncode = err.returncode
        print(f"Error: {err}", file=sys.stderr)

    return int(returncode)
