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
"""Test the class Util()."""

import json
import os
import subprocess
import tempfile
from pathlib import Path

import pytest

TEST_FILES_DIRECTORY: Path = Path("./tests/files")
FAILURE_FILE: Path = TEST_FILES_DIRECTORY / "check_parens_error.el"
SUCCESS_FILE: Path = TEST_FILES_DIRECTORY / "good.el"
SUCCESS_FILE_INDENTED: Path = TEST_FILES_DIRECTORY / "good_indented.el"

SCRIPT_BYTE_COMPILE: Path = Path("hooks/elisp-byte-compile.py")
SCRIPT_CHECK_BYTE_COMPILE: Path = Path("hooks/elisp-check-byte-compile.py")
SCRIPT_CHECK_NATIVE_COMPILE: Path = Path("hooks/elisp-check-native-compile.py")
SCRIPT_CHECK_PARENS: Path = Path("hooks/elisp-check-parens.py")
SCRIPT_INDENT: Path = Path("hooks/elisp-indent.py")

# Name of the global configuration file, located in the home directory
GLOBAL_CONFIG_FILE: str = ".pre-commit-elisp.el"


def run_hook(
    script: Path, *files: Path, cwd: Path | None = None, home: Path | None = None
) -> subprocess.CompletedProcess[str]:
    """Run an Elisp hook script on one or more files.

    :param script: The path to the script.
    :type script: Path
    :param files: The paths to the files to process.
    :type files: Path
    :param cwd: The working directory of the hook process, which determines
        the Git repository the hook applies its local variables to. Defaults
        to the current directory.
    :type cwd: Path | None
    :param home: The HOME environment variable of the hook process, which
        selects the global configuration file to load. Defaults to the
        current environment.
    :type home: Path | None
    :return: The completed process result.
    :rtype: subprocess.CompletedProcess[str]
    """
    cmd: list[str] = ["python", str(script)] + [str(f) for f in files]

    env: dict[str, str] = dict(os.environ)
    if home is not None:
        env["HOME"] = str(home)

    result: subprocess.CompletedProcess[str] = subprocess.run(
        cmd,
        capture_output=True,
        check=False,
        text=True,
        cwd=str(cwd) if cwd is not None else None,
        env=env,
    )
    print(result.stdout)
    print(result.stderr)
    return result


def setup_scratch_repository(base_dir: Path) -> Path:
    """Create a Git repository without any local variables.

    :param base_dir: The base temporary directory.
    :type base_dir: Path
    :return: The path to the Git repository directory.
    :rtype: Path
    """
    repo_dir: Path = base_dir / "repo"
    repo_dir.mkdir(parents=True, exist_ok=True)
    subprocess.run(["git", "init"], cwd=str(repo_dir), capture_output=True, check=True)
    return repo_dir


def setup_scratch_home(
    base_dir: Path, global_config_content: str | None = None
) -> Path:
    """Create a home directory, optionally with a global configuration file.

    :param base_dir: The base temporary directory.
    :type base_dir: Path
    :param global_config_content: The Elisp content of the
        ~/.pre-commit-elisp.el file. The global configuration file is not
        created when it is None.
    :type global_config_content: str | None
    :return: The path to the home directory.
    :rtype: Path
    """
    home_dir: Path = base_dir / "home"
    home_dir.mkdir(parents=True, exist_ok=True)

    if global_config_content is not None:
        (home_dir / GLOBAL_CONFIG_FILE).write_text(
            global_config_content, encoding="utf-8"
        )

    return home_dir


def elisp_string(value: str) -> str:
    """Return a value as an Elisp double-quoted string literal.

    Backslashes and double quotes are escaped, so that a path interpolated in
    the content of a generated Elisp file cannot break the Elisp reader.

    :param value: The string to convert.
    :type value: str
    :return: The Elisp string literal, including its quotes.
    :rtype: str
    """
    return json.dumps(value, ensure_ascii=False)


def write_warning_file(directory: Path) -> Path:
    """Write an Elisp file that triggers a byte-compiler warning.

    A free variable triggers a warning but is syntactically valid.

    :param directory: The directory of the Elisp file.
    :type directory: Path
    :return: The path to the Elisp file.
    :rtype: Path
    """
    warning_file: Path = directory / "warning.el"
    warning_file.write_text(
        ";;; warning.el -*- lexical-binding: t -*-\n"
        "(defun pre-commit-elisp-test-warning ()\n"
        "  pre-commit-elisp-test-unbound-variable)\n"
        "(provide 'pre-commit-elisp-test-warning)\n"
        ";;; warning.el ends here\n",
        encoding="utf-8",
    )
    return warning_file


# -----------------------------------------------------------------------------
# CHECK BYTE COMPILE
# -----------------------------------------------------------------------------


def test_check_byte_compile_success() -> None:
    """Byte-compile a good Elisp file.

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_CHECK_BYTE_COMPILE, SUCCESS_FILE
    )
    assert result.returncode == 0


def test_check_byte_compile_failure() -> None:
    """Byte-compile a file that should fail (if any).

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_CHECK_BYTE_COMPILE, FAILURE_FILE
    )
    assert result.returncode != 0


# -----------------------------------------------------------------------------
# BYTE COMPILE
# -----------------------------------------------------------------------------


def test_byte_compile_success() -> None:
    """Byte-compile a good Elisp file.

    :return: None.
    :rtype: None
    """
    elc_file: Path = Path(str(SUCCESS_FILE) + "c")
    elc_file.unlink(missing_ok=True)

    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_BYTE_COMPILE, SUCCESS_FILE
    )
    assert result.returncode == 0
    assert elc_file.exists()


def test_byte_compile_failure() -> None:
    """Byte-compile a file that should fail (if any).

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_BYTE_COMPILE, FAILURE_FILE
    )
    assert result.returncode != 0


# -----------------------------------------------------------------------------
# CHECK NATIVE COMPILE
# -----------------------------------------------------------------------------


def test_check_native_compile_success() -> None:
    """Native-compile a good Elisp file.

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_CHECK_NATIVE_COMPILE, SUCCESS_FILE
    )
    assert result.returncode == 0


def test_check_native_compile_failure() -> None:
    """Native-compile a file that should fail.

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_CHECK_NATIVE_COMPILE, FAILURE_FILE
    )
    assert result.returncode != 0


# -----------------------------------------------------------------------------
# CHECK PARENS
# -----------------------------------------------------------------------------


def test_check_parens_success() -> None:
    """Check parentheses on a correct file.

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_CHECK_PARENS, SUCCESS_FILE
    )
    assert result.returncode == 0


def test_check_parens_failure() -> None:
    """Check parentheses on a correct file.

    :return: None.
    :rtype: None
    """
    result: subprocess.CompletedProcess[str] = run_hook(
        SCRIPT_CHECK_PARENS, FAILURE_FILE
    )
    assert result.returncode != 0


# -----------------------------------------------------------------------------
# INDENT
# -----------------------------------------------------------------------------


def test_indent() -> None:
    """Run indent hook and verify indentation changed the content.

    :return: None.
    :rtype: None
    """
    original_content: str = SUCCESS_FILE.read_text(encoding="utf-8")

    with tempfile.NamedTemporaryFile(delete=False, suffix=".el") as tmp:
        tmp_path: Path = Path(tmp.name)
        tmp.write(original_content.encode("utf-8"))

    try:
        result: subprocess.CompletedProcess[str] = run_hook(SCRIPT_INDENT, tmp_path)
        assert result.returncode == 0

        expected_content: str = SUCCESS_FILE_INDENTED.read_text(encoding="utf-8")
        new_content: str = tmp_path.read_text(encoding="utf-8")

        assert expected_content == new_content
    finally:
        tmp_path.unlink(missing_ok=True)


# -----------------------------------------------------------------------------
# GLOBAL CONFIGURATION FILE (~/.pre-commit-elisp.el)
# -----------------------------------------------------------------------------


def test_global_configuration_absent() -> None:
    """Run a hook when ~/.pre-commit-elisp.el does not exist.

    :return: None.
    :rtype: None
    """
    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)
        home_dir: Path = setup_scratch_home(base_dir)
        warning_file: Path = write_warning_file(repo_dir)

        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_CHECK_BYTE_COMPILE.resolve(),
            warning_file,
            cwd=repo_dir,
            home=home_dir,
        )
        assert result.returncode == 0
        assert str(home_dir / GLOBAL_CONFIG_FILE) not in result.stderr


def test_global_configuration_is_loaded() -> None:
    """Apply the variables set by ~/.pre-commit-elisp.el to the hooks.

    :return: None.
    :rtype: None
    """
    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)
        home_dir: Path = setup_scratch_home(
            base_dir, "(setq pre-commit-elisp-error-on-compile-warning t)\n"
        )
        warning_file: Path = write_warning_file(repo_dir)

        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_CHECK_BYTE_COMPILE.resolve(),
            warning_file,
            cwd=repo_dir,
            home=home_dir,
        )
        assert result.returncode != 0
        assert str(home_dir / GLOBAL_CONFIG_FILE) in result.stderr
        assert "reference to free variable" in result.stderr


def test_global_configuration_dir_locals_precedence() -> None:
    """Let .dir-locals.el of the repository override ~/.pre-commit-elisp.el.

    :return: None.
    :rtype: None
    """
    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)
        home_dir: Path = setup_scratch_home(
            base_dir, "(setq pre-commit-elisp-error-on-compile-warning t)\n"
        )
        warning_file: Path = write_warning_file(repo_dir)

        (repo_dir / ".dir-locals.el").write_text(
            "((nil . ((pre-commit-elisp-error-on-compile-warning . nil))))",
            encoding="utf-8",
        )

        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_CHECK_BYTE_COMPILE.resolve(),
            warning_file,
            cwd=repo_dir,
            home=home_dir,
        )
        assert result.returncode == 0


@pytest.mark.parametrize("library_name", ["global-elisp", "global-elisp\\libs"])
def test_global_configuration_load_path(library_name: str) -> None:
    """Extend load-path from ~/.pre-commit-elisp.el.

    The library directory name is tested with and without a backslash, because
    the path is interpolated in the Elisp content of the generated global
    configuration file.

    :param library_name: The name of the directory to add to load-path.
    :type library_name: str
    :return: None.
    :rtype: None
    """
    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)
        home_dir: Path = setup_scratch_home(base_dir)

        library_dir: Path = base_dir / library_name
        library_dir.mkdir(parents=True, exist_ok=True)
        (library_dir / "global-lib.el").write_text(
            ";;; global-lib.el -*- lexical-binding: t -*-\n"
            "(provide 'global-lib)\n"
            ";;; global-lib.el ends here\n",
            encoding="utf-8",
        )

        use_file: Path = repo_dir / "use.el"
        use_file.write_text(
            ";;; use.el -*- lexical-binding: t -*-\n"
            "(require 'global-lib)\n"
            "(provide 'use)\n"
            ";;; use.el ends here\n",
            encoding="utf-8",
        )

        # Without the global configuration file, the library is unreachable
        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_CHECK_BYTE_COMPILE.resolve(), use_file, cwd=repo_dir, home=home_dir
        )
        assert result.returncode != 0

        load_path_entry: str = elisp_string(str(library_dir))

        (home_dir / GLOBAL_CONFIG_FILE).write_text(
            f"(add-to-list (quote load-path) {load_path_entry})\n", encoding="utf-8"
        )

        result = run_hook(
            SCRIPT_CHECK_BYTE_COMPILE.resolve(), use_file, cwd=repo_dir, home=home_dir
        )
        assert result.returncode == 0


def test_global_configuration_error_is_fatal() -> None:
    """Fail the hooks when ~/.pre-commit-elisp.el cannot be loaded.

    :return: None.
    :rtype: None
    """
    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)
        home_dir: Path = setup_scratch_home(
            base_dir, '(setq pre-commit-elisp-load-path ("unbalanced\n'
        )
        warning_file: Path = write_warning_file(repo_dir)

        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_CHECK_BYTE_COMPILE.resolve(),
            warning_file,
            cwd=repo_dir,
            home=home_dir,
        )
        assert result.returncode != 0
        assert str(home_dir / GLOBAL_CONFIG_FILE) in result.stderr


def test_global_configuration_indent_hook() -> None:
    """Apply the variables set by ~/.pre-commit-elisp.el to elisp-indent.

    :return: None.
    :rtype: None
    """
    messy_content: str = (
        ";;; messy.el -*- lexical-binding: t -*-\n"
        "(defun pre-commit-elisp-test-messy ()\n"
        '(message "messy"))\n'
        "(provide 'pre-commit-elisp-test-messy)\n"
        ";;; messy.el ends here\n"
    )

    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)

        messy_file: Path = repo_dir / "messy.el"
        messy_file.write_text(messy_content, encoding="utf-8")
        home_dir: Path = setup_scratch_home(base_dir)

        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_INDENT.resolve(), messy_file, cwd=repo_dir, home=home_dir
        )
        assert result.returncode == 0
        assert (
            messy_file.read_text(encoding="utf-8").splitlines()[2]
            == '  (message "messy"))'
        )

        home_dir = setup_scratch_home(base_dir, "(setq lisp-indent-offset 4)\n")
        messy_file.write_text(messy_content, encoding="utf-8")

        result = run_hook(
            SCRIPT_INDENT.resolve(), messy_file, cwd=repo_dir, home=home_dir
        )
        assert result.returncode == 0
        assert (
            messy_file.read_text(encoding="utf-8").splitlines()[2]
            == '    (message "messy"))'
        )


def test_global_configuration_check_parens_hook() -> None:
    """Load ~/.pre-commit-elisp.el from the elisp-check-parens hook.

    :return: None.
    :rtype: None
    """
    with tempfile.TemporaryDirectory() as tmp_dir:
        base_dir: Path = Path(tmp_dir)
        repo_dir: Path = setup_scratch_repository(base_dir)
        home_dir: Path = setup_scratch_home(
            base_dir, '(setq pre-commit-elisp-load-path ("unbalanced\n'
        )

        valid_file: Path = repo_dir / "valid.el"
        valid_file.write_text(
            ";;; valid.el -*- lexical-binding: t -*-\n"
            "(defun pre-commit-elisp-test-valid ()\n"
            '  (message "valid"))\n'
            "(provide 'pre-commit-elisp-test-valid)\n"
            ";;; valid.el ends here\n",
            encoding="utf-8",
        )

        # The file is syntactically valid, yet the hook must fail because it
        # loads the broken global configuration file
        result: subprocess.CompletedProcess[str] = run_hook(
            SCRIPT_CHECK_PARENS.resolve(), valid_file, cwd=repo_dir, home=home_dir
        )
        assert result.returncode != 0
        assert str(home_dir / GLOBAL_CONFIG_FILE) in result.stderr

        (home_dir / GLOBAL_CONFIG_FILE).unlink()

        result = run_hook(
            SCRIPT_CHECK_PARENS.resolve(), valid_file, cwd=repo_dir, home=home_dir
        )
        assert result.returncode == 0


# -----------------------------------------------------------------------------
# ERROR ON COMPILE WARN
# -----------------------------------------------------------------------------

# TODO: add these tests
# def setup_warning_env(base_dir: Path, strict: bool) -> Path:
#     """Set up a temporary Git repository with a file that triggers warnings.
#
#     :param base_dir: The base temporary directory.
#     :type base_dir: Path
#     :param strict: Whether to enable strict warning checks.
#     :type strict: bool
#     :return: The path to the Elisp file with a warning.
#     :rtype: Path
#     """
#     subprocess.run(
#         ["git", "init"], cwd=str(base_dir), capture_output=True, check=True
#     )
#
#     dir_locals: Path = base_dir / ".dir-locals.el"
#     if strict:
#         dir_locals.write_text(
#             "((nil . ((pre-commit-elisp-error-on-compile-warning . t))))",
#             encoding="utf-8"
#         )
#     else:
#         dir_locals.write_text(
#             "((nil . ((pre-commit-elisp-error-on-compile-warning . nil))))",
#             encoding="utf-8"
#         )
#
#     warning_file: Path = base_dir / "warning.el"
#     # Free variable triggers a byte-compiler warning but is syntactically valid
#     warning_file.write_text(
#         "(defun my-test-warn () my-unbound-variable)\n",
#         encoding="utf-8"
#     )
#     return warning_file
#
#
# def test_error_on_compile_warn_strict() -> None:
#     """Test that compilation fails when strict mode is enabled.
#
#     :return: None.
#     :rtype: None
#     """
#     with tempfile.TemporaryDirectory() as tmp_dir:
#         tmp_path: Path = Path(tmp_dir)
#         warning_file: Path = setup_warning_env(tmp_path, strict=True)
#         script_absolute: Path = SCRIPT_CHECK_BYTE_COMPILE.resolve()
#
#         result: subprocess.CompletedProcess[str] = run_hook(
#             script_absolute, warning_file)
#         assert result.returncode != 0
#
#
# def test_error_on_compile_warn_lenient() -> None:
#     """Test that compilation succeeds when strict mode is disabled.
#
#     :return: None.
#     :rtype: None
#     """
#     with tempfile.TemporaryDirectory() as tmp_dir:
#         tmp_path: Path = Path(tmp_dir)
#         warning_file: Path = setup_warning_env(tmp_path, strict=False)
#         script_absolute: Path = SCRIPT_CHECK_BYTE_COMPILE.resolve()
#
#         result: subprocess.CompletedProcess[str] = run_hook(
#             script_absolute, warning_file)
#         assert result.returncode == 0
