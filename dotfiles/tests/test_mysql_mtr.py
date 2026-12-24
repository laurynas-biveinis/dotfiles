"""Regression tests for the MySQL test runner wrappers."""

import tempfile
import unittest
from pathlib import Path

from mysql_work_test_utils import run_sourced_zsh


class MysqlMtrTest(unittest.TestCase):
    """Run the wrappers in a scratch directory with MTR stubbed."""

    def test_macos_mtr_preserves_asan_options(self):
        """Caller options must follow the ODR default so they can override it."""
        with tempfile.TemporaryDirectory() as root:
            stub = Path(root, "mtr")
            stub.write_text(
                '#!/bin/bash\nset -euo pipefail\nprintf "%s\\n" "$ASAN_OPTIONS"\n',
                encoding="utf-8",
            )
            stub.chmod(0o755)
            result = run_sourced_zsh(
                r"""
set -eu
OSTYPE=darwin
source "$1"
mktemp() { print -r -- "$PWD"; }
unset ASAN_OPTIONS
mtr main.test
export ASAN_OPTIONS=halt_on_error=0:detect_odr_violation=1
mtr main.test
""",
                "mysql-mtr-test",
                cwd=root,
            )
        self.assertEqual(
            (result.returncode, result.stdout.splitlines(), result.stderr),
            (
                0,
                [
                    "detect_odr_violation=0",
                    "detect_odr_violation=0:halt_on_error=0:detect_odr_violation=1",
                ],
                "",
            ),
        )

    def check_cmtr(self, files, core_command, tmp_command):
        """Check both cleanup commands and the subsequent test run."""
        with tempfile.TemporaryDirectory() as root:
            Path(root, "test-cores").mkdir()
            Path(root, "test-tmp").mkdir()
            for name in files:
                Path(root, name).touch()
            result = run_sourced_zsh(
                r"""
source <(sed 's|/tmp/|test-tmp/|g; s|/cores/|test-cores/|g' "$1") || exit 1
path=()
killall() { :; }
rm() { print -r -- rm "$@"; }
mtr() { print -r -- mtr "$@"; }
cmtr main.test
""",
                "mysql-mtr-test",
                cwd=root,
            )
        fixed = (
            "test-tmp/mysql-unique-ids test-tmp/mysqlx.sock test-tmp/mysqlx.sock.lock"
        )
        self.assertEqual(
            (result.returncode, result.stdout.splitlines(), result.stderr),
            (0, [core_command, f"{tmp_command} {fixed}", "mtr main.test"], ""),
        )

    def test_cmtr_without_leftovers(self):
        """With default Zsh options and no rmcores alias, cmtr must reach mtr."""
        self.check_cmtr((), "rm -rf", "rm -rf")

    def test_cmtr_with_leftovers(self):
        """Remove matching files and leave unrelated temporary files alone."""
        self.check_cmtr(
            (
                "test-cores/core.1",
                "test-tmp/mtr-1",
                "test-tmp/router-1",
                "test-tmp/mysqld-1",
                "test-tmp/other",
            ),
            "rm -rf test-cores/core.1",
            "rm -rf test-tmp/mtr-1 test-tmp/router-1 test-tmp/mysqld-1",
        )


if __name__ == "__main__":
    unittest.main()
