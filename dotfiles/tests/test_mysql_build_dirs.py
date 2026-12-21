"""Regression tests for creating and iterating over MySQL build directories."""

import shutil
import tempfile
import unittest
from pathlib import Path

from mysql_work_test_utils import run_sourced_zsh


class MysqlBuildDirsTest(unittest.TestCase):
    """Run the build directory commands in a scratch tree."""

    def setUp(self):
        self.root = Path(tempfile.mkdtemp(prefix="mysql build dirs ")).resolve()
        self.addCleanup(shutil.rmtree, self.root)

    def run_build(self, commands):
        """Run build commands in a MySQL source tree without Git or Homebrew."""
        (self.root / "MYSQL_VERSION").write_text(
            "MYSQL_VERSION_MAJOR=8\nMYSQL_VERSION_MINOR=0\nMYSQL_VERSION_PATCH=46\n",
            encoding="utf-8",
        )
        return run_sourced_zsh(
            r"""
set -eu
OSTYPE=linux-gnu
fpath=("${1:h:h}/functions" $fpath)
source "$1"
setopt pushd_silent
git() { return 1; }
ninja() { print -u2 "Unexpected rebuild"; }
""" + commands,
            "mysql-build-test",
            cwd=self.root,
        )

    def test_rejected_type_removes_only_new_directory(self):
        """A typo must leave a pre-existing empty directory alone."""
        build_dir = self.root / "_build-dbug"

        def reject_build(command, expected_dir):
            result = self.run_build(f"""
rc=0
{command} || rc=$?
print -r -- "$PWD"
exit $rc
""")
            self.assertEqual(
                (result.returncode, result.stdout, result.stderr),
                (
                    1,
                    f"Configuring MySQL 8.0.46\n{expected_dir}\n",
                    "Must choose one of debug, release, benchmark\n",
                ),
            )

        reject_build("mysql_build dbug", self.root)
        self.assertFalse(build_dir.exists())
        build_dir.mkdir()
        reject_build("mysql_build dbug", build_dir)
        reject_build("mysql_build_all", self.root)
        self.assertEqual(list(build_dir.iterdir()), [])

    def test_type_rejected_inside_build_directory(self):
        """A type must not be silently ignored in an existing build directory."""
        (self.root / "_build-debug").mkdir()
        result = self.run_build(r"""
cd _build-debug
mysql_build release
""")
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (1, "", "Build type given but already in a build dir\n"),
        )

    def test_submodules_update_before_directory_creation(self):
        """Stopping a slow submodule update must not leave a build directory."""
        result = self.run_build(r"""
git() { [[ $1 == rev-parse ]] || { print -r -- "$PWD" _build-*(N); return 42; }; }
mysql_build debug
""")
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (42, f"{self.root}\n", ""),
        )

    def test_failed_cmake_keeps_hidden_output(self):
        """A hidden diagnostic makes the new default directory worth inspecting."""
        result = self.run_build(r"""
cmake() { print failure > .diagnostic; return 42; }
rc=0
mysql_build || rc=$?
print -r -- "$PWD"
exit $rc
""")
        build_dir = self.root / "_build-debug"
        self.assertEqual((result.returncode, result.stderr), (42, ""))
        self.assertEqual(result.stdout.splitlines()[-1], str(build_dir))
        self.assertEqual(
            (build_dir / ".diagnostic").read_text(encoding="utf-8"), "failure\n"
        )

    def test_failed_build_without_errexit(self):
        """A failed ninja must fail mysql_build in an interactive shell too."""
        result = self.run_build(r"""
set +e
cmake() { : > build.ninja; }
ninja() { return 42; }
mysql_build debug
""")
        self.assertEqual((result.returncode, result.stderr), (42, ""))
        self.assertEqual(
            (self.root / "compile_commands.json").readlink(),
            Path("_build-debug/compile_commands.json"),
        )

    def test_errexit_stops_before_ninja(self):
        """Keep errexit active while linking compile commands and rebuilding."""
        for command in ("ln", "rm"):
            with self.subTest(command=command):
                result = self.run_build(f"""
cmake() {{ return 0; }}
{command}() {{ return 42; }}
mysql_build debug-{command}
""")
                self.assertEqual((result.returncode, result.stderr), (42, ""))
                self.assertTrue((self.root / f"_build-debug-{command}").is_dir())

    def test_loop_variable_stays_local(self):
        """The calling shell must not keep the loop's build_dir afterwards."""
        (self.root / "_build-a").mkdir()
        (self.root / "_build-b").mkdir()
        result = run_sourced_zsh(
            r"""
source "$1"
setopt pushd_silent
visit() { print -r -- "${PWD:t}"; }
for_all_build_dirs visit
print -r -- "${build_dir-unset}"
""",
            "mysql-build-dirs-test",
            cwd=self.root,
        )
        self.assertEqual(
            (result.returncode, result.stdout, result.stderr),
            (0, "_build-a\n_build-b\nunset\n", ""),
        )


if __name__ == "__main__":
    unittest.main()
