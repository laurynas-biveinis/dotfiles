"""Regression tests for nightly build and script failure handling."""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from mysql_work_test_utils import SOURCE_STUBS

REPO = Path(__file__).resolve().parents[2]

COMMAND_STUB = r"""#!/bin/sh
call="${0##*/} $*"
echo "$call" >>"$NIGHTLY_TEST_CALLS"
if [ "$1" = list ]; then
	printf 'Package Version Latest Type\n------- ------- ------ -----\n'
	echo "foo 1.0 2.0 wheel"
fi
case "$call" in
"$NIGHTLY_TEST_FAILED_CALL"*) exit 1 ;;
esac
"""


def write_executable(path, text):
    """Write an executable file."""
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)


def make_fetchworksrc_functions(root):
    """Put the shared defaults on the test fpath alongside the stubs."""
    functions = root / "functions"
    functions.mkdir()
    (functions / "mysql_export_build_defaults").symlink_to(
        REPO / "mysql-work/.zsh.d/functions/mysql_export_build_defaults"
    )
    return functions


def worktree_build_calls(worktree):
    """Return the calls a full build of one test worktree records."""
    return (
        f"unlink:1:{worktree}",
        f"build:{worktree}/_build-a",
        f"build:{worktree}/_build-b",
        f"relink:1:{worktree}",
    )


class ScriptTestCase(unittest.TestCase):
    """Run a repository Zsh script in an isolated home that records calls."""

    def setUp(self):
        self.root = Path(tempfile.mkdtemp(prefix="nightly-test-")).resolve()
        self.addCleanup(shutil.rmtree, self.root)
        self.calls = self.root / "calls"

    def run_script(self, script, env):
        """Run the script with the test home and env added to the environment."""
        self.calls.write_text("", encoding="utf-8")
        return subprocess.run(
            ["/bin/zsh", str(REPO / script)],
            env={
                **os.environ,
                "HOME": str(self.root),
                "ZDOTDIR": str(self.root),
                "NIGHTLY_TEST_CALLS": str(self.calls),
                **env,
            },
            cwd=self.root,
            check=False,
            capture_output=True,
            text=True,
            timeout=30,
        )

    def recorded_calls(self):
        """Return the calls the stubs recorded during the last run."""
        return self.calls.read_text(encoding="utf-8").splitlines()


class NightlyTestCase(ScriptTestCase):
    """Run the real scripts with isolated worktrees and external dependencies."""

    def setUp(self):
        super().setUp()
        self.nightly = self.root / ".nightly"
        self.nightly.mkdir()
        self.functions = make_fetchworksrc_functions(self.root)
        for worktree in ("first", "second"):
            for build in ("_build-a", "_build-b"):
                (self.root / worktree / build).mkdir(parents=True)
        (self.root / ".zshenv").write_text(
            r"""
fpath=("$HOME/functions")
WORK_SRC_ROOT=$HOME
WORK_REPOS_TO_PULL=()
WORK_TREES_TO_UPDATE=(first second)
git() { return 0; }
cf_off() { return 0; }
cf_on() { return 0; }
record() {
    print -r -- "$1" >> "$NIGHTLY_TEST_CALLS"
    [[ $1 != "$NIGHTLY_TEST_FAILED_CALL"* ]]
}
ninja() {
    print -ru2 -- "ninja:${PWD:h:t}/${PWD:t}"
    record "build:${PWD:h:t}/${PWD:t}"
}
""",
            encoding="utf-8",
        )
        for name, body in {
            "is_on_ac": "return 0",
            "mysql_unlink_googletest": "return 0",
            "mysql_need_openssl_unlink_workaround": (
                '[[ "version:${PWD:t}" != "$NIGHTLY_TEST_FAILED_CALL"* ]] && print 1'
            ),
            "mysql_maybe_unlink_openssl": 'record "unlink:$1:${PWD:t}"',
            "mysql_relink_openssl": 'record "relink:$1:${PWD:t}"',
        }.items():
            (self.functions / name).write_text(body + "\n", encoding="utf-8")
        (self.functions / "mysql_lock_openssl_workaround").symlink_to(
            REPO / "mysql-work/.zsh.d/functions/mysql_lock_openssl_workaround"
        )
        write_executable(
            self.nightly / "01fetchworksrc",
            r"""#!/bin/zsh
"$NIGHTLY_TEST_FETCHWORKSRC"
fetch_status=$?
print -r -- "fetch-exit:$fetch_status" >> "$NIGHTLY_TEST_CALLS"
exit $fetch_status
""",
        )
        write_executable(
            self.nightly / "02after",
            '#!/bin/zsh\nprint after >> "$NIGHTLY_TEST_CALLS"\n',
        )

    def run_nightly(self, failed_call="build:first/_build-a"):
        """Run nightly using only the test home's scripts and configuration."""
        return self.run_script(
            "nightly/usr/bin/nightly",
            {
                "NIGHTLY_TEST_FAILED_CALL": failed_call,
                "NIGHTLY_TEST_FETCHWORKSRC": str(
                    REPO / "mysql-work/usr/bin/fetchworksrc"
                ),
            },
        )

    def run_mysql_work_driver(self, body, failed_call="none"):
        """Run BODY after sourcing mysql-work.sh under errexit in the test home."""
        driver = self.root / "build"
        driver.write_text(
            SOURCE_STUBS
            + 'set -e\nsource "$MYSQL_WORK/.zsh.d/rc/mysql-work.sh"\n'
            + body,
            encoding="utf-8",
        )
        return self.run_script(
            driver,
            {
                "NIGHTLY_TEST_FAILED_CALL": failed_call,
                "MYSQL_WORK": str(REPO / "mysql-work"),
            },
        )


class NightlyTest(NightlyTestCase):
    """Check the nightly runner's and fetchworksrc's failure handling."""

    BUILD_CALLS = (*worktree_build_calls("first"), *worktree_build_calls("second"))

    def record_preparation(self):
        """Fetch both repositories and record each preparation call."""
        with (self.root / ".zshenv").open("a", encoding="utf-8") as startup:
            startup.write("""
WORK_REPOS_TO_PULL=(first second)
git() { record "$*:${PWD:t}"; }
cf_on() { record "restore:${PWD:t}"; }
""")
        (self.functions / "mysql_unlink_googletest").write_text(
            "record googletest\n", encoding="utf-8"
        )

    def test_build_outcomes(self):
        """Every build and script runs, with cleanup and an aggregate status, and a
        failed build is named on stderr."""
        for failed_call, expected_status in (
            ("build:first/_build-a", 1),
            ("build:first/_build-b", 1),
            ("build:second/_build-a", 1),
            ("build:second/_build-b", 1),
            ("relink:1:first", 1),
            ("none", 0),
        ):
            with self.subTest(failed_call=failed_call):
                result = self.run_nightly(failed_call)
                self.assertEqual(
                    result.returncode, expected_status, result.stdout + result.stderr
                )
                self.assertEqual(
                    self.recorded_calls(),
                    [*self.BUILD_CALLS, f"fetch-exit:{expected_status}", "after"],
                )
                self.assertEqual(
                    result.stdout.count("Nightly completed!"), 1 - expected_status
                )
                self.assertEqual(
                    result.stderr.count("Nightly completed with failures!"),
                    expected_status,
                )
                expected_stderr = []
                for call in self.BUILD_CALLS:
                    step, _, target = call.partition(":")
                    if step != "build":
                        continue
                    expected_stderr.append(f"ninja:{target}")
                    if call == failed_call:
                        build_dir = self.root / target
                        expected_stderr.append(
                            f"fetchworksrc: build of {build_dir} failed (above)"
                        )
                self.assertEqual(
                    [
                        line
                        for line in result.stderr.splitlines()
                        if line.startswith(("ninja:", "fetchworksrc: build of "))
                    ],
                    expected_stderr,
                )

    def test_shared_build_dir_prefix(self):
        """The nightly job rebuilds only directories with mysql_build's prefix."""
        with (self.root / ".zshenv").open("a", encoding="utf-8") as startup:
            startup.write("""
WORK_TREES_TO_UPDATE=(first)
unset MY_BUILD_DIR_PREFIX
mysql_export_build_defaults() { export MY_BUILD_DIR_PREFIX='out [1]-'; }
""")
        result = self.run_mysql_work_driver(r"""
cd "$HOME/first"
mysql_cmake() { return 0; }
mysql_build debug
"$MYSQL_WORK/usr/bin/fetchworksrc"
""")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:1:out [1]-debug",
                "build:first/out [1]-debug",
                "relink:1:out [1]-debug",
                "unlink:1:first",
                "build:first/out [1]-debug",
                "relink:1:first",
            ],
        )

    def test_worktree_without_build_dirs(self):
        """A worktree with no build directory does not stop the others."""
        for build in ("_build-a", "_build-b"):
            (self.root / "first" / build).rmdir()
        result = self.run_nightly("none")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:1:first",
                "relink:1:first",
                "unlink:1:second",
                "build:second/_build-a",
                "build:second/_build-b",
                "relink:1:second",
                "fetch-exit:0",
                "after",
            ],
        )

    def test_unlink_failure_skips_worktree_builds(self):
        """A failed OpenSSL unlink skips that worktree's builds but relinks."""
        result = self.run_nightly("unlink:1:first")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:1:first",
                "relink:1:first",
                "unlink:1:second",
                "build:second/_build-a",
                "build:second/_build-b",
                "relink:1:second",
                "fetch-exit:1",
                "after",
            ],
        )

    def test_preparation_failures_still_build(self):
        """A failed update or googletest unlink still attempts the remaining work."""
        self.record_preparation()
        for failed_call, expected_status in (
            ("fetch --all:first", 1),
            ("gc --quiet:first", 1),
            ("pull:first", 1),
            ("submodule update:first", 1),
            ("restore:first", 1),
            ("googletest", 1),
            ("none", 0),
        ):
            with self.subTest(failed_call=failed_call):
                result = self.run_nightly(failed_call)
                self.assertEqual(
                    result.returncode, expected_status, result.stdout + result.stderr
                )
                updates = [
                    "fetch --all:first",
                    "gc --quiet:first",
                    "fetch --all:second",
                    "gc --quiet:second",
                    "pull:first",
                    "submodule update:first",
                    "restore:first",
                    "pull:second",
                    "submodule update:second",
                    "restore:second",
                ]
                if failed_call == "pull:first":
                    updates.remove("submodule update:first")
                self.assertEqual(
                    self.recorded_calls(),
                    [
                        *updates,
                        "googletest",
                        *self.BUILD_CALLS,
                        f"fetch-exit:{expected_status}",
                        "after",
                    ],
                )

    def test_missing_worktree_skips_only_its_work(self):
        """A missing worktree skips its fetch, pull and builds, not the next."""
        self.record_preparation()
        shutil.rmtree(self.root / "first")
        result = self.run_nightly("none")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "fetch --all:second",
                "gc --quiet:second",
                "pull:second",
                "submodule update:second",
                "restore:second",
                "googletest",
                *worktree_build_calls("second"),
                "fetch-exit:1",
                "after",
            ],
        )

    def test_version_check_failure_skips_worktree(self):
        """A failed version check names the skipped worktree and builds the next."""
        result = self.run_nightly("version:first")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn(
            f"version check failed, skipping {self.root / 'first'}", result.stderr
        )
        self.assertEqual(
            self.recorded_calls(),
            [*worktree_build_calls("second"), "fetch-exit:1", "after"],
        )

    def test_script_failure_stops_only_that_script(self):
        """Checking a script's status must not suppress errexit inside it."""
        write_executable(
            self.nightly / "01fetchworksrc",
            "#!/bin/zsh\n"
            "set -e\n"
            'print before >> "$NIGHTLY_TEST_CALLS"\n'
            "false\n"
            'print unreachable >> "$NIGHTLY_TEST_CALLS"\n',
        )
        result = self.run_nightly()
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertEqual(self.recorded_calls(), ["before", "after"])
        self.assertIn(
            f"Nightly script failed: {self.nightly / '01fetchworksrc'}", result.stderr
        )
        self.assertIn("Nightly completed with failures!", result.stderr)

    def test_script_runs_through_its_shebang(self):
        """A script runs under its own interpreter, as when invoked directly."""
        write_executable(
            self.nightly / "01fetchworksrc",
            '#!/bin/bash\necho "${BASH_VERSION:+bash}" >>"$NIGHTLY_TEST_CALLS"\n',
        )
        result = self.run_nightly()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(self.recorded_calls(), ["bash", "after"])


class OpensslWorkaroundTest(NightlyTestCase):
    """Serialize builds that unlink Homebrew OpenSSL, and relink after them."""

    def probe_lock_in_record(self):
        """Make record also report whether the OpenSSL lock is held (2) or not."""
        with (self.root / ".zshenv").open("a", encoding="utf-8") as startup:
            startup.write(r"""
record() {
    local probe_status=0
    /bin/zsh -fc 'zmodload zsh/system && zsystem flock -t 0.01 "$1"' probe \
        "$HOME/.mysql-openssl-workaround.lock" || probe_status=$?
    print -r -- "$1:$probe_status" >> "$NIGHTLY_TEST_CALLS"
}
""")

    def need_workaround_only_in_first(self):
        """Make only the first worktree need the OpenSSL workaround."""
        (self.functions / "mysql_need_openssl_unlink_workaround").write_text(
            "if [[ ${PWD:t} == first ]]; then print 1; else print 0; fi\n",
            encoding="utf-8",
        )

    def record_lock_calls(self):
        """Replace the real lock function with a stub that records its arguments."""
        lock = self.functions / "mysql_lock_openssl_workaround"
        lock.unlink()
        lock.write_text('record "lock:$*"\n', encoding="utf-8")

    def run_driver_holding_lock(self, body):
        """Run BODY while the driver holds the lock, probed, for the first worktree."""
        self.probe_lock_in_record()
        with (self.root / ".zshenv").open("a", encoding="utf-8") as startup:
            startup.write("WORK_TREES_TO_UPDATE=(first)\n")
        (self.root / ".mysql-openssl-workaround.lock").touch()
        return self.run_mysql_work_driver(r"""
zmodload zsh/system
zsystem flock -f holder "$HOME/.mysql-openssl-workaround.lock"
""" + body)

    def run_rebuild(self, failed_call="none"):
        """Run mysql_rebuild in the first build directory and record its status."""
        return self.run_mysql_work_driver(
            r"""
# No errexit, as in an interactive shell: only mysql_rebuild's checks stop it.
set +e
cd "$HOME/first/_build-a"
mysql_rebuild
record "rebuild:$?"
""",
            failed_call,
        )

    def run_waiter_until_release(self, waiter):
        """Release the held lock once WAITER announces that it waits for it."""
        return self.run_driver_holding_lock(
            "# Swap stdout and stderr: the coprocess pipe carries only diagnostics.\n"
            + "coproc { { "
            + waiter
            + r"""; } 3>&1 >&2 2>&3 3>&-; }
waiter=$!
waiting="Waiting for another build that unlinks Homebrew OpenSSL to release"
waiting+=" $HOME/.mysql-openssl-workaround.lock"
event=
until [[ $event == "$waiting" ]]; do read -rp -t 5 event; done
# Hold the lock long enough that a waiter with a short bound would give up.
sleep 0.5
# A build that waited for the lock can record only after this line.
print -r -- released >> "$NIGHTLY_TEST_CALLS"
zsystem flock -u $holder
wait "$waiter"
"""
        )

    def test_rebuild_holds_lock_until_return(self):
        """mysql_rebuild holds the OpenSSL lock through relinking, then releases it."""
        self.probe_lock_in_record()
        result = self.run_mysql_work_driver(r"""
cd "$HOME/first/_build-a"
mysql_rebuild
record returned
""")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:1:_build-a:2",
                "build:first/_build-a:2",
                "relink:1:_build-a:2",
                "returned:0",
            ],
        )

    def test_non_workaround_builds_ignore_held_lock(self):
        """Builds that need no OpenSSL workaround run while the lock is held."""
        (self.functions / "mysql_need_openssl_unlink_workaround").write_text(
            "print 0\n", encoding="utf-8"
        )
        result = self.run_driver_holding_lock(r"""
cd "$HOME/first/_build-a"
mysql_rebuild
"$MYSQL_WORK/usr/bin/fetchworksrc"
""")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:0:_build-a:2",
                "build:first/_build-a:2",
                "relink:0:_build-a:2",
                "unlink:0:first:2",
                "build:first/_build-a:2",
                "build:first/_build-b:2",
                "relink:0:first:2",
            ],
        )

    def test_rebuild_waits_for_held_lock(self):
        """mysql_rebuild announces its wait for the lock and builds after release."""
        result = self.run_waiter_until_release(
            'cd "$HOME/first/_build-a" && mysql_rebuild'
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "released",
                "unlink:1:_build-a:2",
                "build:first/_build-a:2",
                "relink:1:_build-a:2",
            ],
        )

    def test_fetchworksrc_waits_for_held_lock(self):
        """fetchworksrc announces its wait for the lock and builds after release."""
        result = self.run_waiter_until_release('"$MYSQL_WORK/usr/bin/fetchworksrc"')
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "released",
                "unlink:1:first:2",
                "build:first/_build-a:2",
                "build:first/_build-b:2",
                "relink:1:first:2",
            ],
        )

    def test_bounded_lock_wait_gives_up(self):
        """A lock wait with a bound gives up with status 2 and says so."""
        result = self.run_driver_holding_lock(r"""
( mysql_lock_openssl_workaround 1 0.2 ) || record "lock:$?"
""")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        # The probe suffix shows that the driver still holds the lock.
        self.assertEqual(self.recorded_calls(), ["lock:2:2"])
        self.assertIn(
            f"Gave up waiting for {self.root / '.mysql-openssl-workaround.lock'}"
            " after 0.2 seconds",
            result.stderr,
        )

    def test_fetchworksrc_bounds_lock_wait(self):
        """fetchworksrc gives up waiting for a worktree's lock after three hours."""
        self.record_lock_calls()
        result = self.run_nightly("none")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "lock:1 10800",
                "unlink:1:first",
                "build:first/_build-a",
                "build:first/_build-b",
                "relink:1:first",
                "lock:1 10800",
                "unlink:1:second",
                "build:second/_build-a",
                "build:second/_build-b",
                "relink:1:second",
                "fetch-exit:0",
                "after",
            ],
        )

    def test_battery_skips_worktree_before_lock(self):
        """On battery, fetchworksrc skips each worktree without locking OpenSSL."""
        (self.functions / "is_on_ac").write_text("return 1\n", encoding="utf-8")
        self.record_lock_calls()
        result = self.run_nightly("none")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(self.recorded_calls(), ["fetch-exit:0", "after"])

    def test_lock_released_before_next_worktree(self):
        """fetchworksrc releases a worktree's OpenSSL lock before the next one."""
        self.probe_lock_in_record()
        self.need_workaround_only_in_first()
        result = self.run_nightly("none")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:1:first:2",
                "build:first/_build-a:2",
                "build:first/_build-b:2",
                "relink:1:first:2",
                "unlink:0:second:0",
                "build:second/_build-a:0",
                "build:second/_build-b:0",
                "relink:0:second:0",
                "fetch-exit:0",
                "after",
            ],
        )

    def test_lock_failure_skips_worktree_builds(self):
        """A failed OpenSSL lock skips that worktree but not the next one."""
        (self.root / ".mysql-openssl-workaround.lock").mkdir()
        self.need_workaround_only_in_first()
        result = self.run_nightly("none")
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertEqual(
            self.recorded_calls(),
            [
                "unlink:0:second",
                "build:second/_build-a",
                "build:second/_build-b",
                "relink:0:second",
                "fetch-exit:1",
                "after",
            ],
        )

    def test_rebuild_lock_failure_skips_build(self):
        """A failed OpenSSL lock stops mysql_rebuild before it unlinks."""
        (self.root / ".mysql-openssl-workaround.lock").mkdir()
        result = self.run_rebuild()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(self.recorded_calls(), ["rebuild:1"])

    def test_rebuild_failure_still_relinks(self):
        """A failed unlink or build in mysql_rebuild relinks, then fails."""
        for failed_call, expected_calls in (
            ("unlink:1:_build-a", ["unlink:1:_build-a", "relink:1:_build-a"]),
            (
                "build:first/_build-a",
                ["unlink:1:_build-a", "build:first/_build-a", "relink:1:_build-a"],
            ),
        ):
            with self.subTest(failed_call=failed_call):
                result = self.run_rebuild(failed_call)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(self.recorded_calls(), expected_calls + ["rebuild:1"])


class FetchworksrcPullTest(ScriptTestCase):
    """Exercise pull failures against real shared Git configuration."""

    def setUp(self):
        super().setUp()
        self.repo = self.root / "repo"
        self.repo.mkdir()
        self.env = {
            "GIT_CONFIG_GLOBAL": os.devnull,
            "GIT_CONFIG_NOSYSTEM": "1",
            "FETCHWORKSRC_TEST_GIT_ENV": str(REPO / "git/.zsh.d/env/git.sh"),
        }
        self.git("init")
        self.git(
            "-c",
            "user.name=Test",
            "-c",
            "user.email=test@example.invalid",
            "commit",
            "--allow-empty",
            "-m",
            "Initial",
        )
        self.git("worktree", "add", "-b", "linked", str(self.root / "linked"))
        (self.repo / ".gitconfig").write_text(
            "[merge]\n\trenormalize = true\n", encoding="utf-8"
        )
        functions = make_fetchworksrc_functions(self.root)
        for name in (
            "is_on_ac",
            "mysql_unlink_googletest",
            "mysql_need_openssl_unlink_workaround",
            "mysql_lock_openssl_workaround",
            "mysql_maybe_unlink_openssl",
            "mysql_relink_openssl",
        ):
            (functions / name).write_text("return 0\n", encoding="utf-8")
        (self.root / ".zshenv").write_text(
            r"""
. "$FETCHWORKSRC_TEST_GIT_ENV"
fpath=("$HOME/functions")
WORK_SRC_ROOT=$HOME
WORK_REPOS_TO_PULL=()
WORK_TREES_TO_UPDATE=(linked)
git() {
    case "$*" in
        pull|"submodule update")
            print -r -- "$*" >> "$NIGHTLY_TEST_CALLS"
            command git config --local --list > "$HOME/$1-config"
            if [[ "$*" == "$FETCHWORKSRC_TEST_FAILED_CALL" ]]; then
                return 23
            fi
            return 0
            ;;
        *) command git "$@" ;;
    esac
}
""",
            encoding="utf-8",
        )

    def git(self, *args):
        """Run real Git with isolated configuration, failing on setup errors."""
        return subprocess.run(
            ["git", *args],
            cwd=self.repo,
            env={**os.environ, **self.env},
            check=True,
            capture_output=True,
            text=True,
        )

    def test_include_state_and_update_status(self):
        """Updates preserve opt-in state and propagate either update's failure."""
        config = self.repo / ".git/config"
        initial = config.read_text(encoding="utf-8")
        for includes, during_update in (
            ((), []),
            (("../.gitconfig",), []),
            (
                ("../.gitconfig", "../extra.gitconfig"),
                ["include.path=../.gitconfig", "include.path=../extra.gitconfig"],
            ),
        ):
            for failed_call, expected_status, expected_calls in (
                ("pull", 1, ["pull"]),
                ("submodule update", 1, ["pull", "submodule update"]),
                ("none", 0, ["pull", "submodule update"]),
            ):
                with self.subTest(includes=includes, failed_call=failed_call):
                    config.write_text(initial, encoding="utf-8")
                    for include in includes:
                        self.git("config", "--local", "--add", "include.path", include)
                    original = config.read_text(encoding="utf-8")
                    result = self.run_script(
                        "mysql-work/usr/bin/fetchworksrc",
                        {**self.env, "FETCHWORKSRC_TEST_FAILED_CALL": failed_call},
                    )
                    self.assertEqual(
                        result.returncode,
                        expected_status,
                        result.stdout + result.stderr,
                    )
                    self.assertEqual(config.read_text(encoding="utf-8"), original)
                    self.assertEqual(self.recorded_calls(), expected_calls)
                    for call in expected_calls:
                        snapshot = self.root / f"{call.split()[0]}-config"
                        self.assertEqual(
                            [
                                line
                                for line in snapshot.read_text(
                                    encoding="utf-8"
                                ).splitlines()
                                if line.startswith("include.path=")
                            ],
                            during_update,
                        )

    def test_failed_restore_is_reported(self):
        """A restoration failure must not turn a successful update green."""
        self.git("config", "--local", "include.path", "../.gitconfig")
        with (self.root / ".zshenv").open("a", encoding="utf-8") as startup:
            startup.write("cf_on() { return 47; }\n")
        result = self.run_script(
            "mysql-work/usr/bin/fetchworksrc",
            {**self.env, "FETCHWORKSRC_TEST_FAILED_CALL": "none"},
        )
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertEqual(self.recorded_calls(), ["pull", "submodule update"])


class PythonUpdateTest(ScriptTestCase):
    """Run pythonupdate with stub asdf and pip commands."""

    def setUp(self):
        super().setUp()
        self.bin = self.root / "bin"
        self.bin.mkdir()
        for command in ("asdf", "pip"):
            write_executable(self.bin / command, COMMAND_STUB)

    def run_pythonupdate(self, failing_call):
        """Run pythonupdate with the stub commands first on PATH."""
        return self.run_script(
            "python/usr/bin/pythonupdate",
            {
                "PATH": f"{self.bin}{os.pathsep}{os.environ['PATH']}",
                "NIGHTLY_TEST_FAILED_CALL": failing_call,
            },
        )

    def test_step_failures(self):
        """A failed step fails the script after the remaining steps run."""
        all_steps = [
            "asdf reshim python",
            "pip --version",
            "pip list --outdated --not-required",
            "pip install -U foo",
            "pip install -U python-lsp-server[all]",
            "asdf reshim python",
            "pip check",
        ]
        for failing_call, expected_status, expected_steps in (
            ("none", 0, all_steps),
            ("asdf reshim python", 1, all_steps),
            ("pip --version", 1, all_steps[:2]),
            ("pip list", 1, all_steps),
            ("pip install -U foo", 1, all_steps),
            ("pip install -U python-lsp-server", 1, all_steps),
            ("pip check", 1, all_steps),
        ):
            with self.subTest(failing_call=failing_call):
                result = self.run_pythonupdate(failing_call)
                self.assertEqual(
                    result.returncode, expected_status, result.stdout + result.stderr
                )
                self.assertEqual(
                    [" ".join(call.split()[:4]) for call in self.recorded_calls()],
                    expected_steps,
                )


if __name__ == "__main__":
    unittest.main()
