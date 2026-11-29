"""Regression tests for the Elisp syntax hook."""

import importlib.util
import json
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

HOOK = Path(__file__).resolve().parents[2] / "ai/.claude/hooks/validate_elisp_syntax.py"


def _load_hook():
    """Load the hook script as a module without running main()."""
    spec = importlib.util.spec_from_file_location("validate_elisp_syntax", HOOK)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


HOOK_MODULE = _load_hook()


class ElispSyntaxHookTest(unittest.TestCase):
    """Exercise the PreToolUse hook through its JSON interface."""

    def setUp(self):
        self.directory = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.directory)

    def run_edit(self, new_string='(message "hello")', isolated=True):
        """Submit an Elisp edit, by default with an isolated executable search path."""
        request = {
            "tool_name": "Edit",
            "tool_input": {
                "file_path": str(self.directory / "sample.el"),
                "old_string": "",
                "new_string": new_string,
            },
        }
        env = {**os.environ, "PATH": str(self.directory)} if isolated else os.environ
        return subprocess.run(
            [sys.executable, HOOK],
            input=json.dumps(request),
            env=env,
            capture_output=True,
            text=True,
            check=False,
        )

    def stub_emacs(self, diagnostic, status):
        """Make Emacs exit with the supplied status and stderr."""
        emacs = self.directory / "emacs"
        emacs.write_text(
            f"#!/bin/sh\nprintf '%s\\n' {shlex.quote(diagnostic)} >&2\nexit {status}\n",
            encoding="utf-8",
        )
        emacs.chmod(0o755)

    def assert_check_skipped(self, result):
        """Assert the hook allowed the edit with a skip notice; return its cause."""
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stdout, "")
        prefix = "Elisp syntax check skipped: "
        self.assertTrue(result.stderr.startswith(prefix), result.stderr)
        return result.stderr.removeprefix(prefix)

    def test_missing_emacs(self):
        """An unavailable Emacs produces a diagnostic and allows the edit."""
        result = self.run_edit()
        self.assertEqual(
            self.assert_check_skipped(result),
            "[Errno 2] No such file or directory: 'emacs'\n",
        )

    def test_emacs_startup_failure(self):
        """An Emacs startup failure skips validation."""
        self.stub_emacs("Could not load the Emacs dump file", 1)
        result = self.run_edit()
        self.assertEqual(
            self.assert_check_skipped(result), "Could not load the Emacs dump file\n"
        )

    def test_emacs_exit_without_result(self):
        """An Emacs run that reports neither outcome skips validation."""
        self.stub_emacs("", 0)
        result = self.run_edit()
        self.assertEqual(
            self.assert_check_skipped(result),
            "Emacs exited with status 0 without a result\n",
        )

    def test_echoed_markers_skip_validation(self):
        """Markers echoed inside an Emacs backtrace do not decide the result."""
        backtrace = (
            "Error: wrong-type-argument (listp 1)\n"
            '  eval((progn (check-parens) (message "SYNTAX_OK")'
            ' (message "SYNTAX_ERROR: %s" err)) t)\n'
            "Wrong type argument: listp, 1"
        )
        for status in (0, 255):
            with self.subTest(status=status):
                self.stub_emacs(backtrace, status)
                result = self.run_edit()
                self.assertEqual(self.assert_check_skipped(result), backtrace + "\n")

    def test_unencodable_content(self):
        """Content that cannot be sent to Emacs skips validation."""
        self.stub_emacs("unexpected", 1)
        result = self.run_edit("\ud800")
        self.assertRegex(
            self.assert_check_skipped(result), r"^.*can't encode character '\\ud800'"
        )

    def test_valid_syntax(self):
        """Real Emacs accepts balanced Elisp and the hook allows the edit silently."""
        result = self.run_edit(isolated=False)
        self.assertEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "")
        self.assertEqual(result.stderr, "")

    def test_check_parens_failure(self):
        """A real check-parens error denies the edit and reports the syntax problem."""
        result = self.run_edit('(message "hello"', isolated=False)
        self.assertEqual(result.returncode, 0)
        decision = json.loads(result.stdout)["hookSpecificOutput"]
        self.assertEqual(decision["permissionDecision"], "deny")
        self.assertIn(
            "check-parens reported: (user-error Unmatched bracket or quote)",
            decision["permissionDecisionReason"],
        )


class ValidateElispSyntaxTest(unittest.TestCase):
    """Exercise failures that the JSON interface cannot trigger quickly."""

    def test_emacs_timeout(self):
        """An Emacs timeout skips validation."""
        timeout = subprocess.TimeoutExpired("emacs", 5)
        with (
            unittest.mock.patch.object(
                HOOK_MODULE.subprocess, "run", side_effect=timeout
            ) as run,
            self.assertRaises(HOOK_MODULE.ValidatorUnavailable) as caught,
        ):
            HOOK_MODULE.validate_elisp_syntax('(message "hello")')
        self.assertEqual(
            run.call_args.kwargs["timeout"], HOOK_MODULE.EMACS_TIMEOUT_SECONDS
        )
        self.assertEqual(str(caught.exception), "Emacs timed out after 5 seconds")


if __name__ == "__main__":
    unittest.main()
