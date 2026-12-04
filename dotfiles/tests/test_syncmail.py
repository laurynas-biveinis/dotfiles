"""Regression tests for the launchd mail sync decision."""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

SYNCMAIL = Path(__file__).resolve().parents[2] / "mail/usr/bin/syncmail"


class SyncmailTest(unittest.TestCase):
    """Run syncmail with batch Emacs and a recording mbsync."""

    def setUp(self):
        self.stub_dir = tempfile.mkdtemp(prefix="syncmail-test-")
        self.addCleanup(shutil.rmtree, self.stub_dir)
        for name, body in {
            "pgrep": "exit 0",
            "emacsclient": (
                'exec emacs -Q --batch --eval "$SYNCMAIL_TEST_SETUP" '
                '--eval "(prin1 $2)"'
            ),
            "mbsync": 'echo "mbsync $*"',
        }.items():
            stub = Path(self.stub_dir, name)
            stub.write_text(f"#!/bin/sh\n{body}\n", encoding="utf-8")
            stub.chmod(0o755)

    def run_syncmail(self, setup):
        """Run syncmail against Emacs state from SETUP; return it and mbsync calls."""
        result = subprocess.run(
            [SYNCMAIL],
            env={
                **os.environ,
                "PATH": self.stub_dir + os.pathsep + os.environ["PATH"],
                "ZDOTDIR": self.stub_dir,
                "SYNCMAIL_TEST_SETUP": setup,
            },
            check=True,
            capture_output=True,
            text=True,
        )
        calls = result.stdout.splitlines()
        return result, [line for line in calls if line.startswith("mbsync ")]

    def test_only_an_active_mu4e_update_timer_skips_sync(self):
        """Only an active mu4e update timer skips sync."""
        for setup, expected_calls in (
            ('(get-buffer-create "mu4e-autotask.el")', ["mbsync -a"]),
            (
                (
                    "(progn (provide 'mu4e) (setq mu4e--update-timer nil)"
                    ' (get-buffer-create " *mu4e-server*"))'
                ),
                ["mbsync -a"],
            ),
            (
                (
                    "(progn (provide 'mu4e)"
                    " (setq mu4e--update-timer (run-at-time 600 600 #'ignore)))"
                ),
                [],
            ),
            (
                (
                    "(progn (provide 'mu4e)"
                    " (setq mu4e--update-timer (run-at-time 600 600 #'ignore))"
                    " (cancel-timer mu4e--update-timer))"
                ),
                ["mbsync -a"],
            ),
        ):
            with self.subTest(setup=setup):
                result, calls = self.run_syncmail(setup)
                self.assertEqual(result.stderr, "")
                self.assertEqual(calls, expected_calls)

    def test_missing_mu4e_update_timer(self):
        """A mu4e without its private update timer variable syncs and says so."""
        result, calls = self.run_syncmail("(provide 'mu4e)")
        self.assertIn("mu4e--update-timer", result.stderr)
        self.assertEqual(calls, ["mbsync -a"])


if __name__ == "__main__":
    unittest.main()
