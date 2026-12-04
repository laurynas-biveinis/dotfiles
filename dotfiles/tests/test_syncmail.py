"""Regression tests for the launchd mail sync decision."""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

SYNCMAIL = Path(__file__).resolve().parents[2] / "mail/usr/bin/syncmail"
SYNCED = ["mbsync -a", "Mail sync completed at test-date!"]


class SyncmailTest(unittest.TestCase):
    """Run syncmail with batch Emacs and a recording mbsync."""

    def setUp(self):
        self.stub_dir = tempfile.mkdtemp(prefix="syncmail-test-")
        self.addCleanup(shutil.rmtree, self.stub_dir)
        for name, body in {
            "date": "echo test-date",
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
        """Run syncmail against Emacs state from SETUP and return the result."""
        return subprocess.run(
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

    def test_only_an_active_mu4e_update_timer_skips_sync(self):
        """Only an active mu4e update timer skips sync."""
        for setup, expected_output in (
            ('(get-buffer-create "mu4e-autotask.el")', SYNCED),
            (
                (
                    "(progn (provide 'mu4e) (setq mu4e--update-timer nil)"
                    ' (get-buffer-create " *mu4e-server*"))'
                ),
                SYNCED,
            ),
            (
                (
                    "(progn (provide 'mu4e)"
                    " (setq mu4e--update-timer (run-at-time 600 600 #'ignore)))"
                ),
                ["mu4e's update timer is active - skipping sync at test-date"],
            ),
            (
                (
                    "(progn (provide 'mu4e)"
                    " (setq mu4e--update-timer (run-at-time 600 600 #'ignore))"
                    " (cancel-timer mu4e--update-timer))"
                ),
                SYNCED,
            ),
        ):
            with self.subTest(setup=setup):
                result = self.run_syncmail(setup)
                self.assertEqual(result.stderr, "")
                self.assertEqual(result.stdout.splitlines(), expected_output)

    def test_missing_mu4e_update_timer(self):
        """A mu4e without its private update timer variable syncs and says so."""
        result = self.run_syncmail("(provide 'mu4e)")
        self.assertIn("mu4e--update-timer", result.stderr)
        self.assertEqual(result.stdout.splitlines(), SYNCED)


if __name__ == "__main__":
    unittest.main()
