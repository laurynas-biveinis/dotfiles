"""Check worktree removal eligibility before Emacs kills any buffers."""

from unittest.mock import patch

from gitrmworktree_test_utils import GitRmWorktreeTestCase


class GitRmWorktreeCheckTest(GitRmWorktreeTestCase):
    """Validation must leave the checkout and both branch tips intact."""

    def test_check_validates_without_removing_worktree_or_branches(self):
        """Only force accepts the topic until the check pulls its merge."""
        tip = self.create_worktree(unmerged=True)
        self.assert_refusal(
            self.remove_worktree("--check"),
            "Branch topic checked out at worktree is not fully merged",
        )
        forced = self.remove_worktree("--check", "--force")
        self.assertEqual(forced.returncode, 0, forced.stderr)
        self.assert_topic_preserved(tip, tip)

        self.git(self.worktree, "push", "origin", "topic:master")
        result = self.remove_worktree("--check")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "master"), tip)
        self.assert_topic_preserved(tip, tip)

    def test_check_honors_lock_unless_forced(self):
        """Detect a lock before reaching git worktree remove."""
        tip = self.create_worktree()
        self.git(self.main, "worktree", "lock", str(self.worktree))
        self.assert_refusal(
            self.remove_worktree("--check"), f"{self.worktree} is locked"
        )
        forced = self.remove_worktree("--force", "--check")
        self.assertEqual(forced.returncode, 0, forced.stderr)
        self.assert_topic_preserved(tip, tip)

    def test_force_check_refuses_main_checkout(self):
        """Git cannot remove the main checkout even with force."""
        result = self.remove_worktree("--force", "--check", target=self.main)
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("is not a linked worktree", result.stderr)

    def test_require_root_refuses_nested_project_even_with_force(self):
        """Emacs confirms only the selected directory, not its parent."""
        tip = self.create_worktree()
        nested = self.worktree / "member"
        nested.mkdir()
        (nested / ".projectile").touch()
        for options in (("--check",), ()):
            with self.subTest(options=options):
                result = self.remove_worktree(
                    *options, "--force", "--require-root", target=nested
                )
                self.assertEqual(result.returncode, 3, result.stderr)
                self.assertIn(
                    f"{nested} is not the top of a worktree", result.stderr.splitlines()
                )
                self.assert_topic_preserved(tip, tip)

    def test_refuses_a_worktree_moved_outside_git(self):
        """Stale registration must block even forced remote deletion."""
        tip = self.create_worktree()
        old = self.worktree
        self.worktree = old.rename(self.root / "moved")
        self.assert_registration_refused(tip)
        old.symlink_to(self.worktree, target_is_directory=True)
        self.assert_registration_refused(tip)

    def assert_registration_refused(self, tip):
        """Git cannot remove the old checkout even if it links to the new one."""
        registered = self.git(self.main, "worktree", "list", "--porcelain")
        for options in (("--check",), ("--check", "--force"), ("--force",)):
            with self.subTest(options=options):
                result = self.remove_worktree(*options, "--require-root")
                self.assertEqual(result.returncode, 3, result.stderr)
                self.assertIn("git worktree repair", result.stderr)
                self.assert_topic_preserved(tip, tip)
                self.assertEqual(
                    self.git(self.main, "worktree", "list", "--porcelain"), registered
                )

    def test_accepts_a_worktree_with_a_relative_registration(self):
        """Git resolves the path against the administrative directory."""
        self.git(
            self.main,
            "worktree",
            "add",
            "--relative-paths",
            "-b",
            "topic",
            str(self.worktree),
        )
        registration = self.main / ".git/worktrees/worktree/gitdir"
        self.assertEqual(
            registration.read_text(encoding="utf-8"), "../../../../worktree/.git\n"
        )
        check = self.remove_worktree("--check")
        self.assertEqual(check.returncode, 0, check.stderr)
        self.assertTrue(self.worktree.is_dir())
        self.assert_local_removal(self.remove_worktree())

    def test_refuses_git_overrides_pointing_at_another_worktree(self):
        """Only the named checkout is authorized for removal."""
        tip = self.create_worktree()
        other = self.root / "other"
        self.git(self.main, "worktree", "add", "-b", "other", str(other))
        git_dir = self.git(other, "rev-parse", "--absolute-git-dir")
        for options in (("--check",), ()):
            with self.subTest(options=options):
                with patch.dict(self.env, GIT_DIR=git_dir, GIT_WORK_TREE=str(other)):
                    result = self.remove_worktree(*options, "--force", "--require-root")
                self.assertEqual(result.returncode, 3, result.stderr)
                self.assertIn("GIT_DIR", result.stderr)
                self.assert_topic_preserved(tip, tip)
                self.assertEqual(self.git(other, "rev-parse", "HEAD"), tip)
                self.assertEqual(self.git(self.main, "rev-parse", "other"), tip)

    def test_refuses_swapped_checkouts_before_deleting_either_branch(self):
        """A registered path can belong to a different worktree."""
        tip = self.create_worktree()
        other = self.root / "other"
        self.git(self.main, "worktree", "add", "-b", "other", str(other))
        self.git(other, "push", "-u", "origin", "other")
        temp = other.rename(self.root / "temp")
        self.worktree.rename(other)
        temp.rename(self.worktree)
        for options in (("--check",), ()):
            with self.subTest(options=options):
                result = self.remove_worktree(*options, "--force", "--require-root")
                self.assertEqual(result.returncode, 3, result.stderr)
                self.assertIn("git worktree repair", result.stderr)
                self.assert_topic_preserved(tip, tip)
                self.assertEqual(self.git(other, "rev-parse", "HEAD"), tip)
                for repo in (self.main, self.remote):
                    self.assertEqual(
                        self.git(repo, "rev-parse", "refs/heads/other"), tip
                    )

    def test_extra_argument_cannot_select_a_different_worktree(self):
        """A split path must never remove its first word."""
        tip = self.create_worktree()
        result = self.remove_worktree(str(self.worktree), target="suffix")
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("Usage:", result.stderr)
        self.assert_topic_preserved(tip, tip)

    def test_trailing_newline_cannot_redirect_removal_to_a_sibling(self):
        """Remove exactly the checkout that passed validation."""
        tip = self.create_worktree()
        tracked = self.worktree / "tracked"
        tracked.write_text("keep me", encoding="utf-8")
        target = self.root / "worktree\n"
        self.git(self.main, "worktree", "add", "-b", "extra", str(target))
        check = self.remove_worktree("--check", target=target)
        self.assertEqual(check.returncode, 0, check.stderr)
        result = self.remove_worktree(target=target)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(target.exists())
        self.assert_branch_absent(self.main, "extra")
        self.assert_topic_preserved(tip, tip)
        self.assertEqual(tracked.read_text(encoding="utf-8"), "keep me")
