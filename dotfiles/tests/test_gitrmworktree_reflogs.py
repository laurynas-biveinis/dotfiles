"""Exercise gitrmworktree's checks of submodule reflogs."""

import os
import unittest
from pathlib import Path

from gitrmworktree_test_utils import GitRmWorktreeTestCase


class GitRmWorktreeSubmoduleReflogTest(GitRmWorktreeTestCase):
    """Keep commits that only a submodule reflog reaches."""

    def setUp(self):
        super().setUp()
        self.module = self.create_populated_submodule()
        self.logs = (
            Path(self.git(self.module, "rev-parse", "--absolute-git-dir")) / "logs"
        )

    def test_removes_module_without_reflogs(self):
        """A module can have no logs at all."""
        self.logs.rename(self.root / "logs")
        self.assert_local_removal(self.remove_worktree())

    def test_refuses_symlinked_reflog_in_retained_module(self):
        """Command substitution must preserve a module name's final newline."""
        self.git(self.worktree, "submodule", "deinit", "module")
        git_dir = self.logs.parent
        retained = git_dir.rename(git_dir.with_name("module\n"))
        log = retained / "logs/HEAD"
        target = log.rename(self.root / "HEAD")
        log.symlink_to(target)
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn(f"Cannot safely inspect submodule reflog {log}\n", result.stderr)
        self.assertEqual(log.readlink(), target)

    def assert_linked_worktree_refusal(self, result):
        """Assert a refusal naming the module's linked worktree metadata."""
        worktrees = self.logs.with_name("worktrees")
        self.assert_refusal(
            result, f"module: cannot discard linked worktree metadata in {worktrees}"
        )

    def test_keeps_linked_module_checkout_until_removed(self):
        """Even a clean linked checkout depends on the module's Git directory."""
        extra = self.root / "extra"
        self.git(self.module, "worktree", "add", "--detach", extra, "HEAD")
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assert_linked_worktree_refusal(result)
        self.git(self.module, "worktree", "remove", extra)
        self.assert_local_removal(self.remove_worktree())

    def commit_detached_work(self, checkout):
        """Return the commit to protect after HEAD moves."""
        self.git(checkout, "commit", "--allow-empty", "-m", "Detached module work")
        return self.git(checkout, "rev-parse", "HEAD")

    def test_preserves_unpushed_detached_submodule_commit(self):
        """Protect a module commit referenced only by its detached HEAD."""
        commit = self.commit_detached_work(self.module)
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 4, result.stderr)
        self.assertEqual(self.git(self.module, "rev-parse", "HEAD"), commit)

    def test_preserves_commit_reachable_only_from_head_reflog(self):
        """Submodule update leaves a clean checkout at the recorded commit."""
        commit = self.commit_detached_work(self.module)
        self.git(self.worktree, "submodule", "update")
        self.assert_rev_list_finds_nothing_unpushed(self.module, "--all")
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertIn(
            f"module: cannot verify publication of commit {commit}",
            result.stderr.splitlines(),
        )
        self.assertEqual(self.git(self.module, "cat-file", "-t", commit), "commit")

    @unittest.skipIf(os.geteuid() == 0, "root can read mode 000 files")
    def test_refuses_unreadable_submodule_reflog(self):
        """The module's HEAD log can outlive a submodule update."""
        commit = self.commit_detached_work(self.module)
        self.git(self.worktree, "submodule", "update")
        log = self.logs / "HEAD"
        log.chmod(0)
        with self.assertRaises(PermissionError):
            log.read_bytes()
        self.assert_inspection_refusal(self.remove_worktree(), log, "reflog")
        log.chmod(0o644)
        self.assertEqual(self.git(self.module, "cat-file", "-t", commit), "commit")

    @unittest.skipIf(os.geteuid() == 0, "root can list and search any directory")
    def test_refuses_unreadable_reflog_directory(self):
        """A directory the walk cannot list or search may hide reflogs."""
        self.assert_unreadable_directory_refusal(self.logs / "refs/heads", "reflog")

    def test_refuses_dangling_reflog_directory_link(self):
        """A logs link Git cannot follow may hide every reflog."""
        self.logs.rename(self.root / "logs")
        self.logs.symlink_to(self.root / "missing")
        self.assert_inspection_refusal(self.remove_worktree(), self.logs, "reflog")

    def test_refuses_dangling_linked_worktree_metadata_link(self):
        """A worktrees link Git cannot follow may hide linked checkouts."""
        worktrees = self.logs.with_name("worktrees")
        worktrees.symlink_to(self.root / "missing")
        self.assert_linked_worktree_refusal(self.remove_worktree())


class GitRmWorktreeEmbeddedReflogTest(GitRmWorktreeTestCase):
    """An embedded module keeps its reflogs inside its checkout."""

    def test_reports_full_path_of_symlinked_reflog(self):
        """Foreach runs the check from the module's checkout."""
        module = self.create_populated_submodule(embedded=True)
        log = module / ".git/logs/HEAD"
        target = log.rename(self.root / "HEAD")
        log.symlink_to(target)
        self.assert_inspection_refusal(self.remove_worktree(), log, "reflog")


if __name__ == "__main__":
    unittest.main()
