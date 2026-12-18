"""Exercise gitrmworktree's trust in submodule remote-tracking refs."""

import unittest

from gitrmworktree_test_utils import GitRmWorktreeTestCase, ext_url


class GitRmWorktreeSubmoduleTrackingTest(GitRmWorktreeTestCase):
    """Trust tracking refs only when every remote is external."""

    def assert_unverified_module_commit(self, commit):
        """Check the refusal names the commit and the local remote self."""
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        lines = result.stderr.splitlines()
        self.assertIn(f"module: cannot verify publication of commit {commit}", lines)
        self.assertIn(
            "module: remote self has a local path, "
            "so remote-tracking branches don't count",
            lines,
        )

    def test_fetching_from_the_module_itself_cannot_publish_a_branch(self):
        """A tracking ref can point to the only copy of a private commit."""
        module = self.create_populated_submodule(embedded=True)
        private = self.create_private_module_branch(module)
        # Git reads host:path only when no slash precedes the colon.
        link = self.root / "module:link"
        link.symlink_to(module)
        # Unexpanded, alias: would read as an external host:path.
        self.git(module, "config", f"url.{module}.insteadOf", "alias:")
        for url in (".", str(link), "alias:"):
            self.git(module, "remote", "add", "self", url)
            self.git(module, "fetch", "self")
            self.assert_rev_list_finds_nothing_unpushed(module)
            self.assert_unverified_module_commit(private)
            self.git(module, "remote", "remove", "self")
        self.assertEqual(self.git(module, "rev-parse", "private/work"), private)
        self.git(module, "push", "origin", "private/work")
        self.assert_local_removal(self.remove_worktree())

    def test_local_remote_cannot_publish_a_branch_under_origins_name(self):
        """Its refspec can target origin's namespace."""
        module = self.create_populated_submodule(embedded=True)
        private = self.create_private_module_branch(module)
        self.git(module, "remote", "add", "self", ".")
        spec = "refs/heads/*:refs/remotes/origin/*"
        self.git(module, "config", "remote.self.push", spec)
        self.git(module, "push", "self")
        self.assert_rev_list_finds_nothing_unpushed(module)
        self.assert_unverified_module_commit(private)
        self.assertEqual(self.git(module, "rev-parse", "private/work"), private)

    def test_pushing_to_the_module_itself_cannot_publish_a_branch(self):
        """Other fetch or push URLs do not make a push to the module itself safe."""
        module = self.create_populated_submodule()
        git_dir = self.git(module, "rev-parse", "--absolute-git-dir")
        private = self.create_private_module_branch(module)
        self.git(module, "remote", "set-url", "--push", "origin", module.as_uri())
        self.git(module, "push", "origin", "private/work")
        self.assert_rev_list_finds_nothing_unpushed(module)
        # Set after the push, which the missing URL would fail.
        missing = ext_url(self.root / "missing")
        self.git(module, "remote", "set-url", "--push", "origin", missing)
        self.git(
            module, "remote", "set-url", "--add", "--push", "origin", module.as_uri()
        )
        self.git(self.worktree, "submodule", "deinit", "module")
        self.assert_retained_ref(git_dir, "private/work", private)

    def test_ignores_fetch_urls_after_the_first(self):
        """Git neither fetches from nor pushes to them once pushurl is set."""
        module = self.create_populated_submodule()
        self.create_private_module_branch(module)
        origin = self.git(module, "remote", "get-url", "origin")
        self.git(module, "remote", "set-url", "--push", "origin", origin)
        # Unreachable, so only origin's tracking refs can publish private/work.
        self.git(module, "remote", "set-url", "origin", ext_url(self.root / "missing"))
        self.git(module, "remote", "set-url", "--add", "origin", module.as_uri())
        self.git(module, "push", "origin", "private/work")
        self.assert_local_removal(self.remove_worktree())

    def test_asks_remotes_for_branches_when_tracking_refs_are_distrusted(self):
        """A no_push placeholder counts as local, but origin advertises master."""
        module = self.create_populated_submodule()
        self.git(module, "remote", "set-url", "--push", "origin", "no_push")
        self.assert_local_removal(self.remove_worktree())

    def test_does_not_trust_a_ref_named_refs_remotes(self):
        """The exact ref is outside the refs/remotes/ subtree."""
        module = self.create_populated_submodule()
        # Git cannot create refs/remotes while refs exist under it.
        self.git(module, "remote", "remove", "origin")
        private = self.create_private_module_branch(module)
        self.git(module, "update-ref", "refs/remotes", private)
        self.git(module, "branch", "-D", "private/work")
        self.assert_module_refusal(self.remove_worktree())
        self.assertEqual(self.git(module, "rev-parse", "refs/remotes"), private)


if __name__ == "__main__":
    unittest.main()
