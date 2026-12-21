"""Exercise gitrmworktree's refusal to treat tracking refs as publication."""

import unittest

from gitrmworktree_test_utils import GitRmWorktreeTestCase, ext_url


class GitRmWorktreeSubmoduleTrackingTest(GitRmWorktreeTestCase):
    """Require a remote to confirm publication even with a tracking ref."""

    def assert_unverified_ref_preserved(self, module, ref, commit):
        """Check that removal names the unverified tip and preserves its ref."""
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertEqual(self.git(module, "rev-parse", ref), commit)
        lines = result.stderr.splitlines()
        self.assertIn(f"module: cannot verify publication of commit {commit}", lines)
        self.assertIn(
            "module: if a remote branch has advanced, "
            "fetch all its remotes and retry",
            lines,
        )

    def assert_private_branch_preserved(self, module, private):
        """A tracking ref covers the private tip but cannot establish publication."""
        self.assert_rev_list_finds_nothing_unpushed(module)
        self.assert_unverified_ref_preserved(module, "private/work", private)

    def test_verifies_an_advanced_branch_after_fetch(self):
        """Fetching the new tip proves ancestry without moving HEAD."""
        module = self.create_populated_submodule()
        original = self.git(module, "rev-parse", "HEAD")
        self.git(self.module_source, "commit", "--allow-empty", "-m", "Upstream")
        self.assert_unverified_ref_preserved(module, "HEAD", original)
        self.git(module, "fetch", "origin")
        self.assertEqual(self.git(module, "rev-parse", "HEAD"), original)
        self.assert_local_removal(self.remove_worktree())

    def test_preserves_branch_deleted_upstream_even_if_its_name_is_reused(self):
        """Origin's tracking ref still points at the old tip in both cases."""
        module = self.create_populated_submodule()
        private = self.create_private_module_branch(module)
        self.git(module, "push", "origin", "private/work")
        self.git(self.module_source, "branch", "-D", "private/work")
        self.assert_private_branch_preserved(module, private)
        self.git(self.module_source, "branch", "private/work")
        self.assertEqual(self.git(module, "rev-parse", "origin/private/work"), private)
        self.assert_private_branch_preserved(module, private)

    def fetch_upstream_branch(self, module, *options):
        """Fetch a new branch of the module source and return its tip."""
        upstream = self.create_private_module_branch(self.module_source)
        self.git(module, *options, "fetch", "origin")
        self.assertEqual(self.git(module, "rev-parse", "origin/private/work"), upstream)
        return upstream

    def test_ignores_a_branch_deleted_upstream_without_local_work(self):
        """Only origin's tracking ref still reaches the deleted tip."""
        module = self.create_populated_submodule()
        # Like a clone, leave no reflog for the new tracking ref.
        self.fetch_upstream_branch(module, "-c", "core.logAllRefUpdates=false")
        self.git(self.module_source, "branch", "-D", "private/work")
        self.assert_local_removal(self.remove_worktree())

    def test_pruning_clears_a_fetched_branch_deleted_upstream(self):
        """The fetch logged the deleted tip."""
        module = self.create_populated_submodule()
        upstream = self.fetch_upstream_branch(module)
        self.git(self.module_source, "branch", "-D", "private/work")
        self.assert_unverified_ref_preserved(module, "origin/private/work", upstream)
        self.git(module, "fetch", "--prune", "origin")
        self.assert_local_removal(self.remove_worktree())

    def test_fetching_from_the_module_itself_cannot_publish_a_branch(self):
        """A tracking ref can point to the only copy of a private commit."""
        module = self.create_populated_submodule(embedded=True)
        private = self.create_private_module_branch(module)
        self.git(module, "remote", "add", "self", ".")
        self.git(module, "fetch", "self")
        self.assert_private_branch_preserved(module, private)
        self.git(module, "remote", "remove", "self")
        self.git(module, "push", "origin", "private/work")
        self.assert_local_removal(self.remove_worktree())

    def test_local_remote_cannot_publish_a_branch_under_origins_name(self):
        """Its push can leave a tracking ref behind after remote removal."""
        module = self.create_populated_submodule(embedded=True)
        private = self.create_private_module_branch(module)
        self.git(module, "remote", "add", "self", ".")
        spec = "refs/heads/*:refs/remotes/origin/*"
        self.git(module, "config", "remote.self.push", spec)
        self.git(module, "push", "self")
        self.assert_private_branch_preserved(module, private)
        self.git(module, "remote", "remove", "self")
        self.assertEqual(self.git(module, "rev-parse", "origin/private/work"), private)
        self.assert_private_branch_preserved(module, private)
        # The walk ignores the tracking tip, so only its reflog protects the commit.
        self.git(module, "branch", "-D", "private/work")
        self.assert_unverified_ref_preserved(module, "origin/private/work", private)

    def test_pushing_to_the_module_itself_cannot_publish_a_branch(self):
        """An external fetch URL does not make a push to the module itself safe."""
        module = self.create_populated_submodule()
        git_dir = self.git(module, "rev-parse", "--absolute-git-dir")
        private = self.create_private_module_branch(module)
        self.git(module, "remote", "set-url", "--push", "origin", module.as_uri())
        self.git(module, "push", "origin", "private/work")
        self.assert_rev_list_finds_nothing_unpushed(module)
        self.git(self.worktree, "submodule", "deinit", "module")
        self.assert_retained_ref(git_dir, "private/work", private)

    def test_requires_confirmation_from_the_fetch_url_after_a_push(self):
        """A successful push can leave a tracking ref Git cannot verify."""
        module = self.create_populated_submodule()
        private = self.create_private_module_branch(module)
        origin = self.git(module, "remote", "get-url", "origin")
        self.git(module, "remote", "set-url", "--push", "origin", origin)
        self.git(module, "remote", "set-url", "origin", ext_url(self.root / "missing"))
        self.git(module, "remote", "set-url", "--add", "origin", origin)
        self.git(module, "push", "origin", "private/work")
        self.assert_rev_list_finds_nothing_unpushed(module)
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertIn(
            "module: cannot list branches and tags of remote origin",
            result.stderr.splitlines(),
        )
        self.assertEqual(self.git(module, "rev-parse", "private/work"), private)

    def test_does_not_trust_a_ref_named_refs_remotes(self):
        """The walk skips refs/remotes/*, but not this exact ref."""
        module = self.create_populated_submodule()
        # Git cannot create refs/remotes while refs exist under it.
        self.git(module, "remote", "remove", "origin")
        private = self.create_private_module_branch(module)
        self.git(module, "update-ref", "refs/remotes", private)
        self.git(module, "branch", "-D", "private/work")
        self.git(module, "remote", "add", "origin", ext_url(self.module_source))
        self.assert_unverified_ref_preserved(module, "refs/remotes", private)


if __name__ == "__main__":
    unittest.main()
