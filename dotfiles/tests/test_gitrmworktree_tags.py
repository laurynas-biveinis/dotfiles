"""Exercise gitrmworktree's lookup of module commits in remote tags."""

import subprocess
import unittest

from gitrmworktree_test_utils import GitRmWorktreeTestCase


def ext_url(path):
    """Reach a local repository without the local path the script refuses."""
    return f"ext::git %s {path}"


class GitRmWorktreeSubmoduleTagTest(GitRmWorktreeTestCase):
    """Trust a module commit that only a tag reaches if a remote advertises it."""

    def reach_origin_through_ext(self, module):
        """Keep origin lookups working: the script refuses local-path remotes."""
        origin = self.git(module, "remote", "get-url", "origin")
        self.git(module, "remote", "set-url", "origin", ext_url(origin))
        return origin

    def assert_private_tag_preserved(self, module, private):
        """Check the refusal and the private tag target."""
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertIn(private, result.stderr)
        self.assertEqual(self.git(module, "rev-parse", "private^{commit}"), private)
        return result

    def test_removes_submodule_after_verifying_upstream_tags(self):
        """Only remote tags reach these two sibling commits."""
        module = self.create_populated_submodule()
        origin = self.reach_origin_through_ext(module)
        light = self.create_tagged_commit(origin, "light")
        self.create_tagged_commit(origin, "annotated", "-m", "Release")
        self.git(module, "fetch", "--tags")
        self.git(origin, "tag", "-m", "Never fetched", "unfetched", light)
        self.git(origin, "tag", "-d", "light")
        self.assert_local_removal(self.remove_worktree())

    def break_origin_after_fetching_a_tag(self):
        """Leave a module commit that only the unreachable origin's tag reaches."""
        module = self.create_populated_submodule()
        source = self.git(module, "remote", "get-url", "origin")
        self.create_tagged_commit(source, "release")
        self.git(module, "fetch", "--tags")
        missing = ext_url(self.root / "missing")
        self.git(module, "remote", "set-url", "origin", missing)
        return module, ext_url(source), missing

    def assert_only_origin_lookup_fails(self, *later_failing_remotes):
        """Ask a failing origin, then a remote advertising the module's tag."""
        module, source, missing = self.break_origin_after_fetching_a_tag()
        self.git(module, "remote", "add", "source", source)
        for remote in later_failing_remotes:
            self.git(module, "remote", "add", remote, missing)
        result = self.remove_worktree()
        self.assert_local_removal(result)
        self.assertEqual(
            [line for line in result.stderr.splitlines() if "cannot list tags" in line],
            ["module: cannot list tags of remote origin"],
        )

    def test_checks_populated_module_remotes_once(self):
        """The modules-directory walk skips repositories foreach checked."""
        self.assert_only_origin_lookup_fails()

    def test_does_not_look_up_tags_without_remotes(self):
        """A module without remotes has nothing to ask, not a remote named ''."""
        module = self.create_populated_submodule()
        self.git(module, "remote", "remove", "origin")
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertNotIn("cannot list tags", result.stderr)

    def test_asks_a_hand_configured_remote_by_its_whole_name(self):
        """Field splitting would ask remotes a and b instead of a b."""
        module, source, _ = self.break_origin_after_fetching_a_tag()
        self.git(module, "config", "remote.a b.url", source)
        self.assert_local_removal(self.remove_worktree())

    def test_stops_at_the_first_remote_that_verifies_every_commit(self):
        """A later remote is not asked once every commit is verified."""
        self.assert_only_origin_lookup_fails("vanished")

    def test_local_remote_cannot_publish_a_private_tag(self):
        """The module itself, reached through a local path, keeps no other copy."""
        module = self.create_populated_submodule()
        private = self.create_tagged_commit(module, "private")
        self.git(module, "remote", "add", "self", ".")
        result = self.assert_private_tag_preserved(module, private)
        self.assertIn(
            "module: cannot list tags of remote self", result.stderr.splitlines()
        )
        for allowed in ("file", "ssh:file:https"):
            with self.subTest(allowed=allowed):
                self.env["GIT_ALLOW_PROTOCOL"] = allowed
                result = self.assert_private_tag_preserved(module, private)
                self.assertIn(
                    "module: GIT_ALLOW_PROTOCOL allows file, not checking remote tags",
                    result.stderr.splitlines(),
                )

    def test_local_replacement_cannot_retarget_an_upstream_tag(self):
        """Only the original release tag is published."""
        module = self.create_populated_submodule()
        self.reach_origin_through_ext(module)
        self.git(module, "tag", "-m", "Upstream", "release")
        self.git(module, "push", "origin", "refs/tags/release")
        private = self.create_tagged_commit(module, "private", "-m", "Private")
        self.git(module, "replace", "refs/tags/release", "refs/tags/private")
        self.assert_private_tag_preserved(module, private)

    def test_does_not_fetch_missing_advertised_objects(self):
        """A partial clone would fetch them from its promisor remote."""
        module = self.create_populated_submodule()
        origin = self.reach_origin_through_ext(module)
        self.git(module, "config", "core.repositoryFormatVersion", "1")
        self.git(module, "config", "extensions.partialClone", "origin")
        self.git(origin, "tag", "-m", "Never fetched", "unfetched")
        unfetched = self.git(origin, "rev-parse", "unfetched")
        private = self.create_tagged_commit(module, "private")
        self.assert_private_tag_preserved(module, private)
        result = subprocess.run(
            ["git", "-C", str(module), "--no-lazy-fetch", "cat-file", "-e", unfetched],
            env=self.env,
            check=False,
            capture_output=True,
            text=True,
        )
        self.assertEqual(result.returncode, 1, result.stderr)

    def test_retained_module_lookup_follows_the_submodule_protocol_policy(self):
        """Only git submodule foreach sets GIT_PROTOCOL_FROM_USER=0 itself."""
        module = self.create_populated_submodule()
        self.reach_origin_through_ext(module)
        private = self.create_tagged_commit(module, "private")
        self.git(module, "push", "origin", "refs/tags/private")
        git_dir = self.git(module, "rev-parse", "--absolute-git-dir")
        self.git(self.worktree, "submodule", "deinit", "module")
        self.assertEqual(self.env["GIT_CONFIG_KEY_3"], "protocol.ext.allow")
        self.env["GIT_CONFIG_VALUE_3"] = "user"
        self.assert_retained_ref(git_dir, "private", private)
        self.env["GIT_CONFIG_VALUE_3"] = "always"
        self.assert_local_removal(self.remove_worktree())

    def test_preserves_private_submodule_commits_referenced_only_by_tags(self):
        """Both tag types retain private work until a remote ref reaches it."""
        module = self.create_populated_submodule()
        origin = self.reach_origin_through_ext(module)
        self.git(origin, "tag", "private")
        private = self.create_tagged_commit(module, "private")
        self.assert_private_tag_preserved(module, private)
        self.git(module, "tag", "-f", "-m", "Keep private work", "private", private)
        self.assert_private_tag_preserved(module, private)
        self.git(module, "push", "origin", f"{private}:refs/heads/published")
        self.assert_local_removal(self.remove_worktree())

    def test_combines_the_tags_of_all_remotes(self):
        """Each remote advertises a tag on only one of the module's commits."""
        module = self.create_populated_submodule()
        origin = self.reach_origin_through_ext(module)
        mirror = self.root / "mirror"
        self.git(self.root, "clone", "--bare", origin, str(mirror))
        self.create_tagged_commit(origin, "first")
        self.create_tagged_commit(mirror, "second")
        self.git(module, "remote", "add", "mirror", ext_url(mirror))
        self.git(module, "fetch", "--tags", "origin")
        self.git(module, "fetch", "--tags", "mirror")
        self.assert_local_removal(self.remove_worktree())


if __name__ == "__main__":
    unittest.main()
