"""Exercise worktree removal against disposable repositories and local remotes."""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[2] / "git/usr/bin/gitrmworktree"


class GitRmWorktreeTestCase(unittest.TestCase):
    """Refusals must preserve both the worktree and its branches."""

    def setUp(self):
        self.root = Path(tempfile.mkdtemp(prefix="gitrmworktree-")).resolve()
        self.addCleanup(shutil.rmtree, self.root)
        self.env = {
            key: value
            for key, value in os.environ.items()
            if not key.startswith("GIT_")
        }
        self.env.update(
            GIT_CONFIG_NOSYSTEM="1",
            GIT_CONFIG_GLOBAL="/dev/null",
            GIT_CONFIG_COUNT="2",
            GIT_CONFIG_KEY_0="gc.auto",
            GIT_CONFIG_VALUE_0="0",
            GIT_CONFIG_KEY_1="maintenance.auto",
            GIT_CONFIG_VALUE_1="false",
            GIT_AUTHOR_NAME="Worktree Test",
            GIT_AUTHOR_EMAIL="worktree@example.invalid",
            GIT_COMMITTER_NAME="Worktree Test",
            GIT_COMMITTER_EMAIL="worktree@example.invalid",
            GIT_TERMINAL_PROMPT="0",
            ZDOTDIR=str(self.root),
        )
        self.main = self.root / "main"
        self.remote = self.root / "remote.git"
        self.worktree = self.root / "worktree"
        self.git(
            self.root, "init", "--bare", "--initial-branch=master", str(self.remote)
        )
        self.git(self.root, "clone", str(self.remote), str(self.main))
        (self.main / "tracked").write_text("original\n", encoding="utf-8")
        self.git(self.main, "add", "tracked")
        self.git(self.main, "commit", "-m", "Initial")
        self.git(self.main, "push", "-u", "origin", "master")

    def git(self, directory, *arguments):
        """Run fixture commands fail-fast, returning stdout."""
        return subprocess.run(
            ["git", "-C", str(directory), *arguments],
            env=self.env,
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()

    def create_worktree(self, branch="topic", unmerged=False):
        """Create a pushed branch with optional work beyond master."""
        self.git(self.main, "worktree", "add", "-b", branch, str(self.worktree))
        if unmerged:
            self.git(self.worktree, "commit", "--allow-empty", "-m", "Topic work")
        self.git(self.worktree, "push", "-u", "origin", branch)
        return self.git(self.worktree, "rev-parse", "HEAD")

    def remove_worktree(self, *options, target=None):
        """Invoke the public command without loading personal Zsh configuration."""
        return subprocess.run(
            [
                "/bin/zsh",
                "-df",
                str(SCRIPT),
                *options,
                str(self.worktree if target is None else target),
            ],
            cwd=self.root,
            env=self.env,
            check=False,
            capture_output=True,
            text=True,
        )

    def assert_local_removal(self, result, branch="topic", returncode=0):
        """Assert that both the checkout and its local branch were removed."""
        self.assertEqual(result.returncode, returncode, result.stderr)
        self.assertFalse(self.worktree.exists())
        self.assert_branch_absent(self.main, branch)

    def assert_branch_absent(self, directory, branch="topic"):
        """Assert ref absence without treating a Git error as absence."""
        self.assertEqual(
            self.git(
                directory, "for-each-ref", "--format=%(refname)", f"refs/heads/{branch}"
            ),
            "",
        )

    def create_merged_worktree_with_older_local_upstream(self):
        """Create a topic merged into master while its local upstream stays behind."""
        base = self.git(self.main, "rev-parse", "master")
        self.git(self.main, "branch", "base")
        commit = self.create_worktree(unmerged=True)
        self.git(self.main, "merge", "--ff-only", "topic")
        self.git(self.main, "push", "origin", "master")
        self.git(self.main, "config", "branch.topic.remote", ".")
        self.git(self.main, "config", "branch.topic.merge", "refs/heads/base")
        return base, commit

    def assert_module_refusal(self, result, path="module"):
        """Assert that a submodule guard refused removal, naming the path."""
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn(
            f"{path} has unpushed commits, a stash or a ref symlink, or cannot be read",
            result.stderr.splitlines(),
        )

    def assert_inspection_refusal(self, result, path, kind="entry"):
        """Assert that the retained-module walk refused a path it cannot trust."""
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn(
            f"Cannot safely inspect submodule {kind} {path}",
            result.stderr.splitlines(),
        )

    def add_submodule(self, parent, source, name):
        """Commit a local submodule to its parent."""
        self.git(
            parent,
            "-c",
            "protocol.file.allow=always",
            "submodule",
            "add",
            str(source),
            name,
        )
        self.git(parent, "commit", "-am", f"Add {name}")

    def create_populated_submodule(self, name="module", nested=False, embedded=False):
        """Return a populated worktree module whose initial commit is published."""
        source = self.root / "module-source"
        self.git(self.root, "init", "--initial-branch=master", str(source))
        (source / "content").write_text("original\n", encoding="utf-8")
        self.git(source, "add", "content")
        self.git(source, "commit", "-m", "Module initial")
        if nested:
            outer = self.root / "outer"
            self.git(self.root, "init", "--initial-branch=master", str(outer))
            self.add_submodule(outer, source, "deps/inner")
            source = outer
        self.add_submodule(self.main, source, name)
        self.git(self.main, "push", "origin", "master")
        self.create_worktree()
        if embedded:
            self.git(self.worktree, "clone", str(source), name)
        else:
            self.git(
                self.worktree,
                "-c",
                "protocol.file.allow=always",
                "submodule",
                "update",
                "--init",
                "--recursive",
            )
        return self.worktree / name

    def create_private_module_branch(self, module):
        """Leave the private commit reachable only through its branch."""
        base = self.git(module, "rev-parse", "HEAD")
        self.git(module, "switch", "-c", "private/work")
        self.git(module, "commit", "--allow-empty", "-m", "Unpushed work")
        commit = self.git(module, "rev-parse", "HEAD")
        self.git(module, "switch", "--detach", base)
        return commit

    def assert_retained_ref(self, git_dir, ref, expected):
        """Check the refusal and the private ref without a module checkout."""
        self.assert_module_refusal(self.remove_worktree(), git_dir)
        self.assertEqual(self.git(git_dir, "--work-tree=.", "rev-parse", ref), expected)

    def stash_module_work(self, module, content="stashed work\n"):
        """Return the stash ID before the module checkout can disappear."""
        (module / "content").write_text(content, encoding="utf-8")
        self.git(module, "stash", "push", "-m", "Keep this")
        return self.git(module, "rev-parse", "refs/stash")


class GitRmWorktreeTest(GitRmWorktreeTestCase):
    """Validate the target and local-work policy before removing anything."""

    def test_refuses_hidden_untracked_files(self):
        """The default guard includes untracked files hidden by Git configuration."""
        self.create_worktree()
        self.git(self.worktree, "config", "status.showUntrackedFiles", "no")
        (self.worktree / "new").write_text("keep me\n", encoding="utf-8")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 4, result.stderr)
        self.assertIn("has uncommitted changes", result.stderr)
        self.assertIn("?? new", result.stderr)
        self.assertEqual(
            (self.worktree / "new").read_text(encoding="utf-8"), "keep me\n"
        )

    def test_branch_name_containing_master_does_not_prove_a_merge(self):
        """The old substring guard deletes this unmerged branch's worktree."""
        commit = self.create_worktree("fix-master-build", unmerged=True)
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn("is not fully merged", result.stderr)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)
        self.assertEqual(
            self.git(self.remote, "rev-parse", "refs/heads/fix-master-build"), commit
        )

    def test_refuses_tracked_changes(self):
        """Both unstaged and staged edits survive default removal."""
        commit = self.create_worktree()
        (self.worktree / "tracked").write_text("changed\n", encoding="utf-8")
        for staged in (False, True):
            with self.subTest(staged=staged):
                result = self.remove_worktree()
                self.assertEqual(result.returncode, 4, result.stderr)
                self.assertIn("has uncommitted changes", result.stderr)
                self.assertEqual(
                    (self.worktree / "tracked").read_text(encoding="utf-8"), "changed\n"
                )
                self.assertEqual(
                    self.git(self.remote, "rev-parse", "refs/heads/topic"), commit
                )
                self.git(self.worktree, "add", "tracked")

    def test_force_discards_dirty_files_and_unmerged_local_commit(self):
        """An explicit --force still permits discarding local work."""
        self.create_worktree()
        self.git(self.worktree, "commit", "--allow-empty", "-m", "Local only")
        (self.worktree / "new").write_text("discard\n", encoding="utf-8")
        result = self.remove_worktree("--force")
        self.assert_local_removal(result)
        self.assert_branch_absent(self.remote)

    def test_ignored_build_output_does_not_block_removal(self):
        """Ignored files do not turn a finished worktree into dirty work."""
        self.create_worktree()
        (self.main / ".git/info/exclude").write_text("build/\n", encoding="utf-8")
        (self.worktree / "build").mkdir()
        (self.worktree / "build/output").write_text("generated\n", encoding="utf-8")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())

    def test_refuses_main_worktree(self):
        """Reject the main checkout without changing its branch."""
        before = self.git(self.main, "rev-parse", "HEAD")
        result = self.remove_worktree(target=self.main)
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("is not a linked worktree", result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "HEAD"), before)
        self.assertEqual(self.git(self.remote, "rev-parse", "master"), before)

    def test_refuses_worktree_subdirectory(self):
        """Reject a subdirectory before any removal or remote change."""
        commit = self.create_worktree()
        nested = self.worktree / "nested"
        nested.mkdir()
        result = self.remove_worktree(target=nested)
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("is not the top of a worktree", result.stderr)
        self.assertTrue(nested.is_dir())
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)

    def test_refuses_linked_master_by_default(self):
        """Protect the trunk even when it is in a linked worktree."""
        commit = self.git(self.main, "rev-parse", "master")
        self.git(self.main, "switch", "-c", "holding")
        self.git(self.main, "worktree", "add", str(self.worktree), "master")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn("Refusing to delete master", result.stderr)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)
        self.assertEqual(self.git(self.remote, "rev-parse", "master"), commit)

    def test_refuses_separate_git_directory(self):
        """Fail before side effects when the main directory cannot be inferred."""
        self.git(self.main, "init", "--separate-git-dir=" + str(self.root / "separate"))
        commit = self.create_worktree()
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("Unsupported repository layout", result.stderr)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)

    def test_accepts_a_symlink_to_the_worktree_root(self):
        """Resolve a root alias to the registered worktree."""
        self.create_worktree()
        alias = self.root / "alias"
        alias.symlink_to(self.worktree, target_is_directory=True)
        result = self.remove_worktree(target=alias)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())

    def test_refuses_detached_head_by_default(self):
        """Explain detached HEAD refusal independently of remote configuration."""
        commit = self.create_worktree()
        self.git(self.worktree, "switch", "--detach")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("is not on a branch (detached HEAD", result.stderr)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)


class GitRmWorktreeRemovalTest(GitRmWorktreeTestCase):
    """Keep other worktrees and private submodule work intact."""

    def test_locked_worktree_is_preserved(self):
        """Default removal honors a worktree lock."""
        commit = self.create_worktree()
        self.git(self.main, "worktree", "lock", str(self.worktree))
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 128, result.stderr)
        self.assertIn("locked", result.stderr)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)

    def test_preserves_submodule_only_branch_commits(self):
        """Protect an embedded Git directory outside the modules tree."""
        module = self.create_populated_submodule(embedded=True)
        self.assertTrue((module / ".git").is_dir())
        commit = self.create_private_module_branch(module)
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertEqual(self.git(module, "rev-parse", "private/work"), commit)

    def test_preserves_nested_branch_after_parent_deinit(self):
        """Look inside the deinitialized parent's own modules directory."""
        inner = self.create_populated_submodule(nested=True) / "deps/inner"
        git_dir = self.git(inner, "rev-parse", "--absolute-git-dir")
        commit = self.create_private_module_branch(inner)
        self.git(self.worktree, "submodule", "deinit", "module")
        self.assert_retained_ref(git_dir, "private/work", commit)

    def test_refuses_symlinked_submodule_ref(self):
        """A readable ref symlink can resolve to a published commit."""
        module = self.create_populated_submodule()
        git_dir = Path(self.git(module, "rev-parse", "--absolute-git-dir"))
        self.git(module, "branch", "published")
        link = git_dir / "refs/heads/linked"
        link.symlink_to("published")
        result = self.remove_worktree()
        self.assert_module_refusal(result)
        self.assertIn("refs/heads/linked\n", result.stderr)
        self.assertEqual(link.readlink(), Path("published"))

    @unittest.skipIf(os.geteuid() == 0, "root can list mode 0111 directories")
    def test_refuses_unreadable_submodule_ref_directory(self):
        """Git can silently omit a private branch from rev-list --all."""
        module = self.create_populated_submodule()
        git_dir = Path(self.git(module, "rev-parse", "--absolute-git-dir"))
        commit = self.create_private_module_branch(module)
        self.git(self.worktree, "submodule", "deinit", "module")
        private = git_dir / "refs/heads/private"
        private.chmod(0o111)
        self.addCleanup(private.chmod, 0o755)
        with self.assertRaises(PermissionError):
            os.listdir(private)
        self.assert_retained_ref(git_dir, "private/work^{commit}", commit)
        self.assertTrue(self.worktree.is_dir())

    def test_refuses_symlinks_in_retained_modules(self):
        """Check the modules path itself as well as repository entries."""
        module = self.create_populated_submodule()
        git_dir = Path(self.git(module, "rev-parse", "--absolute-git-dir"))
        self.git(self.worktree, "submodule", "deinit", "module")
        target = self.root / "target"
        for entry, kind in (
            (git_dir.parent, "entry"),
            (git_dir, "entry"),
            (git_dir / "HEAD", "file"),
            (git_dir / "config", "file"),
        ):
            with self.subTest(entry=entry):
                entry.rename(target)
                entry.symlink_to(target)
                result = self.remove_worktree()
                link = entry.readlink()
                entry.unlink()
                target.rename(entry)
                self.assert_inspection_refusal(result, entry, kind)
                self.assertEqual(link, target)

    @unittest.skipIf(os.geteuid() == 0, "root can list and search any directory")
    def test_refuses_unreadable_retained_modules_directory(self):
        """A directory the walk cannot list or search may hide repositories."""
        module = self.create_populated_submodule("deps/inner")
        directory = Path(self.git(module, "rev-parse", "--absolute-git-dir")).parent
        self.git(self.worktree, "submodule", "deinit", "deps/inner")
        self.addCleanup(directory.chmod, 0o755)
        for mode in (0o111, 0o600):
            with self.subTest(mode=oct(mode)):
                directory.chmod(mode)
                result = self.remove_worktree()
                directory.chmod(0o755)
                self.assert_inspection_refusal(result, directory)
                self.assertTrue(self.worktree.is_dir())

    def test_refuses_stray_file_in_retained_modules(self):
        """Report a non-directory entry instead of skipping it."""
        module = self.create_populated_submodule()
        stray = Path(self.git(module, "rev-parse", "--absolute-git-dir")).parent / "x"
        stray.write_text("stray\n", encoding="utf-8")
        result = self.remove_worktree()
        self.assert_inspection_refusal(result, stray)
        self.assertEqual(stray.read_text(encoding="utf-8"), "stray\n")

    def test_removes_populated_submodule_with_only_published_work(self):
        """Allow published modules with paths that resemble Git metadata."""
        self.create_populated_submodule("HEAD/config")
        result = self.remove_worktree()
        self.assert_local_removal(result)

    def test_keeps_other_missing_worktree_registrations(self):
        """Removing one checkout must not prune other registrations."""
        self.create_worktree()
        other = self.root / "other"
        self.git(self.main, "worktree", "add", "-b", "other", str(other))
        other.rename(self.root / "moved-other")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(
            "worktree " + str(other) + "\n",
            self.git(self.main, "worktree", "list", "--porcelain"),
        )

    def test_refuses_unreadable_populated_submodule(self):
        """Unreadable module metadata must fail closed by default."""
        module = self.create_populated_submodule()
        (module / ".git").write_text(
            "gitdir: /nonexistent/gitrmworktree-test\n", encoding="utf-8"
        )
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 128, result.stderr)
        self.assertEqual((module / "content").read_text(encoding="utf-8"), "original\n")

    def test_preserves_unpushed_detached_submodule_commit(self):
        """Protect a module commit referenced only by its detached HEAD."""
        module = self.create_populated_submodule()
        self.git(module, "commit", "--allow-empty", "-m", "Detached module work")
        commit = self.git(module, "rev-parse", "HEAD")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 4, result.stderr)
        self.assertEqual(self.git(module, "rev-parse", "HEAD"), commit)

    def test_submodule_edits_require_force_despite_ignore_configuration(self):
        """Honor the dirty policy even when Git normally hides module edits."""
        module = self.create_populated_submodule()
        self.git(self.main, "config", "submodule.module.ignore", "all")
        (module / "content").write_text("edited\n", encoding="utf-8")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 4, result.stderr)
        self.assertEqual((module / "content").read_text(encoding="utf-8"), "edited\n")
        result = self.remove_worktree("--force")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())

    def test_force_removes_locked_worktree_with_private_submodule_work(self):
        """Force overrides locks as well as private module commits and stashes."""
        module = self.create_populated_submodule()
        self.git(module, "switch", "-c", "private-work")
        self.git(module, "commit", "--allow-empty", "-m", "Private work")
        (module / "content").write_text("stashed work\n", encoding="utf-8")
        self.git(module, "stash", "push", "-m", "Private stash")
        self.git(self.main, "worktree", "lock", str(self.worktree))
        result = self.remove_worktree("--force")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())
        self.assertNotIn(
            f"worktree {self.worktree}\n",
            self.git(self.main, "worktree", "list", "--porcelain"),
        )

    def test_preserves_private_submodule_commits_referenced_only_by_tags(self):
        """Both tag types retain private work until a remote ref reaches it."""
        module = self.create_populated_submodule()
        published = self.git(module, "rev-parse", "HEAD")
        self.git(module, "commit", "--allow-empty", "-m", "Private tagged work")
        private = self.git(module, "rev-parse", "HEAD")
        self.git(module, "switch", "--detach", published)
        for options in ((), ("-a", "-m", "Keep private work")):
            with self.subTest(options=options):
                self.git(module, "tag", *options, "private", private)
                result = self.remove_worktree()
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertEqual(
                    self.git(module, "rev-parse", "private^{commit}"), private
                )
                self.git(module, "tag", "-d", "private")
        self.git(module, "tag", "private", private)
        self.git(module, "push", "origin", "private:refs/heads/published")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())

    def test_preserves_private_submodule_notes_unless_forced(self):
        """Protect private commits outside branch and tag refs unless forced."""
        module = self.create_populated_submodule()
        self.git(module, "notes", "add", "-m", "Private note")
        note = self.git(module, "rev-parse", "refs/notes/commits")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(self.git(module, "rev-parse", "refs/notes/commits"), note)
        result = self.remove_worktree("--force")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())


class GitRmWorktreeSubmoduleStashTest(GitRmWorktreeTestCase):
    """Keep submodule stashes, including ones rev-list --all cannot see."""

    def test_preserves_deinitialized_submodule_stash(self):
        """Deinit leaves the stash in the worktree's module repository."""
        module = self.create_populated_submodule()
        git_dir = self.git(module, "rev-parse", "--absolute-git-dir")
        stash = self.stash_module_work(module)
        self.git(self.worktree, "submodule", "deinit", "module")
        self.assert_retained_ref(git_dir, "refs/stash", stash)

    def test_preserves_removed_submodule_stash(self):
        """A merged removal is safe only once the retained stash is gone."""
        module = self.create_populated_submodule()
        git_dir = self.git(module, "rev-parse", "--absolute-git-dir")
        stash = self.stash_module_work(module)
        self.git(self.worktree, "rm", "module")
        self.git(self.worktree, "commit", "-m", "Remove module")
        self.git(self.main, "merge", "--ff-only", "topic")
        self.assert_retained_ref(git_dir, "refs/stash", stash)
        self.git(git_dir, "--work-tree=.", "stash", "clear")
        self.assert_local_removal(self.remove_worktree())

    def test_refuses_unreadable_stash_reference(self):
        """Distinguish a missing module stash from an unreadable stash ref."""
        module = self.create_populated_submodule()
        git_dir = Path(self.git(module, "rev-parse", "--absolute-git-dir"))
        for contents in ("not-an-object-id\n", "ref: refs/heads/missing\n"):
            with self.subTest(contents=contents):
                (git_dir / "refs/stash").write_text(contents, encoding="utf-8")
                result = self.remove_worktree()
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertEqual(
                    (git_dir / "refs/stash").read_text(encoding="utf-8"), contents
                )

    def test_preserves_older_stash_behind_published_tip(self):
        """rev-list --all misses a stash kept only in the reflog."""
        module = self.create_populated_submodule()
        older = self.stash_module_work(module)
        newer = self.stash_module_work(module, "published stash\n")
        self.git(module, "push", "origin", f"{newer}:refs/heads/published-stash")
        self.assertEqual(
            self.git(
                module, "rev-list", "-n", "1", "HEAD", "--all", "--not", "--remotes"
            ),
            "",
        )
        self.assertEqual(
            self.git(module, "rev-list", "-n", "1", older, "--not", "--remotes"), older
        )
        self.assert_module_refusal(self.remove_worktree())
        self.assertEqual(self.git(module, "rev-parse", "stash@{1}"), older)


class GitRmWorktreeRemoteTest(GitRmWorktreeTestCase):
    """Choose and verify remote branches before deletion."""

    def make_origin_unreachable(self):
        """Point fetches at a missing repository without deleting the fixture remote."""
        self.git(
            self.main, "remote", "set-url", "origin", str(self.root / "unavailable.git")
        )

    def test_push_default_takes_precedence_over_upstream_remote(self):
        """Use the configured push destination before the pull destination."""
        commit = self.create_worktree()
        publish = self.root / "publish.git"
        self.git(self.root, "init", "--bare", str(publish))
        self.git(self.main, "remote", "add", "publish", str(publish))
        self.git(self.worktree, "push", "publish", "topic")
        self.git(self.main, "config", "remote.pushDefault", "publish")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)
        self.assertEqual(
            self.git(
                publish, "for-each-ref", "--format=%(refname)", "refs/heads/topic"
            ),
            "",
        )

    def test_branch_push_remote_overrides_push_default(self):
        """A branch-specific push remote remains the highest-priority choice."""
        self.create_worktree()
        self.git(self.main, "config", "remote.pushDefault", "not-a-remote")
        self.git(self.main, "config", "branch.topic.pushRemote", "origin")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_branch_absent(self.remote)
        self.assertFalse(self.worktree.exists())

    def test_no_configured_remote_skips_remote_deletion(self):
        """A branch without a configured destination can be removed locally."""
        commit = self.create_worktree()
        self.git(self.main, "config", "--remove-section", "branch.topic")
        self.make_origin_unreachable()
        result = self.remove_worktree()
        self.assert_local_removal(result)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)

    def test_local_upstream_skips_remote_deletion(self):
        """A local upstream must not cause a push that deletes local refs."""
        base, commit = self.create_merged_worktree_with_older_local_upstream()
        self.make_origin_unreachable()
        result = self.remove_worktree()
        self.assert_local_removal(result)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)
        self.assertEqual(self.git(self.main, "rev-parse", "base"), base)

    def test_deletion_uses_master_instead_of_an_older_local_upstream(self):
        """A topic merged into master can be deleted despite an older upstream."""
        base, _ = self.create_merged_worktree_with_older_local_upstream()
        self.git(self.main, "config", "branch.topic.pushRemote", "origin")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            self.git(self.main, "for-each-ref", "--format=%(refname)", "refs/heads"),
            "refs/heads/base\nrefs/heads/master",
        )
        self.assertEqual(self.git(self.main, "rev-parse", "base"), base)
        self.assertFalse(self.worktree.exists())

    def test_removes_worktree_without_any_remote_or_upstream(self):
        """A local-only repository does not need a pull destination for removal."""
        self.create_worktree()
        self.git(self.main, "remote", "remove", "origin")
        result = self.remove_worktree()
        self.assert_local_removal(result)

    def test_differently_named_upstream_does_not_select_an_unrelated_remote_branch(
        self,
    ):
        """Avoid deleting an unrelated same-named branch on the pull remote."""
        self.create_worktree()
        self.git(self.main, "config", "branch.topic.merge", "refs/heads/master")
        self.git(self.worktree, "commit", "--allow-empty", "-m", "Remote only")
        commit = self.git(self.worktree, "rev-parse", "HEAD")
        self.git(self.worktree, "push", "origin", "topic")
        self.git(self.worktree, "reset", "--hard", "master")
        result = self.remove_worktree()
        self.assert_local_removal(result)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)

    def test_force_uses_pull_remote_despite_differently_named_upstream(self):
        """Force overrides the conservative pull-remote fallback."""
        self.create_worktree()
        self.git(self.main, "config", "branch.topic.merge", "refs/heads/master")
        self.git(self.worktree, "commit", "--allow-empty", "-m", "Remote only")
        self.git(self.worktree, "push", "origin", "topic")
        self.git(self.worktree, "reset", "--hard", "master")
        result = self.remove_worktree("--force")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assert_branch_absent(self.remote)

    def test_refuses_remote_commits_missing_from_master(self):
        """Default removal preserves remote work missing from master."""
        base = self.create_worktree()
        self.git(self.worktree, "commit", "--allow-empty", "-m", "Remote only")
        remote_tip = self.git(self.worktree, "rev-parse", "HEAD")
        self.git(self.worktree, "push", "origin", "topic")
        self.git(self.worktree, "reset", "--hard", "master")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn(
            "Remote branch origin/topic has commits not in master", result.stderr
        )
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), base)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), remote_tip)

    def advance_remote_topic(self, remote):
        """Create a remote-only commit without updating the checkout tracking refs."""
        tree = self.git(remote, "rev-parse", "topic^{tree}")
        commit = self.git(
            remote, "commit-tree", tree, "-p", "topic", "-m", "Other clone work"
        )
        self.git(remote, "update-ref", "refs/heads/topic", commit)
        return commit

    def test_narrow_fetch_configuration_does_not_hide_remote_commits(self):
        """Inspect the remote branch even when the configured fetch omits it."""
        base = self.create_worktree()
        remote_tip = self.advance_remote_topic(self.remote)
        self.git(
            self.main,
            "config",
            "remote.origin.fetch",
            "+refs/heads/master:refs/remotes/origin/master",
        )
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), remote_tip)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), base)

    def test_remote_advance_between_check_and_push_is_not_deleted(self):
        """A stale deletion lease must preserve concurrent remote work."""
        base = self.create_worktree()
        tree = self.git(self.remote, "rev-parse", "topic^{tree}")
        new_tip = self.git(
            self.remote, "commit-tree", tree, "-p", "topic", "-m", "Concurrent work"
        )
        wrapper_dir = self.root / "bin"
        wrapper_dir.mkdir()
        wrapper = wrapper_dir / "git"
        wrapper.write_text(
            """#!/bin/sh
set -eu
for argument do
    if [ "$argument" = push ]; then
        "$WORKTREE_TEST_GIT" -C "$WORKTREE_TEST_REMOTE" update-ref \\
            refs/heads/topic "$WORKTREE_TEST_TIP"
        break
    fi
done
exec "$WORKTREE_TEST_GIT" "$@"
""",
            encoding="utf-8",
        )
        wrapper.chmod(493)
        real_git = shutil.which("git")
        assert isinstance(real_git, str)
        self.env.update(
            WORKTREE_TEST_GIT=real_git,
            WORKTREE_TEST_REMOTE=str(self.remote),
            WORKTREE_TEST_TIP=new_tip,
        )
        self.env["PATH"] = str(wrapper_dir) + ":" + self.env["PATH"]
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), new_tip)
        self.assertEqual(self.git(self.main, "rev-parse", "topic"), base)

    def test_checks_push_url_instead_of_fetch_url(self):
        """Validate the destination that actually receives branch deletion."""
        base = self.create_worktree()
        published = self.root / "published.git"
        self.git(self.root, "clone", "--bare", str(self.remote), str(published))
        remote_tip = self.advance_remote_topic(published)
        self.git(self.main, "remote", "set-url", "--push", "origin", str(published))
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(self.git(published, "rev-parse", "topic"), remote_tip)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), base)

    def test_missing_remote_branch_allows_local_removal(self):
        """An already deleted remote branch does not block local cleanup."""
        self.create_worktree()
        self.git(self.remote, "update-ref", "-d", "refs/heads/topic")
        result = self.remove_worktree()
        self.assert_local_removal(result)

    def test_multiple_push_urls_are_refused_before_removal(self):
        """Refuse ambiguous multi-destination deletion before changing anything."""
        commit = self.create_worktree()
        published = self.root / "published.git"
        self.git(self.root, "clone", "--bare", str(self.remote), str(published))
        self.git(self.main, "remote", "set-url", "--push", "origin", str(self.remote))
        self.git(
            self.main, "remote", "set-url", "--add", "--push", "origin", str(published)
        )
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("multiple push URLs", result.stderr)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)
        self.assertEqual(self.git(published, "rev-parse", "topic"), commit)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)

    def test_force_deletes_unmerged_remote_branch(self):
        """Force bypasses remote merge protection as explicitly requested."""
        self.create_worktree(unmerged=True)
        result = self.remove_worktree("--force")
        self.assert_local_removal(result)
        self.assert_branch_absent(self.remote)

    def test_refuses_push_url_rewritten_again_during_verification(self):
        """Do not validate a decoy after expanding the push URL a second time."""
        commit = self.create_worktree()
        decoy = self.root / "decoy.git"
        self.git(self.root, "clone", "--bare", str(self.remote), str(decoy))
        remote_tip = self.advance_remote_topic(self.remote)
        self.git(self.main, "config", "remote.origin.url", "test:remote")
        self.git(self.main, "config", "url.../remote.git.insteadOf", "test:remote")
        self.git(self.main, "config", f"url.{decoy}.insteadOf", "../remote.git")
        result = self.remove_worktree()
        self.assertEqual(result.returncode, 3, result.stderr)
        self.assertIn("rewritten during verification", result.stderr)
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), commit)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), remote_tip)
        self.assertEqual(self.git(decoy, "rev-parse", "topic"), commit)


class GitRmWorktreeForceTest(GitRmWorktreeTestCase):
    """Force overrides safety policy while Git still reports operation errors."""

    def test_force_preserves_relative_remote_url_resolution(self):
        """Resolve relative push destinations from the original main context."""
        self.worktree = self.root / "targets" / "worktree"
        self.worktree.parent.mkdir()
        self.assert_force_preserves_relative_remotes(
            self.main, "../remote.git", self.worktree.parent / "remote.git"
        )

    def test_force_resolves_relative_remotes_with_separate_metadata(self):
        """Use the target root when metadata is not a discoverable checkout."""
        self.separate_git_directory("metadata/deeper/repo")
        self.worktree = self.root / "targets" / "worktree"
        self.worktree.parent.mkdir()
        self.assert_force_preserves_relative_remotes(
            self.worktree, "../../remote.git", self.root / "metadata" / "remote.git"
        )

    def test_force_uses_git_discovered_parent_for_dotgit_metadata(self):
        """Honor Git's discovered checkout for metadata literally named .git."""
        metadata = self.separate_git_directory("metadata/.git").parent
        self.worktree = self.root / "targets" / "worktree"
        self.worktree.parent.mkdir()
        self.assert_force_preserves_relative_remotes(
            metadata, "../remote.git", self.worktree.parent / "remote.git"
        )

    def test_force_preserves_native_url_rewriting(self):
        """Do not reinject an expanded URL and apply a second rewrite."""
        metadata = self.separate_git_directory("metadata/repo").parent
        commit = self.create_worktree()
        decoy = metadata / "remote.git"
        self.git(self.root, "clone", "--bare", str(self.remote), str(decoy))
        self.git(self.main, "config", "remote.origin.url", "test:remote")
        self.git(self.main, "config", "url.../remote.git.insteadOf", "test:remote")
        self.git(self.main, "config", f"url.{decoy}.insteadOf", str(self.remote))
        config = self.git(self.main, "config", "--get-regexp", r"^(remote\.|url\.)")
        result = self.remove_worktree("--force")
        self.assert_local_removal(result)
        self.assert_branch_absent(self.remote)
        self.assertEqual(self.git(decoy, "rev-parse", "topic"), commit)
        self.assertEqual(
            self.git(self.main, "config", "--get-regexp", r"^(remote\.|url\.)"), config
        )

    def separate_git_directory(self, relative_path):
        """Move metadata to a new location outside the main checkout."""
        directory = self.root / relative_path
        directory.parent.mkdir(parents=True)
        self.git(self.main, "init", "--separate-git-dir=" + str(directory))
        return directory

    def test_force_uses_all_relative_push_urls(self):
        """Let Git delete each configured destination from the chosen context."""
        metadata = self.separate_git_directory("metadata/repo").parent
        commit = self.create_worktree()
        published = self.root / "published.git"
        decoys = (metadata / "remote.git", metadata / "published.git")
        for remote in (published, *decoys):
            self.git(self.root, "clone", "--bare", str(self.remote), str(remote))
        self.git(self.main, "remote", "set-url", "--push", "origin", "../remote.git")
        self.git(
            self.main,
            "remote",
            "set-url",
            "--add",
            "--push",
            "origin",
            "../published.git",
        )
        config = self.git(self.main, "config", "--get-regexp", r"^(remote\.|url\.)")
        result = self.remove_worktree("--force")
        self.assert_local_removal(result)
        for remote in (self.remote, published):
            self.assert_branch_absent(remote)
        for remote in decoys:
            self.assertEqual(self.git(remote, "rev-parse", "topic"), commit)
        self.assertEqual(
            self.git(self.main, "config", "--get-regexp", r"^(remote\.|url\.)"), config
        )

    def assert_force_preserves_relative_remotes(
        self, push_directory, relative_url, decoy
    ):
        """Delete both relative push destinations while preserving the decoy."""
        self.git(self.root, "clone", "--bare", str(self.remote), str(decoy))
        for setting in ("remote.origin.url", "remote.origin.pushurl"):
            with self.subTest(setting=setting):
                commit = self.create_worktree()
                self.git(decoy, "update-ref", "refs/heads/topic", commit)
                self.git(self.main, "config", setting, relative_url)
                self.git(push_directory, "push", "origin", "topic")
                nested = self.worktree / "nested" / "child"
                nested.mkdir(parents=True)
                result = self.remove_worktree("--force", target=nested)
                self.assert_local_removal(result)
                self.assert_branch_absent(self.remote)
                self.assertEqual(self.git(decoy, "rev-parse", "topic"), commit)
                self.git(self.main, "config", setting, str(self.remote))

    def test_force_removes_worktree_from_bare_repository(self):
        """Find a valid cleanup context when no main checkout exists."""
        bare = self.root / "bare.git"
        self.git(self.root, "clone", "--bare", str(self.remote), str(bare))
        self.main = bare
        self.create_worktree()
        result = self.remove_worktree("--force")
        self.assert_local_removal(result)
        self.assert_branch_absent(self.remote)

    def test_force_reports_native_main_worktree_refusal(self):
        """Force reaches Git's own refusal to remove the main worktree."""
        before = self.git(self.main, "rev-parse", "HEAD")
        result = self.remove_worktree("--force", target=self.main)
        self.assertEqual(result.returncode, 128, result.stderr)
        self.assertIn("is a main working tree", result.stderr)
        self.assertEqual(self.git(self.main, "rev-parse", "HEAD"), before)
        self.assertEqual(self.git(self.remote, "rev-parse", "master"), before)

    def test_force_removes_detached_worktree_without_main_upstream(self):
        """Force removes a detached checkout without requiring a pull upstream."""
        commit = self.create_worktree()
        self.git(self.worktree, "switch", "--detach")
        self.git(self.main, "config", "--remove-section", "branch.master")
        result = self.remove_worktree("--force")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.worktree.exists())
        self.assertEqual(self.git(self.main, "rev-parse", "topic"), commit)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)

    def test_force_removes_linked_master(self):
        """Force overrides the trunk protection for a linked checkout."""
        self.git(self.main, "switch", "-c", "holding")
        self.git(self.main, "worktree", "add", str(self.worktree), "master")
        self.git(self.remote, "config", "receive.denyDeleteCurrent", "ignore")
        result = self.remove_worktree("--force")
        self.assert_local_removal(result, branch="master")
        self.assert_branch_absent(self.remote, branch="master")

    def test_force_accepts_subdirectory_with_separate_git_directory(self):
        """Force resolves the containing worktree without layout restrictions."""
        self.git(self.main, "init", "--separate-git-dir=" + str(self.root / "separate"))
        self.create_worktree()
        nested = self.worktree / "nested"
        nested.mkdir()
        result = self.remove_worktree("--force", target=nested)
        self.assert_local_removal(result)

    def test_force_finishes_local_removal_when_remote_deletion_fails(self):
        """Force finishes local cleanup and still reports a remote operation failure"""
        commit = self.create_worktree()
        self.git(self.remote, "config", "receive.denyDeletes", "true")
        result = self.remove_worktree("--force")
        self.assert_local_removal(result, returncode=1)
        self.assertEqual(self.git(self.remote, "rev-parse", "topic"), commit)


if __name__ == "__main__":
    unittest.main()
