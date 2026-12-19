"""Shared fixtures for the gitrmworktree tests."""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[2] / "git/usr/bin/gitrmworktree"


def ext_url(path):
    """Simulate a non-local remote with Git's ext transport."""
    escaped = str(path).replace("%", "%%").replace(" ", "% ")
    return f"ext::git %s {escaped}"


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
            GIT_CONFIG_COUNT="4",
            GIT_CONFIG_KEY_0="gc.auto",
            GIT_CONFIG_VALUE_0="0",
            GIT_CONFIG_KEY_1="maintenance.auto",
            GIT_CONFIG_VALUE_1="false",
            GIT_CONFIG_KEY_2="protocol.file.allow",
            GIT_CONFIG_VALUE_2="always",
            GIT_CONFIG_KEY_3="protocol.ext.allow",
            GIT_CONFIG_VALUE_3="always",
            GIT_AUTHOR_NAME="Worktree Test",
            GIT_AUTHOR_EMAIL="worktree@example.invalid",
            GIT_COMMITTER_NAME="Worktree Test",
            GIT_COMMITTER_EMAIL="worktree@example.invalid",
            GIT_TERMINAL_PROMPT="0",
            ZDOTDIR=str(self.root),
        )
        self.main = self.root / "main"
        self.remote = self.root / "remote.git"
        self.module_source = self.root / "module %source"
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

    def remove_worktree(self, *options, target=None, script=SCRIPT):
        """Invoke the public command without loading personal Zsh configuration."""
        return subprocess.run(
            [
                "/bin/zsh",
                "-df",
                str(script),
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

    def assert_rev_list_finds_nothing_unpushed(self, repo, *revisions):
        """Assert an unguarded walk of the check's or these revisions finds nothing."""
        revisions = revisions or ("--all", "--reflog")
        self.assertEqual(
            self.git(
                repo, "rev-list", "-n", "1", "HEAD", *revisions, "--not", "--remotes"
            ),
            "",
        )

    def assert_refusal(self, result, line):
        """Assert a status-2 removal refusal with line as a full stderr line."""
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn(line, result.stderr.splitlines())

    def assert_module_refusal(self, result, path="module"):
        """Assert that a submodule guard refused removal, naming the path."""
        self.assert_refusal(
            result,
            f"{path} has unpushed commits, a stash, a ref symlink or a linked worktree,"
            " or cannot be read",
        )

    def assert_remote_refusal(self, result):
        """Assert that unmerged commits on the remote blocked removal."""
        self.assert_refusal(
            result, "Remote branch origin/topic has commits not in master"
        )

    def assert_topic_preserved(self, local_tip, remote_tip):
        """Check the linked checkout and both topic refs after a refusal."""
        self.assertEqual(self.git(self.worktree, "rev-parse", "HEAD"), local_tip)
        self.assertEqual(
            self.git(self.main, "rev-parse", "refs/heads/topic"), local_tip
        )
        self.assertEqual(
            self.git(self.remote, "rev-parse", "refs/heads/topic"), remote_tip
        )

    def assert_inspection_refusal(self, result, path, kind="entry"):
        """Assert that an inspection walk refused a path it cannot trust."""
        self.assert_refusal(result, f"Cannot safely inspect submodule {kind} {path}")

    def assert_unreadable_directory_refusal(self, directory, kind="entry"):
        """Check that a walk refuses a directory it cannot list or search."""
        self.addCleanup(directory.chmod, 0o755)
        for mode in (0o111, 0o600):
            with self.subTest(mode=oct(mode)):
                directory.chmod(mode)
                result = self.remove_worktree()
                directory.chmod(0o755)
                self.assert_inspection_refusal(result, directory, kind)
                self.assertTrue(self.worktree.is_dir())

    def add_submodule(self, parent, source, name):
        """Commit a local submodule to its parent."""
        self.git(parent, "submodule", "add", ext_url(source), name)
        self.git(parent, "commit", "-am", f"Add {name}")

    def create_populated_submodule(self, name="module", nested=False, embedded=False):
        """Return a populated worktree module whose initial commit is published."""
        source = self.module_source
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
            self.git(self.worktree, "clone", ext_url(source), name)
        else:
            self.git(self.worktree, "submodule", "update", "--init", "--recursive")
        return self.worktree / name

    def create_tagged_commit(self, repo, tag, *options, root=False):
        """Create a commit reachable only through its tag."""
        tree = self.git(repo, "rev-parse", "HEAD^{tree}")
        parent = () if root else ("-p", "HEAD")
        commit = self.git(repo, "commit-tree", tree, *parent, "-m", tag)
        self.git(repo, "tag", *options, tag, commit)
        return commit

    def create_private_module_branch(self, module):
        """Leave the private commit reachable only through its branch."""
        commit = self.git(
            module, "commit-tree", "HEAD^{tree}", "-p", "HEAD", "-m", "Unpushed work"
        )
        self.git(
            module,
            "-c",
            "core.logAllRefUpdates=false",
            "branch",
            "private/work",
            commit,
        )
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
