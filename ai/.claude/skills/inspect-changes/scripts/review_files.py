"""The review files' namespace, the only place the script writes."""

import os
from pathlib import Path

NAME_PREFIX = "inspect-changes-"
# Resolved, so a symlink or `..` cannot lead a write out of the review files.
REVIEW_FILES = str(Path("/tmp").resolve() / NAME_PREFIX)


def state_file(prefix):
    """Return the name of the state file of the review at a prefix."""
    return f"{prefix}-state.md"


class Refusal(Exception):
    """A request that would break the review files' invariants."""


def confined(path):
    """Return the resolved write target, refusing one outside the review files."""
    return contained(path, Path(path).resolve())


def confined_prefix(prefix):
    """Refuse a prefix outside the review files or with an unusable parent.

    Only its directory is resolved: every file is a sibling named after the
    prefix, so whatever already sits at the prefix itself decides nothing.
    """
    path = Path(prefix)
    directory = path.parent
    # resolve() applies `..` lexically after a missing or non-directory
    # component, which the kernel cannot traverse, and raises on a symlink loop
    # before Python 3.13. os.path.isdir() is false on every OSError.
    if not os.path.isdir(directory) or not os.access(
        directory, os.R_OK | os.W_OK | os.X_OK
    ):
        raise Refusal(f"{prefix}: {directory} is not a usable directory")
    contained(prefix, directory.resolve() / path.name)


def contained(path, resolved):
    """Return a path's resolved form, refusing one outside the review files."""
    if not str(resolved).startswith(REVIEW_FILES):
        raise Refusal(f"{path} is outside /tmp/{NAME_PREFIX}*")
    return resolved
