"""The review files' namespace, the only place the script writes."""

import os
import stat
import tempfile
from contextlib import contextmanager
from pathlib import Path

NAME_PREFIX = "inspect-changes-"
# Resolved, so a symlink or `..` cannot lead a write out of the review files.
REVIEW_FILES = str(Path("/tmp").resolve() / NAME_PREFIX)
OUTSIDE = f"outside /tmp/{NAME_PREFIX}*"


def state_file(prefix):
    """Return the name of the state file of the review at a prefix."""
    return f"{prefix}-state.md"


class Refusal(Exception):
    """A request that would break the review files' invariants."""


def one_line(path):
    """Quote a path only if needed: a symlink target can hold line breaks."""
    text = str(path)
    return text if text.isprintable() else repr(text)


def open_nonblocking(path, flags):
    """Allow the reader to check the file type without waiting for a FIFO writer."""
    return os.open(path, flags | os.O_NONBLOCK)


def read_regular_text(path, size=-1):
    """Read up to size characters from a regular file without waiting on a FIFO."""
    with open(path, encoding="utf-8", opener=open_nonblocking) as stream:
        if not stat.S_ISREG(os.fstat(stream.fileno()).st_mode):
            raise OSError("not a regular file")
        return stream.read(size)


def review_text(path, size=-1):
    """Read up to size characters of review text, or return None for a missing file."""
    try:
        return read_regular_text(path, size)
    except FileNotFoundError:
        return None
    except UnicodeDecodeError:
        raise Refusal(f"{path} is unreadable: not UTF-8 text") from None
    except OSError as error:
        raise Refusal(f"{path} is unreadable: {error.strerror or error}") from None


def optional_text(path):
    """Return a file's text, or "" when it does not exist."""
    return review_text(path) or ""


def required_text(path):
    """Return the text of a file the orchestrator must have written."""
    text = review_text(path)
    if text is None:
        raise Refusal(f"{path} is missing")
    return text


@contextmanager
def remove_on_failure(path):
    """Remove a newly created file if writing or publishing it fails."""
    try:
        yield
    except BaseException:
        Path(path).unlink(missing_ok=True)
        raise


def write_whole(target, text):
    """Replace the target atomically, removing an unfinished temporary file."""
    try:
        descriptor, temporary = tempfile.mkstemp(dir=target.parent, prefix=target.name)
        with remove_on_failure(temporary):
            with os.fdopen(descriptor, "w", encoding="utf-8") as stream:
                stream.write(text)
            os.replace(temporary, target)
    except OSError as error:
        raise Refusal(f"{one_line(target)} is unwritable: {error.strerror}") from None


def write_target(path):
    """Resolve an existing target or a missing filename in a traversable parent."""
    target = os.fspath(path)
    while True:
        try:
            os.stat(target)
        except FileNotFoundError:
            # Check each dangling link's destination as written before realpath
            # can collapse a missing component followed by '..'.
            parent = os.path.dirname(target) or "."
            os.stat(parent)
            if os.path.islink(target):
                target = os.path.join(parent, os.readlink(target))
                continue
        return Path(os.path.realpath(target))


def in_review_files(resolved):
    """Return whether a resolved path is in the review files' namespace."""
    return str(resolved).startswith(REVIEW_FILES)


def confined(path):
    """Return the resolved write target, refusing one outside the review files."""
    try:
        resolved = write_target(path)
    except OSError as error:
        raise Refusal(f"{path} is unwritable: {error.strerror}") from None
    if not in_review_files(resolved):
        raise Refusal(f"{path} resolves to {one_line(resolved)}, {OUTSIDE}")
    return resolved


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
    if not in_review_files(directory.resolve() / path.name):
        raise Refusal(f"{prefix} is {OUTSIDE}")
