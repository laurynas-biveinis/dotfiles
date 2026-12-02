"""Claiming an inspect-changes review's topic: its file prefix and state file."""

import itertools
import os
from pathlib import Path

from review_files import NAME_PREFIX, Refusal, remove_on_failure, state_file

# A claimed state file is never empty, so the Write tool can Read it first.
CLAIMED = "Claimed; the review basis is not written yet.\n"


def taken(name, names, shorter_files):
    """Check existing files under the topic and active reviews at its hyphen cuts."""
    return any(other.startswith(name) for other in names) or not names.isdisjoint(
        shorter_files
    )


def write_claimed_state(state):
    """Create the state file unless another reviewer already owns its name."""
    flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL
    try:
        descriptor = os.open(state, flags, 0o600)
    except FileExistsError:
        return False
    with remove_on_failure(state), os.fdopen(descriptor, "w", encoding="utf-8") as file:
        file.write(CLAIMED)
    return True


def claim(args):
    """Pick this review's topic and create its state file in one step."""
    derived = Path(args.prefix)
    if not derived.name.startswith(NAME_PREFIX):
        raise Refusal(f"{args.prefix}: the slug must be one path component")
    derived_name = derived.name.lower()
    words = derived_name.removeprefix(NAME_PREFIX).split("-")
    cuts = (NAME_PREFIX + "-".join(words[:end]) for end in range(1, len(words)))
    shorter_files = {state_file(cut) for cut in cuts}
    # `/tmp` may be case-insensitive, so names that differ only in case collide.
    names = {other.lower() for other in os.listdir(derived.parent)}
    for number in itertools.count(1):
        prefix = derived.with_name(
            derived_name if number == 1 else f"{derived_name}-{number}"
        )
        # A suffix already separates the candidate from a shorter review's files.
        check_files = shorter_files if number == 1 else ()
        if taken(prefix.name, names, check_files):
            continue
        state = Path(state_file(prefix))
        try:
            if write_claimed_state(state):
                break
        except OSError as error:
            raise Refusal(
                f"{args.prefix}: cannot create {state}: {error.strerror}"
            ) from None
    print(f"claimed {prefix}")
    return 0
