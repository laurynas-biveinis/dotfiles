# Repository state

These checks detect changes at review boundaries; they do not lock the
repository or prove that it stayed unchanged between observations. A change
made and undone entirely between checks can escape detection. Guard the
whole checkout because supporting reads and placement can depend on paths and
refs outside the selected diff, except for the revision-only exception under
**Check boundaries**. State these limits in the report, and name the paths
that exception's notes record, condensed to directories when there are many,
and each of its observations that failed.

## Capture the basis

Before Scope's first read, run `mktemp -d /tmp/inspect-basis.XXXXXX` once
for this review. Keep any capture script in the directory it prints.
Record the repository root, scope working directory, and resolved Git
directory. Redirect stdout from each observation below and each scope probe
directly to a separate file in the new directory as the command runs.
Record each command and exit status, and retain stderr on failures. Write
each Read/Glob observation to its own file there too: `absent` for a missing
path, otherwise the content without Read's line-number prefixes.
Run root-wide observations from the repository root, without scope filters:

- `git rev-parse --verify --quiet HEAD`, plus
  `git symbolic-ref --quiet --no-recurse HEAD`. Capture the symbolic target
  on exit 0; exit 1 means detached only if HEAD resolution succeeds. Other
  statuses stop the review. This distinguishes branch switches under both
  files and reftable storage, whose physical HEAD file can be a fixed marker.
  Record an unborn HEAD explicitly only when a symbolic HEAD names a missing
  branch ref; other revision-resolution failures stop the review.
- `git rev-parse --symbolic-full-name --all` and `git rev-parse --all`:
  ref names and their object IDs. These guard local and remote-tracking
  refs used by scope selection and the unpublished stack.
- Presence and complete content of the files at
  `git rev-parse --git-path shallow` and `git rev-parse --git-path info/grafts`.
  Resolve these paths as for `MERGE_HEAD` below; record absence explicitly
  and stop on read errors. Both files can change ancestry and blame without
  changing HEAD or refs.
- For each existing `main`/`master` branch, its upstream's symbolic name
  (`git rev-parse --symbolic-full-name <trunk>@{upstream}`) and full SHA
  (`git rev-parse --verify --quiet <trunk>@{upstream}`). Record no upstream
  explicitly when none is configured; do not turn other errors into absence.
- `git ls-files --stage`: the full index, including paths, modes, stages,
  and blob IDs. A scope patch alone does not identify an index baseline.
- `git ls-files --cached -v -z`: index flags for every tracked path. A
  lowercase status denotes `assume-unchanged`; `S` or `s` denotes
  `skip-worktree`. These flags can hide persistent edits from both diff and
  status. If either is present before dispatch, take the pre-dispatch stop
  below, naming the paths and flags that prevent reliable capture. Do not
  clear the flags during review. Later flag changes use the normal drift stop,
  except under the revision-only exception under **Check boundaries**.
- `git diff --patch --binary --full-index`, with
  `--no-color --no-ext-diff --no-textconv --no-relative`,
  `--submodule=short --ignore-submodules=none`, and a final `--`:
  all tracked working-tree changes relative to the index. Keep the binary
  patches: a `--raw` working-tree post-image can have an all-zero object ID.
- `git status --porcelain -uall`, plus the presence and content of the file
  at `git rev-parse --git-path MERGE_HEAD`. Resolve Git paths against the
  working directory; use Read/Glob as Scope does. This guards exclusions
  and a merge starting without changing the index.

Enumerate stage-0 gitlinks (index mode `160000`) in each captured repository.
Record each path, gitlink object ID, and whether it has its own checked-out
Git repository. For every populated submodule, record its root and Git
directory and recursively capture the same observations from that root.
Record an unpopulated path explicitly; do not initialize it. A Git command
run in an empty submodule directory can find the parent repository, so that
alone does not establish a populated submodule. The parent's dirty marker
cannot distinguish successive edits inside an already-dirty submodule.

After Scope succeeds, derive a fresh slug and `claim` it as the entrypoint
says. Read the state file `claim` created, then Write the state over its
placeholder. Record the capture directory's absolute path and link to the
original observation files and selected probe output there. Record:

- The original scope request (or default precedence), merge intent,
  verbatim caller requirements, and the known-findings source and snapshot
  paths, if any,
  so selection can be repeated on resume.
- The normalized selected command, its retained exit status and complete
  stdout, resolved revision operands, and the derived pre-image baseline.
- The observation commands, working directories, statuses, and saved-output
  paths. Preserve empty output and distinguish it from a missing capture.
- Dispatch and acceptance checkpoints as they occur, each dispatch with its
  reply path; draft-file existence alone cannot show whether the first dispatch
  happened.
- Phase 3's placement mode when computed: committed, WIP (unborn HEAD), or
  omitted. For committed placement, also record trunk, stack query and
  marked stack, pinned `REV`, and `BASE` if present. WIP has no such commit
  context.

The initial observations and selected probe are immutable. At each later
boundary check, save each observation the same way, in fresh files under
the claimed prefix. Save every other command output the basis or a check
keeps, the scope command's stdout included, the same way; never rebuild it
from truncated tool output. Append the check and its output paths to the
state file.
No project writes or object creation (`git write-tree`, `git hash-object -w`)
are needed.

Compare saved outputs using
`git diff --no-index --quiet --no-ext-diff --no-textconv -- <saved> <fresh>`:
exit 0 means equal, 1 means different, and any other status is a failed check.
This compares scratch evidence only; `--no-index` remains invalid as a review
scope. Never infer equality from a summary or a truncated read.

## Check boundaries

At each boundary required by the entrypoint, re-run every guard observation
and the selected normalized scope command in their recorded directories.
Re-enumerate submodules recursively and compare their membership, populated
state, roots, Git directories, and observations too; a change to any of these
is drift even when the parent's dirty marker is unchanged.
Compare statuses and complete output with the basis, including HEAD and the
retained scope stdout. Re-run the guards after the scope command as well, so
a change during the probe cannot silently pair two different states.
Expected absence sentinels must still hold; unexpected failure is not equality.
Before the first dispatch this also validates that Scope and its baseline
were derived against the initial observations.

**Revision-only exception.** When the scope is revision-only (neither side is
the working tree or the index, as in `git show <commit>`, a range, or a merge's
`git diff <merge>^<n> <merge>`), the working tree cannot change the commits
under review, though attribute and config files in it can change Git's output
for them. The retained scope stdout guards the scope's own output; other reads
go unguarded, whether of working-tree paths, this skill set's included when the
checkout holds it, or of commits through attribute- or config-sensitive commands
such as `git grep <pattern> <rev>`. Then these are note-only: the working-tree
patch, status and index-flag observations other than `MERGE_HEAD`, in the
checkout and in every submodule; and, for a submodule whose gitlink the scope
does not change, its populated state, root, Git directory, observations, and the
membership of its own submodules. Still re-run them; record any difference from
the basis, or any failure, in the state file as a note, not drift, and continue.
The checkout's index entries and `MERGE_HEAD` stay guarded: the attribution
blame's `--contents` image takes its tree from the index and its extra parents
from `MERGE_HEAD`. Index flags present before the first dispatch still take the
pre-dispatch stop, since they could hide edits from a default-precedence
`git diff` probe run here or by the caller; record flags first seen after it as
notes. A choice default precedence has made stands for that review: changes
after it that this exception makes note-only do not revisit it, before the
first dispatch or on a resume that continues the review.

On drift or a failed check, stop dispatching and accepting replies. Do not
consume pending results as verdicts, proposals, rejections, or fallback
analyses; preserve them separately as unaccepted evidence. This stop takes
precedence over retry exhaustion and every normal continuation path.

- Before any dispatch: return `Status: not-run`, `Report: none`, naming
  the changed components or failed command in `Reason`. Retain any basis
  files already written. An earlier Scope stop leaves the capture directory
  in place and writes no `/tmp/inspect-changes-*` file.
- After dispatch began: append the changed components or failed command and
  the last accepted checkpoint to `limitations.md`. Assemble an `incomplete`
  report from evidence accepted before detection, retaining the original
  scope and baseline. List pending/unverified work in Summary; absent
  verdicts or drafts mean unfinished work, never no findings. Do not run
  more checks or sub-steps as part of this stop's assembly. If detected at
  the final return check, issue the incomplete report instead of returning
  the assembled converged result.

Once stopped, this topic cannot become converged even if the repository
returns to its former state. A new review uses a fresh topic and no prior
finding corpus as input; caller inputs, known findings included, carry over.
Remote-tracking refs describe only local knowledge of publication; these checks
do not fetch or detect a push from another clone until a local ref changes, and
preserve Phase 3's publication caveat.

## Resume

A resume is any continuation that reconstructs a review from its scratch
files after an interruption or loss of in-memory orchestration state. Before
using its drafts, verdicts, analyses, or cached placement, read its state and
limitations files. Re-run Scope from the saved original request, including
precedence, conflict/merge guards, exclusions, and baseline derivation, with
fresh guard observations. Do not merely re-run the old selected command.
When default precedence selected a revision-only scope, keep that saved
selection instead of re-running precedence: the choice stands, as
**Check boundaries** says.

Continue under the existing topic only if the newly selected normalized
command, resolved operands, baseline, requirements, and all observations
other than note-only ones match the saved basis and no drift stop was
recorded. If placement was previously computed, recompute Phase 3's context
and compare it too before reusing any analysis. Append the successful resume
checkpoint, then recover the round and pending work by the entrypoint's
normal rules. Existing completion limitations still preclude convergence.

If the basis differs other than in note-only observations, is missing (a
recorded known-findings snapshot included), or records a drift stop, preserve
the old files for audit and start a fresh review from that original request
under a new topic, with no old finding corpus or cached context. Explain what
changed.
Do not end the resumed request as incomplete merely because the old basis
changed. If fresh Scope instead stops (including an empty explicit staged
scope after a commit), return its `not-run` result; never fall through to
re-draft convergence or silently substitute a different explicit scope.
