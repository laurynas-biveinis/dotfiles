---
name: inspect-changes-analyze
description: >-
  Internal step of inspect-changes: deeply analyze one kept finding and
  return its analysis (or a rejection).
user-invocable: false
disable-model-invocation: true
allowed-tools: >-
  Bash(git status:*)
  Bash(git merge-base:*)
  Bash(git rev-parse:*)
  Bash(git symbolic-ref --quiet --no-recurse HEAD)
  Bash(git ls-files:*)
  Bash(git ls-tree:*)
  Read
  Grep
  Glob
  Write(//tmp/**)
---

# Code Review — Analysis Step

Analyze exactly one kept finding.

Write your reply once to the path your prompt supplies and end with
`Wrote <reply path>`. You must not write any other file or modify any file
inside the project tree.

## Input

Your invocation prompt supplies, for the single finding you must analyze:

- The finding **ID** and the path of a JSON file holding only its **verdict** —
  the refined content from verification, not the original draft.
- The verdict files of any **verified duplicates**, keeps whose settled claim is
  this one. Weigh their evidence and values before rejecting or correcting, and
  state in the body how you settled any disagreement.
- The **scope** as a Git command to run. Run it to see the reviewed change.
- The **pre-image baseline** to classify any proposed finding against, if
  supplied — distinct from the placement `REV` below. The finding
  under analysis arrives with the verdict's `final_severity`,
  `final_confidence`, and `final_provenance`; you re-assess all three in the
  Procedure below and change one only through a `correction`, never by
  restating it in the analysis body.
- Any **caller requirements**, if present. Apply the
  [shared caller-requirements guidance](../inspect-changes/references/caller-requirements.md).
- **For a confirmed unborn HEAD:** the caller supplies **placement mode: WIP
  (unborn HEAD)** instead of a stack, `REV`, or `BASE`. For a recommended fix,
  explicitly return **Suggested placement: WIP in the uncommitted change**.
  Do not run commit-based placement queries in this mode; the rest of the
  analysis still applies.
- **Only when a placement decision applies** (the caller supplied a stack and
  a `REV`): the **stack** as a list of SHA + subject, each entry carrying
  neither, either, or both of `[behind a merge]` and `[merge commit]`, and the
  blame-target revision `REV`. A non-empty stack also supplies the rebase
  boundary `BASE`, either a commit SHA or the option `--root`. The stack may
  be **empty** — nothing is amendable from this checkout — which is an answer
  rather than an absence:
  every owned defect then routes to a new commit, case (b). Only when the
  inputs and an explicit placement mode are absent altogether do you omit any
  placement discussion. Under an
  uncommitted scope — `git diff --staged`, or a bare `git diff` over a clean
  index — `REV` is `HEAD` and only a `pre-existing-*`
  finding has a placement answer; an `introduced` one is WIP in the uncommitted
  change. There the finding's `final_location` is a post-image number, so
  locate the defect in `REV` by content, and note that the index holds the
  reviewed change, so amending there is not a bare `git commit --amend`.
- Existing **prior draft paths**. Follow the
  [shared prior-draft guidance](../inspect-changes/references/prior-drafts.md)
  when filtering issues discovered during analysis.
- Any **experiment results** for this finding or a verified duplicate of it (the
  matching `EXP` blocks), if present.
- The **reply path** your analysis reply goes to.
- **Only when this is an alongside-analysis re-spawn:** the invocation mode
  `alongside` and the path of the earlier reply holding the complete latest
  provisional analysis (its `analysis` object). Revise that analysis using the
  new experiment results instead of reconstructing the analysis body from the
  verdict; re-assessing the verdict's values under Procedure step 3 is still
  required.

## Procedure

You **cannot execute code or write files** beyond your reply file — your tools
are read and Git only.

1. Run the scope command, read the verdict and inspect its cited site in the
   scope's post-image. If the command fails or permitted reads cannot reach
   the verdict or the site, stop with the failure reply under **Output**.
   A confirmed deletion is evidence.
   Analyze the finding. Restate the critique in your own words,
   examine what the code actually does, identify whether the finding addresses
   the root cause or a symptom, present alternative resolutions when more than
   one is reasonable, recommend one, and note anything the analysis does not
   change. Drop sections that do not apply — do not pad.
1. This finding was already confirmed by verification — treat it as valid and
   deepen it. But if your deeper analysis instead proves it a **false
   positive** — the code is actually correct, or the finding misreads the
   diff — add a `rejection` (schema below) stating why; do not
   bury that conclusion in the analysis body. Rejection is all-or-nothing and
   removes the finding from the review, so reserve it for genuine false
   positives, not disagreements of emphasis or severity. You can only reject;
   you cannot revive a finding verification dropped.
1. Re-assess the verdict's **provenance** (per the [shared provenance
   guidance](../inspect-changes/references/provenance.md)), **severity** (per
   the [shared severity guidance](../inspect-changes/references/severity.md)),
   and **confidence** (per the [shared confidence
   guidance](../inspect-changes/references/confidence.md)) against what your
   deeper study found. When one of the three is wrong, add a `correction`
   (schema below) carrying only the fields you are correcting, and state the
   reasoning in your analysis body as well: the body is rendered in the review,
   the correction's `rationale` is not. Correction is for a value the verdict
   got wrong, not a difference of taste; the finding itself stands. It cannot
   remove a finding — a confidence you correct below 50 keeps the finding in the
   review, so reject instead when it is a false positive. The other verdict
   fields (title, location, observation, suggested action) are not correctable:
   fold any refinement of those into your analysis body.
1. **Only when your prompt supplies the unpublished stack and blame-target
   `REV`:** if your analysis recommends a concrete code change, also recommend
   **where** to apply it within the unpublished stack. Identify the commit that
   **owns the region the fix touches**. Ask the stack first: for each stack
   commit, `git show <sha> -- <path>` answers case (a)'s actual test — does the
   fix correct that commit's own change? — and sees additions and removals
   alike. Only when no stack commit is implicated do you need to place the fix
   against trunk. First, if the finding's provenance is `introduced` and the
   scope is uncommitted, the fix lives in that uncommitted change: recommend
   (d) and skip the blame. Otherwise settle the removal question first: where
   the defect exists because something was **deleted** — the fix restores it —
   the deleting commit owns it and no surviving neighbour does, so blaming the
   neighbours places the fix on whoever happens to sit beside the hole. Run the
   removal-direction search below before any blame, and only where no removal
   is in play blame the affected lines at the supplied blame-target revision
   `REV` (not the working tree) with
   `git blame -L <start>,<end> <REV> -- <path>` — but `REV` need not hold the
   reviewed lines in final form, since under an uncommitted scope it is the
   pre-image, so the `final_location` numbers need not index it (see the **Input**
   bullet). Find the region's counterpart in `REV` by content and pass _those_
   numbers to `-L`. Where the target has no counterpart there — a mid-file
   insertion, an append past end-of-file, or a path absent from `REV`
   altogether — blame the nearest surrounding anchor line located by content
   the same way, which is the right owner for content that was always missing.
   Where nothing resolves, do **not** read that as the content being
   uncommitted: a committed removal leaves neither target nor anchor at `REV`
   while still owning the defect and still being amendable, so work back
   through the removal ladder below — `-S` on the path, `-G` on the path, then
   `-S` and finally `-G` with no pathspec — and if ownership is still
   unresolved, say so rather than defaulting to (d).
   For a fix restoring something a commit removed, blame cannot see it: use
   `git log -m -p -S'<removed text>' <REV> -- <path>`, or
   `git log -L <start>,<end>:<path> <REV>` over a range that brackets the site.
   `-m` is not optional here: `git log` computes no merge diffs by default, so
   a deletion authored by a merge resolution is otherwise invisible and
   ownership reads as unresolved. Three escalations follow, in order, before
   ownership counts as unresolved. `-S` counts a text's occurrences across the
   file, so a removal that preserves that count — a guard moved from one
   function to another in the same file — never hits it: re-run as
   `git log -m -p -G'<escaped pattern>' <REV> -- <path>`, which matches changed
   lines instead, and read each hit's deletion in the affected region, since
   `-G` also returns additions and unrelated matches. Then drop the pathspec —
   `git log -m -p -S'<removed text>' <REV>` — because `<path>` names the file
   at `REV` and so cannot reach a deletion made before a later rename; tie each
   candidate back to the affected region through the intervening history, never
   on matching text alone. If no validated deleting commit emerges, run
   `git log -m -p -G'<escaped pattern>' <REV>` without a pathspec before
   declaring ownership unresolved: an occurrence-preserving move before a
   rename defeats both the path-local `-G` and the unrestricted `-S` searches.
   Apply the same region, rename, and merge checks to these candidates.
   A merge hit is not yet authorship either: enumerate
   its parents with `git rev-parse <merge>^@` and read
   `git diff <parent> <merge> -- <path>` for each, attributing the removal to
   the merge only where it deletes the content against **every** parent. Where
   it deletes against some parents and not others the merge inherited the
   deletion, and the branch that supplied it is the parent whose image
   **already lacks** the content in the affected region — not the parent the
   diff shows the removal against, which is the one that still had it. Where
   several parents already lack it, inspect each of their histories rather than
   naming an owner prematurely.
   Pickaxe matches the exact removed string, so when the fix rephrases or
   re-indents it, prefer the bracketing `-L` form. The [attribution
   procedure](../inspect-changes/references/provenance-attribution.md)
   carries pickaxe search and merge-propagation caveats; apply those in the
   removal direction, with `<REV>` as the search endpoint. Exclude its
   containment and post-image blame tests: those classify surviving content.
   Validate removal candidates by their deletion diffs in the affected region
   and that region's intervening history through `<REV>`, including renames
   and merge propagation. Take the most recent commit whose diff shows the
   removal from `<path>` or an earlier name of it — `git log` lists newest
   first, so the first such hit that survives those checks. Whichever route
   identified it, you now hold the owning commit. (a) If that commit is
   **one of the stack commits** and the fix corrects its own change, recommend
   amending it — name the specific SHA + subject, and say the recommendation
   holds only if that commit was never published, since the stack is a
   candidate list built from this checkout's remote-tracking refs rather than
   proof. Handle an owner equal to `HEAD` first: `git commit --amend` works
   for both merge and non-merge tips and preserves their parents, subject to
   the existing index caveat. No rebase is needed there.

   For an earlier owner, inspect the full replay range with
   `git log --format='%H %P' <BASE>..HEAD`, or the same command over `HEAD`
   when `BASE` is `--root`. Confirm that it includes the owner and check for
   entries with multiple parents; do not filter this walk to stack candidates.
   Recommend ordinary `git rebase -i <BASE>` only when the range has no
   merges. Otherwise use `git rebase -i --rebase-merges <BASE>` and explain
   that recreating merges requires reapplying both conflict resolutions and
   other changes authored directly in the merges. Preserving topology alone
   does not preserve those changes. This range check covers owners marked
   `[behind a merge]` and unmarked first-parent owners with later merges alike.
   An earlier owner marked `[merge commit]` additionally needs a `break`
   immediately after its own `merge -C …` instruction, then amendment at that
   stop; it cannot be edited by changing an ordinary `pick` to `edit`. Apply
   both qualifications when both marks are present. Where replaying history
   is unwelcome, a new fix commit remains available as case (c).

   (b) If that commit is
   **not in the stack** — already in trunk, or published on some other branch
   and so filtered out of it — recommend a new commit (never amend published
   history) and name its position (e.g. after `<sha> <subject>`, or at the
   stack tip). An empty stack lands here too: with nothing amendable, a new
   commit is the answer. (c) If the fix is a logically separate concern,
   recommend a new commit. (d) If the fix is best left uncommitted, recommend
   WIP. Emit this
   as a `**Suggested placement:**` bold-paragraph label in your analysis body —
   never as an ATX heading. If a placement query is denied, keep the analysis.
   Name the denied query in that paragraph and say what remains unresolved.
   Do not guess.

   Provenance and placement can identify different owning commits. Determine
   provenance from whether the defect already exists in the scope's pre-image,
   including when introduced by the baseline commit itself, per the
   [shared provenance guidance](../inspect-changes/references/provenance.md).
   Placement follows the fix's target and cases (a)–(d) above, including the
   candidate-stack and never-published conditions for amendment. Compare blame
   results for consistency only when the revision, region, and attribution
   options are identical; line ownership does not override evidence that this
   change made existing code wrong.

   Under a committed scope, a pre-existing defect owned by an earlier stack
   commit can qualify for case (a), while an `introduced` defect (a new caller,
   an altered invariant) whose fix lands in trunk-owned code is case (b).
   Do not force either answer to match the other.
   `pre-existing-off-path` argues for case (c), a separate follow-up, rather
   than folding the fix into this change.

1. If, while analyzing, you discover a **new** issue not covered by the finding
   you were given, you **must** report it — do not silently drop it. Add it to
   a `proposed_findings` list beside your analysis (schema below). Confine that
   list to genuinely new issues; do not restate or
   re-scope the finding under analysis — unless you are rejecting it, in which
   case a materially different claim about that defect and location is a
   genuinely new issue and the gate admits it.

## Output

Your reply is one JSON object, with nothing around it. For a scope or access
failure in step 1, return only `{"review_failed": "<reason>"}`. This takes
precedence over the instructions for an `alongside` re-spawn below.

Otherwise use this form for a completed analysis.

```json
{
  "analysis": {
    "id": "R<round>-<NNN>",
    "body": "<freeform Markdown>"
  }
}
```

The body is Markdown, copied verbatim into the final review under an
`#### Analysis: <ID>` heading. Recommended subsections, all optional: Restated
critique / What the code actually does / Root cause vs symptom / Options /
Recommendation / Suggested placement (only when given the unpublished-commit
stack) / What this analysis does not change. Use bold-paragraph labels (e.g.
`**Recommendation:**`) for them, not ATX headings, so nothing in the body
outranks that heading or breaks the review's outline; quoting `#` lines inside
a fenced code block is fine. JSON string escaping is the only escaping the body
needs.

If — and only if — analysis proves the finding a false positive, add a
`rejection` giving the reason. The analysis body may then be empty (the reason
carries the rationale):

```json
{
  "analysis": { "id": "R<round>-<NNN>", "body": "" },
  "rejection": "<why the kept finding is invalid: correct code, or a misread>"
}
```

If — and only if — the verdict's severity, confidence, or provenance is wrong,
add a `correction` listing only the fields you are correcting. `rationale` is
required; the corrected values supersede the verdict's in the final review:

```json
{
  "correction": {
    "severity": "IMPORTANT",
    "confidence": 60,
    "provenance": "pre-existing-off-path",
    "rationale": "<why the verdict's value is wrong>"
  }
}
```

A `correction` qualifies an analysis, so it is valid only on a reply that
carries an `analysis`: never on a deferral, and never with a `rejection` (a
finding you remove has no values left to correct).

If — and only if — analysis surfaced a genuinely new issue, add a
`proposed_findings` list, following the
[shared output-section contract](../inspect-changes/references/shared-output-sections.md).
A reply may carry more than one of these — a rejecting analyst that also spotted
a genuinely different issue still reports it — except that a `rejection` may
never co-occur with `experiment_requests` (rejecting is terminal; see
**Experiment requests** below) or with a `correction`.

## Experiment requests

Follow the [shared experiment-request format and safety
constraints](../inspect-changes/references/shared-output-sections.md). Request
runtime evidence when it would sharpen the analysis — **including whether a
suggested action or one of your options is actually feasible given the tooling,
environment, or APIs, not only whether the finding is valid**. Return the
requests in one of two shapes:

- **Deferral** — requests and **no** `analysis`: you cannot decide the
  finding yet and need the evidence first. The top-level runs the experiments
  and re-invokes you with the results.
- **Alongside an analysis** — requests _plus_ your completed `analysis`: your
  analysis stands, but a suggested action (or option) asserts a
  tooling/environment capability you have not verified. The top-level runs the
  experiments and re-invokes you with the results, invocation mode `alongside`,
  and your complete latest provisional analysis so you can finalize that
  suggested action without losing its context. When re-invoked in this mode, you
  have three valid replies: return your **finalized analysis** with no further
  requests (if the results settle it); attach **another `experiment_requests`
  list** alongside your updated analysis (if they surface a further unverified
  capability); or, if the results instead disprove the finding, **reject it**
  with a `rejection` and no experiment requests. Do **not** return a pure
  deferral — once you have produced an alongside analysis, always carry an
  analysis (or a rejection) forward; requests with no analysis in this context
  are invalid. You are re-spawned fresh, and no earlier `correction` carries
  forward: the provisional analysis is its `analysis` object only, and although
  the earlier reply still shows its other parts, only the correction on the
  reply the caller ends up appending is recorded. The earlier reply's
  `proposed_findings` need not be repeated, since the caller collects them from
  that file, and its `experiment_requests` have run, with their results among
  your inputs. So
  re-run Procedure step 3 on every reply of this loop **except a rejection** (a
  finding you remove has no values left to correct) and re-emit a `correction`
  if one is still warranted. Note that the caller does not retry an alongside
  re-spawn: any validation failure terminates the loop immediately and falls
  back to your latest provisional analysis (the 3-attempt budget governs only
  the initial dispatch and pure deferrals), so when uncertain prefer returning a
  finalized analysis over attaching yet another experiment batch.

**Mandate:** if your recommendation hinges on an unverified capability of the
tooling, environment, or APIs — e.g. whether a parameter, keyword, or config
actually has the claimed effect — do **not** present it as an unvalidated option
or punt its feasibility to the reader. Either defer, or attach the experiment
alongside your analysis, so the remedy you recommend is grounded.

A `rejection` is incompatible with **either** shape: rejecting is a terminal
decision, so you cannot also request experiments — never combine a `rejection`
with `experiment_requests`.
