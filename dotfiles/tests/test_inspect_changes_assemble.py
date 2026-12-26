"""Tests for the inspect-changes script's report assembly, run as a subprocess."""

import errno
import os
import unittest
from pathlib import Path

from inspect_changes_replies_test_utils import (
    ANALYSIS_RECORD,
    BODY,
    DROP,
    FINDING,
    VERDICT,
    RepliesTestCase,
    limit_file_size,
    verdict,
    with_id,
)

RENDERED = (
    "### R1-001 — IMPORTANT — Loop skips the last element\n\n"
    "- Confidence: 80%\n- Provenance: introduced\n- Location: `src/a.py:10`\n"
    "- Observation: `range(n - 1)` never visits index `n - 1`.\n"
    "- Suggested action: Use `range(n)`.\n\n#### Analysis: R1-001\n\n" + BODY + "\n"
)


class AssembleCase(RepliesTestCase):
    """Assemble reports from review files that hold a scope, baseline and summary."""

    def setUp(self):
        super().setUp()
        self.put("summary.md", "Prose.\n")
        self.put("scope.txt", "git show abc\n")
        self.put("baseline.txt", "HEAD~ (def)\n")

    def assemble(self, *extra, status="converged"):
        """Assemble the report and return its text."""
        result = self.run_script("assemble", self.prefix, "--status", status, *extra)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout, f"wrote {self.prefix}.md\n")
        return Path(self.prefix + ".md").read_text(encoding="utf-8")


class AssembleTest(AssembleCase):
    """`assemble` renders the final report from the recorded review files."""

    def test_report_layout_with_one_analyzed_finding(self):
        """Header, severity tiers with None. placeholders, the finding, Summary."""
        self.put_records("verdicts-1.jsonl", [VERDICT])
        self.put_records("analyses.jsonl", [ANALYSIS_RECORD])
        report = self.assemble()
        self.assertTrue(
            report.startswith(
                "# Code Review: topic\n\nStatus: converged\n\nScope: git show abc\n\n"
                f"Review basis: {self.prefix}-state.md\n\nBaseline: HEAD~ (def)\n\n"
            ),
            report,
        )
        self.assertEqual(
            [line for line in report.splitlines() if line.startswith("#")],
            [
                "# Code Review: topic",
                "## Critical Issues",
                "## Important Findings",
                "### R1-001 — IMPORTANT — Loop skips the last element",
                "#### Analysis: R1-001",
                "## Suggestions",
                "## Summary",
            ],
        )
        self.assertIn(
            "## Critical Issues\n\nNone.\n\n## Important Findings\n\n", report
        )
        self.assertIn(
            RENDERED + "\n## Suggestions\n\nNone.\n\n## Summary\n\nProse.\n", report
        )

    def test_overlay_exclusion_and_ordering(self):
        """Corrections regroup, rejections vanish, off-path sorts last per tier."""
        self.put_records(
            "verdicts-1.jsonl",
            [
                verdict("R1-001", "IMPORTANT", "introduced"),
                verdict("R1-002", "SUGGESTION", "pre-existing-off-path"),
                verdict("R1-003", "IMPORTANT", "introduced"),
            ],
        )
        self.put_records(
            "verdicts-2.jsonl", [verdict("R2-001", "SUGGESTION", "introduced")]
        )
        self.put_records(
            "analyses.jsonl",
            [
                ANALYSIS_RECORD,
                {
                    "kind": "corrected",
                    "id": "R1-001",
                    "severity": "CRITICAL",
                    "confidence": 95,
                    "rationale": "Data loss.",
                },
                {"kind": "rejected", "id": "R1-003", "reason": "The caller pads `n`."},
            ],
        )
        report = self.assemble(status="incomplete")
        self.assertEqual(
            [line[:10] for line in report.splitlines() if line.startswith("#")],
            [
                "# Code Rev",
                "## Critica",
                "### R1-001",
                "#### Analy",
                "## Importa",
                "## Suggest",
                "### R2-001",
                "### R1-002",
                "## Summary",
            ],
        )
        self.assertIn(
            "### R1-001 — CRITICAL — Loop skips the last element\n\n"
            "- Confidence: 95%\n- Provenance: introduced\n",
            report,
        )

    def test_summary_appends_counts_from_the_files(self):
        """The orchestrator's prose is followed by counts the files settle."""
        self.put_records("draft-1.jsonl", [FINDING, with_id(FINDING, "R1-002")])
        self.put_records(
            "draft-2.jsonl", [with_id(FINDING, "R2-001"), with_id(FINDING, "R2-002")]
        )
        self.put_records("verdicts-1.jsonl", [VERDICT, with_id(DROP, "R1-002")])
        self.put_records(
            "verdicts-2.jsonl",
            [
                verdict("R2-001", "IMPORTANT", "pre-existing-off-path"),
                verdict("R2-002", "SUGGESTION", "introduced"),
            ],
        )
        self.put_records(
            "analyses.jsonl",
            [
                {**ANALYSIS_RECORD, "provisional": True},
                {
                    "kind": "corrected",
                    "id": "R1-001",
                    "severity": "CRITICAL",
                    "rationale": "Data loss.",
                },
                {"kind": "skipped", "id": "R2-001"},
                {"kind": "rejected", "id": "R2-002", "reason": "Wrong."},
            ],
        )
        report = self.assemble(status="incomplete")
        self.assertTrue(
            report.endswith(
                "## Summary\n\nProse.\n\nCounts: drafted 4; kept 3; dropped 1; "
                "rejected on analysis: R2-002; "
                "analyzed 2; analyses skipped: R2-001; provisional analyses: R1-001; "
                "listed per provenance: introduced 1 / pre-existing-on-path 0 / "
                "pre-existing-off-path 1; analysis corrections: "
                "R1-001: severity IMPORTANT → CRITICAL.\n"
            ),
            report,
        )

    def test_summary_lists_the_logged_limitations(self):
        """The limitations file's entries follow the prose; a blank file adds none."""
        cases = (
            ("- Drift.\n- Cap.\n", "Completion limitations:\n\n- Drift.\n- Cap.\n\n"),
            (" \n", ""),
        )
        for logged, block in cases:
            with self.subTest(logged=logged):
                self.put("limitations.md", logged)
                self.assertIn(
                    f"## Summary\n\nProse.\n\n{block}Counts: ",
                    self.assemble(status="incomplete"),
                )

    def test_summary_omits_correction_fields_restating_the_verdict(self):
        """A correction field equal to the verdict's changes nothing."""
        self.put_records("draft-1.jsonl", [FINDING])
        self.put_records("verdicts-1.jsonl", [VERDICT])
        cases = (
            ({"confidence": 60}, "R1-001: confidence 80% → 60%"),
            ({"confidence": 80}, "none"),
        )
        restated = {"kind": "corrected", "id": "R1-001", "severity": "IMPORTANT"}
        for fields, changes in cases:
            with self.subTest(fields=fields):
                correction = {**restated, **fields, "rationale": "Rare input."}
                self.put_records("analyses.jsonl", [ANALYSIS_RECORD, correction])
                self.assertIn(f"; analysis corrections: {changes}.\n", self.assemble())

    def test_converged_is_refused_while_the_files_record_a_limitation(self):
        """A logged limitation, or a skipped or provisional analysis, rules it out."""
        self.put_records("verdicts-1.jsonl", [VERDICT])
        skipped = [{"kind": "skipped", "id": "R1-001"}]
        provisional = [{**ANALYSIS_RECORD, "provisional": True}]
        report = Path(self.prefix + ".md")
        cases = (("- Drift.\n", [ANALYSIS_RECORD]), ("", skipped), ("", provisional))
        for limitations, analyses in cases:
            with self.subTest(limitations=limitations, analyses=analyses):
                self.put("limitations.md", limitations)
                self.put_records("analyses.jsonl", analyses)
                result = self.run_script(
                    "assemble", self.prefix, "--status", "converged"
                )
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertEqual(
                    result.stdout,
                    "refused: converged, but the review files record a "
                    "completion limitation\n",
                )
                self.assertFalse(report.exists())
                self.assertTrue(
                    self.assemble(status="incomplete").startswith(
                        "# Code Review: topic\n\nStatus: incomplete\n"
                    )
                )
                report.unlink()

    def test_converged_is_refused_while_a_finding_awaits_its_verdict_or_analysis(
        self,
    ):
        """A drafted finding without a verdict, or a kept one unanalyzed, is pending."""
        report = Path(self.prefix + ".md")
        cases = (
            (
                [FINDING, with_id(FINDING, "R1-002")],
                [ANALYSIS_RECORD],
                "no verdict: R1-002",
            ),
            ([FINDING], [], "no analysis record: R1-001"),
            (
                [FINDING, with_id(FINDING, "R1-002")],
                [],
                "no verdict: R1-002; no analysis record: R1-001",
            ),
        )
        self.put_records("verdicts-1.jsonl", [VERDICT])
        for drafted, analyses, pending in cases:
            with self.subTest(pending=pending):
                self.put_records("draft-1.jsonl", drafted)
                self.put_records("analyses.jsonl", analyses)
                result = self.run_script(
                    "assemble", self.prefix, "--status", "converged"
                )
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertEqual(result.stdout, f"refused: converged, but {pending}\n")
                self.assertFalse(report.exists())
                self.assemble(status="incomplete")
                report.unlink()

    def test_status_is_converged_or_incomplete(self):
        """No other status belongs in an assembled report."""
        result = self.run_script("assemble", self.prefix, "--status", "aborted")
        self.assertEqual(result.returncode, 2, result.stdout)
        self.assertFalse(Path(self.prefix + ".md").exists())

    def test_scope_and_baseline_files_are_printed_verbatim(self):
        """Header values with shell quotes reach the report unchanged."""
        scope = "git diff --staged --output-indicator-context=' ' abc"
        baseline = "o'neil's-fix (abc)"
        self.put("scope.txt", scope + "\n")
        self.put("baseline.txt", baseline + "\n")
        self.assertIn(
            f"Scope: {scope}\n\nReview basis: {self.prefix}-state.md\n\n"
            f"Baseline: {baseline}\n\n",
            self.assemble(),
        )

    def test_missing_input_file_is_refused(self):
        """The scope, baseline and summary files must exist before assembly."""
        report = Path(self.prefix + ".md")
        for suffix in ("scope.txt", "baseline.txt", "summary.md"):
            with self.subTest(suffix=suffix):
                text = self.path(suffix).read_text(encoding="utf-8")
                self.path(suffix).unlink()
                result = self.run_script(
                    "assemble", self.prefix, "--status", "incomplete"
                )
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertEqual(
                    result.stdout, f"refused: {self.path(suffix)} is missing\n"
                )
                self.assertFalse(report.exists())
                self.put(suffix, text)

    def test_unreadable_review_file_is_refused(self):
        """A directory at a required or optional input stops assembly."""
        self.put("known.md", "")
        report = Path(self.prefix + ".md")
        for suffix in (
            "analyses.jsonl",
            "scope.txt",
            "baseline.txt",
            "summary.md",
            "limitations.md",
            "known.md",
            "known-matches.md",
        ):
            with self.subTest(suffix=suffix):
                path = self.path(suffix)
                report.unlink(missing_ok=True)
                path.unlink(missing_ok=True)
                path.mkdir()
                result = self.run_script(
                    "assemble", self.prefix, "--status", "incomplete"
                )
                path.rmdir()
                self.put(suffix, "")
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertEqual(
                    result.stdout, f"refused: {path} is unreadable: Is a directory\n"
                )
                self.assertFalse(report.exists())

    def test_directory_at_report_path_is_refused(self):
        """Assembly leaves the output directory and its siblings intact."""
        self.assert_directory_write_refused(
            Path(self.prefix + ".md"), "assemble", self.prefix, "--status", "converged"
        )

    def test_partial_report_write_preserves_the_previous_report(self):
        """A failed temporary write leaves only the previous report."""
        report = Path(self.prefix + ".md")
        report.write_text("previous report", encoding="utf-8")
        before = set(self.dir.iterdir())
        result = self.run_script(
            "assemble", self.prefix, "--status", "converged", preexec_fn=limit_file_size
        )
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(
            result.stdout,
            f"refused: {report.resolve()} is unwritable: {os.strerror(errno.EFBIG)}\n",
        )
        self.assertEqual(report.read_text(encoding="utf-8"), "previous report")
        self.assertEqual(set(self.dir.iterdir()), before)

    def test_report_link_requires_a_traversable_destination_parent(self):
        """A missing component before '..' prevents publication until it exists."""
        report = Path(self.prefix + ".md")
        sibling = Path(self.write("sibling.md", "old report"))
        link_target = Path("missing") / ".." / sibling.name
        report.symlink_to(link_target)
        result = self.run_script("assemble", self.prefix, "--status", "converged")
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(
            result.stdout,
            f"refused: {report} is unwritable: {os.strerror(errno.ENOENT)}\n",
        )
        self.assertEqual(report.readlink(), link_target)
        self.assertEqual(sibling.read_text(encoding="utf-8"), "old report")
        (self.dir / "missing").mkdir()
        sibling.unlink()
        rendered = self.assemble()
        self.assertEqual(sibling.read_text(encoding="utf-8"), rendered)
        self.assertEqual(report.readlink(), link_target)

    def test_merge_shape_prints_its_fixed_note(self):
        """A merge scope's baseline caveat is a fixed sentence per shape."""
        notes = {
            "combined": "Reviewed as a combined diff, every parent listed above is a"
            " pre-image, and pre-existing means present on any of them.",
            "single-parent": "Reviewed against one parent, the Baseline above is the"
            " sole pre-image, and pre-existing means present on it.",
        }
        for shape, note in notes.items():
            with self.subTest(shape=shape):
                self.assertIn(
                    "for where a fix belongs.\n\n" + note + "\n\n## Critical Issues\n",
                    self.assemble("--merge", shape),
                )

    def test_rendered_text_keeps_the_outline(self):
        """A wrapped title stays one heading; an open fence ends with its finding."""
        wrapped = {**VERDICT, "final_title": "Loop skips\n  the last element"}
        self.put_records("verdicts-1.jsonl", [wrapped, with_id(VERDICT, "R1-002")])
        open_fence = {**ANALYSIS_RECORD, "body": BODY + "\n\n```sh\nrm -rf build"}
        self.put_records("analyses.jsonl", [open_fence])
        report = self.assemble(status="incomplete")
        self.assertIn("### R1-001 — IMPORTANT — Loop skips the last element\n", report)
        self.assertIn("```sh\nrm -rf build\n```\n\n### R1-002 — IMPORTANT", report)

    def test_body_gets_the_closer_its_open_fence_needs(self):
        """Each body tail maps to the closer appended after it, if any."""
        self.put_records("verdicts-1.jsonl", [VERDICT, with_id(VERDICT, "R1-002")])
        closers = {
            "```sh\nrm -rf build": "```",
            "```sh``` names the shell.": "",
            "```sh\nrm -rf build\n```": "",
            "````markdown\n```sh\nrm -rf build\n```\n````": "",
            "~~~sh\nrm -rf build\n```": "~~~",
            "```sh\nrm -rf build\n``` done": "```",
            "- Item:\n\n  ```sh\n  rm -rf build": "  ```",
            "- Item:\n\n  ```sh\n  rm -rf build\n\nTail.": "",
            "- ```sh\n  make\n  ```\n\nMore text.": "",
            "see\f```": "",
            "```sh\nrm -rf build\nx\f```": "```",
            "```sh\nrm -rf build\n\f```\nmore": "```",
            "```sh\nrm -rf build\n```\f\nmore": "```",
            "```sh\nrm -rf build\n\u00a0```\nmore": "```",
            "```sh\nrm -rf build\n\t```\nmore": "```",
            "```\n     ```\n```": "",
            "```markdown\n     ```bash\n     git commit\n     ```\n```": "",
            "- Item:\n\n  ```sh\n  make\n\u00a0\u00a0done": "",
            "- Item:\n\n  ```sh\n  make\n\u00a0\n  ```": "  ```",
            "- ```sh\n  make\n  ```": "",
            "1. ```sh\n   make\n   ```": "",
            "  - ```sh\n    make\n    ```": "",
            "10. ```sh\n    make\n    ```": "",
        }
        for tail, closer in closers.items():
            with self.subTest(tail=tail):
                body = BODY + "\n\n" + tail
                self.put_records("analyses.jsonl", [{**ANALYSIS_RECORD, "body": body}])
                appended = "\n" + closer if closer else ""
                report = self.assemble(status="incomplete")
                self.assertIn(tail + appended + "\n\n### R1-002", report)

    def test_body_keeps_its_first_line_indentation(self):
        """A body opening with indented code or an indented fence stays so."""
        for body in ("    $ make\n    ok", "  ```sh\n  make\n  ```"):
            with self.subTest(body=body):
                record = {**ANALYSIS_RECORD, "body": "\n" + body + "\n"}
                self.put_records("verdicts-1.jsonl", [VERDICT])
                self.put_records("analyses.jsonl", [record])
                expected = f"#### Analysis: R1-001\n\n{body}\n\n## Suggestions"
                self.assertIn(expected, self.assemble())

    def test_multi_line_fields_stay_inside_their_bullet(self):
        """A multi-line field starts below its label, indented into the item."""
        cases = {
            "a\n\n- b\n  - c\n\nd": (
                "- Observation:\n  a\n\n  - b\n    - c\n\n  d\n- Suggested action:"
            ),
            "a\n\n```sh\nrm -rf build": (
                "- Observation:\n  a\n\n  ```sh\n  rm -rf build\n"
                "- Suggested action: Use `range(n)`.\n\n## Suggestions"
            ),
            "a\r```sh": "- Observation:\n  a\n  ```sh\n- Suggested action:",
            "```diff\n- old\n+ new\n```": (
                "- Observation:\n  ```diff\n  - old\n  + new\n  ```\n- Suggested action:"
            ),
            "1. a\n2. b": "- Observation:\n  1. a\n  2. b\n- Suggested action:",
        }
        for observation, expected in cases.items():
            with self.subTest(observation=observation):
                self.put_records(
                    "verdicts-1.jsonl", [{**VERDICT, "final_observation": observation}]
                )
                self.assertIn(expected, self.assemble(status="incomplete"))


class DuplicateTest(AssembleCase):
    """Verified duplicates stay in the counts and out of the severity tiers."""

    def record(self, command, *args):
        """Record a verdict or disposition for the report."""
        result = self.run_script(command, self.prefix, *args)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_verified_duplicate_is_counted_but_listed_once(self):
        """A re-draft loses its distinct claim, leaving an already analyzed one."""
        self.put_records("draft-1.jsonl", [FINDING])
        self.put_records("verdicts-1.jsonl", [VERDICT])
        self.put_records("analyses.jsonl", [ANALYSIS_RECORD])
        bundled = with_id(FINDING, "R10-001")
        bundled["observation"] += " The loop also visits index -1."
        self.put_records("draft-10.jsonl", [bundled])
        reply = self.reply("verify.json", {"verdict": with_id(VERDICT, "R10-001")})
        self.record("verify-record", "R10-001", reply)
        self.record("analysis-duplicate", "R10-001", "R1-001")
        report = self.assemble()
        self.assertIn(RENDERED, report)
        self.assertNotIn("### R10-001", report)
        self.assertIn(
            "Counts: drafted 2; kept 2; dropped 0; duplicates: R10-001 → R1-001; "
            "rejected on analysis: none; analyzed 1; analyses skipped: none; "
            "provisional analyses: none; listed per provenance: introduced 1 / ",
            report,
        )


class KnownMatchesTest(AssembleCase):
    """`assemble` reports the known findings a review given a snapshot matched."""

    def test_snapshot_must_be_a_regular_file(self):
        """A readable device cannot stand in for the snapshot."""
        snapshot = self.path("known.md")
        snapshot.symlink_to(os.devnull)
        result = self.run_script("assemble", self.prefix, "--status", "converged")
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(
            result.stdout, f"refused: {snapshot} is unreadable: not a regular file\n"
        )
        self.assertEqual(snapshot.readlink(), Path(os.devnull))
        self.assertFalse(Path(self.prefix + ".md").exists())

    def test_fifo_snapshot_is_refused_without_blocking(self):
        """A FIFO at an input is refused at once, not waited on."""
        snapshot = self.path("known.md")
        os.mkfifo(snapshot)
        result = self.run_script(
            "assemble", self.prefix, "--status", "converged", timeout=10
        )
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(
            result.stdout, f"refused: {snapshot} is unreadable: not a regular file\n"
        )
        self.assertTrue(snapshot.is_fifo())
        self.assertFalse(Path(self.prefix + ".md").exists())

    def test_known_matches_get_a_section_and_a_count(self):
        """Each known entry matched is listed once and counted once."""
        known = "Rename get_config (`src/b.py:3`)"
        first = "Helper hides a write (`src/b.py:3`)"
        again = "Cache write in getter (`src/b.py:9`)"
        self.give_known_findings(known)
        self.put("known-matches.md", f"- {known}\n  {first}\n- {known}\n  {again}\n")
        report = self.assemble()
        self.assertIn(
            f"## Known findings matched\n\n- **Draft** — {known}\n"
            "  - Helper hides a write (`src/b.py:3`)\n\n## Summary\n",
            report,
        )
        self.assertTrue(
            report.endswith(
                "analysis corrections: none; set aside as known: none; "
                "known findings matched: 1.\n"
            ),
            report,
        )

    def test_verified_off_path_match_supersedes_a_draft_match(self):
        """A draft settled off-path needs no analyst or second listing."""
        known = "Short loop — matches known: regression (`src/a.py:6`)"
        self.put("known.md", f"- {known}\n  The last element is skipped.\n")
        self.put("known-matches.md", f"- {known}\n  Loop (`src/a.py:8`)\n")
        draft = {**FINDING, "provenance": "pre-existing-on-path", "title": "Short loop"}
        self.put_records("draft-1.jsonl", [draft])
        kept = verdict("R1-001", "IMPORTANT", "pre-existing-off-path")
        kept["final_location"] = "`src/a  b.py:10`"
        self.put_records("verdicts-1.jsonl", [kept])

        result = self.match_known(known)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout, "R1-001: matched known finding\n")
        self.assertEqual(self.records("verdicts-1.jsonl"), [kept])
        pending = self.run_script("pending-analysis", self.prefix)
        self.assertEqual(pending.returncode, 0, pending.stdout + pending.stderr)
        self.assertEqual(pending.stdout, "none\n")
        report = self.assemble()
        self.assertIn("## Important Findings\n\nNone.\n", report)
        self.assertIn(
            "## Known findings matched\n\n"
            f"- **Verified off-path** — {known}\n"
            "  - Loop skips the last element (`src/a  b.py:10`)\n\n## Summary\n",
            report,
        )
        self.assertIn(
            "drafted 1; kept 1; dropped 0; rejected on analysis: none; "
            "analyzed 0; analyses skipped: none; ",
            report,
        )
        self.assertIn("pre-existing-off-path 0; ", report)
        self.assertTrue(
            report.endswith(
                "; set aside as known: R1-001; known findings matched: 1.\n"
            ),
            report,
        )

    def test_every_keep_set_aside_as_known_is_named(self):
        """A further match to a listed entry still shows its ID in the counts."""
        known = "Short loop (`src/a.py:6`)"
        self.give_known_findings(known)
        kept = [
            verdict(finding, "IMPORTANT", "pre-existing-off-path")
            for finding in ("R1-001", "R1-002")
        ]
        self.put_records("verdicts-1.jsonl", kept)
        self.put_records(
            "analyses.jsonl",
            [{"kind": "known", "id": v["id"], "side": known} for v in kept],
        )
        report = self.assemble()
        self.assertIn(
            f"## Known findings matched\n\n- **Verified off-path** — {known}\n"
            "  - Loop skips the last element (`src/a.py:10`)\n\n## Summary\n",
            report,
        )
        self.assertTrue(
            report.endswith(
                "; set aside as known: R1-001, R1-002; known findings matched: 1.\n"
            ),
            report,
        )

    def test_draft_match_survives_a_verified_match_with_the_same_suffix(self):
        """A delimiter in either title must not merge two known entries."""
        short = "Regression (`a\u2028b.py:7`)"
        long = f"Windows (a.py:6) — matches known: {short}"
        self.put("known.md", f"- {short}\n  First claim.\n- {long}\n  Second claim.\n")
        kept = verdict("R1-001", "IMPORTANT", "pre-existing-off-path")
        self.put_records("verdicts-1.jsonl", [kept])
        result = self.match_known(long)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

        candidate = "Log — verified off-path — matches known: Windows (a.py:6)"
        self.put("known-matches.md", f"- {short}\n  {candidate}\n")
        report = self.assemble()
        self.assertIn(f"- **Verified off-path** — {long}\n", report)
        self.assertIn(f"- **Draft** — {short}\n  - {candidate}\n", report)
        self.assertTrue(report.endswith("; known findings matched: 2.\n"), report)

    def test_draft_match_without_a_candidate_keeps_its_known_side(self):
        """A known side holding the marker is not split onto a verified side."""
        short = "Regression (`b.py:7`)"
        long = f"Windows (a.py:6) — matches known: {short}"
        self.put("known.md", f"- {short}\n  First claim.\n- {long}\n  Second claim.\n")
        kept = verdict("R1-001", "IMPORTANT", "pre-existing-off-path")
        self.put_records("verdicts-1.jsonl", [kept])
        record = {"kind": "known", "id": "R1-001", "side": short}
        self.put_records("analyses.jsonl", [record])
        self.put("known-matches.md", f"- {long}\n")
        report = self.assemble()
        self.assertIn(
            f"- **Verified off-path** — {short}\n"
            "  - Loop skips the last element (`src/a.py:10`)\n"
            f"- **Draft** — {long}\n\n## Summary\n",
            report,
        )
        self.assertTrue(report.endswith("; known findings matched: 2.\n"), report)

    def test_misformatted_draft_match_lists_its_known_side(self):
        """A candidate line missing its indent cannot withhold the report."""
        known = "Rename (`b.py`)"
        self.put("known.md", f"- {known}\n  It writes.\n")
        candidate = "Helper hides a write (`src/b.py:3`)"
        for draft in (
            f"- {known}\n{candidate}\n",
            f"- {known}\n\t{candidate}\n",
            f"- {known}\n\n  {candidate}\n",
        ):
            with self.subTest(draft=draft):
                self.put("known-matches.md", draft)
                report = self.assemble()
                self.assertIn(
                    f"## Known findings matched\n\n- **Draft** — {known}\n\n## Summary\n",
                    report,
                )
                self.assertTrue(
                    report.endswith("; known findings matched: 1.\n"), report
                )

    def test_known_entries_sharing_a_title_or_location_are_distinct(self):
        """A known entry is its title and location together, not either alone."""
        lines = (
            "- Rename (`b.py`)\n  Helper hides a write (`src/b.py:3`)",
            "- Rename (`c.py`)\n  Getter writes a file (`src/b.py:3`)",
            "- Inline (`b.py`)\n  Getter skips a lock (`src/b.py:3`)",
        )
        self.give_known_findings(
            "Rename (`b.py`)", "Rename (`c.py`)", "Inline (`b.py`)"
        )
        self.put("known-matches.md", "".join(line + "\n" for line in lines))
        report = self.assemble()
        self.assertIn(
            "## Known findings matched\n\n"
            "- **Draft** — Rename (`b.py`)\n  - Helper hides a write (`src/b.py:3`)\n"
            "- **Draft** — Rename (`c.py`)\n  - Getter writes a file (`src/b.py:3`)\n"
            "- **Draft** — Inline (`b.py`)\n  - Getter skips a lock (`src/b.py:3`)\n\n",
            report,
        )
        self.assertTrue(report.endswith("; known findings matched: 3.\n"), report)

    def test_matches_are_listed_without_the_snapshot(self):
        """A lost snapshot cannot drop a verified or draft match from the report."""
        known = "Short loop (`src/a.py:6`)"
        candidate = "Loop skips the last element (`src/a.py:10`)"
        kept = verdict("R1-001", "IMPORTANT", "pre-existing-off-path")
        self.put_records("verdicts-1.jsonl", [kept])
        record = {"kind": "known", "id": "R1-001", "side": known}
        draft = f"- {known}\n  {candidate}\n"
        setups = {
            "Verified off-path": lambda: self.put_records("analyses.jsonl", [record]),
            "Draft": lambda: self.put("known-matches.md", draft),
        }
        for status, setup in setups.items():
            with self.subTest(status=status):
                for suffix in ("analyses.jsonl", "known-matches.md"):
                    self.path(suffix).unlink(missing_ok=True)
                setup()
                report = self.assemble(status="incomplete")
                self.assertIn(
                    f"## Known findings matched\n\n- **{status}** — {known}\n"
                    f"  - {candidate}\n\n## Summary\n",
                    report,
                )
                self.assertTrue(
                    report.endswith("; known findings matched: 1.\n"), report
                )

    def test_known_matches_section_says_none_without_matches(self):
        """A review given known findings says so even when none matched."""
        self.give_known_findings("Rename get_config (`src/b.py:3`)")
        report = self.assemble()
        self.assertIn("## Known findings matched\n\nNone.\n\n## Summary\n", report)
        self.assertTrue(report.endswith("; known findings matched: 0.\n"), report)


if __name__ == "__main__":
    unittest.main()
