"""Tests for the inspect-changes script's analysis-duplicate command."""

import unittest

from inspect_changes_replies_test_utils import (
    ANALYSIS_RECORD,
    DROP,
    VERDICT,
    RepliesTestCase,
    verdict,
    with_id,
)


class AnalysisDuplicateTest(RepliesTestCase):
    """`analysis-duplicate` sets aside a keep that repeats another claim."""

    def test_only_the_survivor_needs_analysis(self):
        """A later verdict can arrive first and have different severity."""
        later = verdict("R1-010", "SUGGESTION", "introduced")
        self.put_records("verdicts-1.jsonl", [later, VERDICT])
        result = self.run_script("analysis-duplicate", self.prefix, "R1-010", "R1-001")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout, "R1-010: duplicate of R1-001\n")
        expected = {"kind": "duplicate", "id": "R1-010", "of": "R1-001"}
        self.assertEqual(self.records("analyses.jsonl"), [expected])
        pending = self.run_script("pending-analysis", self.prefix)
        self.assertEqual(pending.stdout, f"R1-001 {self.prefix}-verdict-R1-001.json\n")
        again = self.run_script("analysis-skip", self.prefix, "R1-010")
        self.assertEqual(again.returncode, 2, again.stdout + again.stderr)
        self.assertEqual(again.stdout, "refused: R1-010 is already a duplicate\n")

    def test_padding_breaks_numeric_ties(self):
        """Drafts can use distinct IDs with the same numeric suffix."""
        self.put_records("verdicts-1.jsonl", [VERDICT, with_id(VERDICT, "R1-1")])
        result = self.run_script("analysis-duplicate", self.prefix, "R1-1", "R1-001")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout, "R1-1: duplicate of R1-001\n")

    def test_duplicate_requires_a_higher_ranked_live_keep(self):
        """A missing, dropped, excluded or later finding cannot replace this one."""
        # Known matches are always off-path, so only an off-path finding can
        # show that they are excluded rather than outranked.
        off_path = "pre-existing-off-path"
        self.put_records(
            "verdicts-1.jsonl",
            [
                VERDICT,
                with_id(DROP, "R1-002"),
                with_id(VERDICT, "R1-003"),
                with_id(VERDICT, "R1-004"),
                verdict("R1-005", "IMPORTANT", off_path),
            ],
        )
        self.put_records("verdicts-2.jsonl", [verdict("R2-001", "IMPORTANT", off_path)])
        self.put_records(
            "verdicts-10.jsonl", [verdict("R10-001", "IMPORTANT", off_path)]
        )
        records = [
            {"kind": "rejected", "id": "R1-003", "reason": "Wrong."},
            {"kind": "duplicate", "id": "R1-004", "of": "R1-001"},
            {"kind": "known", "id": "R1-005", "side": "Loop (a.py)"},
        ]
        excluded = ("R1-002", "R1-003", "R1-004", "R1-005")
        for survivor in (*excluded, "R1", "R1-009", "R2-001", "R10-001"):
            with self.subTest(survivor=survivor):
                self.put_records("analyses.jsonl", records)
                result = self.run_script(
                    "analysis-duplicate", self.prefix, "R2-001", survivor
                )
                self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
                self.assertEqual(
                    result.stdout,
                    f"refused: {survivor} is not a higher-ranked live keep\n",
                )
                self.assertEqual(self.records("analyses.jsonl"), records)

    def test_only_a_pending_keep_can_be_a_duplicate(self):
        """A valid survivor does not excuse a settled or unkept finding."""
        kept = verdict("R1-002", "IMPORTANT", "pre-existing-off-path")
        cases = (
            ([kept], [ANALYSIS_RECORD], "is already analyzed"),
            ([kept], [{"kind": "skipped"}], "is already analyzed"),
            ([kept], [{"kind": "rejected", "reason": "Wrong."}], "is already analyzed"),
            ([kept], [{"kind": "known", "side": "Loop (a.py)"}], "is already matched"),
            ([kept], [{"kind": "duplicate", "of": "R1-001"}], "is already a duplicate"),
            ([with_id(DROP, "R1-002")], [], "has no kept verdict"),
            ([], [], "has no kept verdict"),
        )
        for verdicts, settled, reason in cases:
            with self.subTest(verdicts=verdicts, settled=settled):
                self.put_records("verdicts-1.jsonl", [VERDICT, *verdicts])
                records = [with_id(record, "R1-002") for record in settled]
                self.put_records("analyses.jsonl", records)
                result = self.run_script(
                    "analysis-duplicate", self.prefix, "R1-002", "R1-001"
                )
                self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
                self.assertEqual(result.stdout, f"refused: R1-002 {reason}\n")
                self.assertEqual(self.records("analyses.jsonl"), records)

    def test_provenance_outranks_id_order(self):
        """An off-path survivor would have the caller file a defect it must fix."""
        on_path = ("introduced", "pre-existing-on-path")
        off_path = "pre-existing-off-path"
        cases = []
        for fixed in on_path:
            cases += [
                ("R1-001", off_path, "R1-002", fixed, None, True),
                ("R1-001", off_path, "R1-002", fixed, off_path, False),
                ("R1-002", fixed, "R1-001", off_path, None, False),
                ("R1-002", fixed, "R1-001", "introduced", off_path, False),
                ("R1-002", fixed, "R1-001", off_path, "introduced", True),
            ]
        cases.append(("R1-002", off_path, "R1-001", off_path, None, True))
        for finding, provenance, survivor, verified, correction, accepted in cases:
            with self.subTest(finding=provenance, survivor=(verified, correction)):
                self.put_records(
                    "verdicts-1.jsonl",
                    [
                        verdict(finding, "IMPORTANT", provenance),
                        verdict(survivor, "IMPORTANT", verified),
                    ],
                )
                records = []
                if correction:
                    corrected = {"kind": "corrected", "provenance": correction}
                    records = [
                        with_id(ANALYSIS_RECORD, survivor),
                        with_id(corrected, survivor),
                    ]
                self.put_records("analyses.jsonl", records)
                result = self.run_script(
                    "analysis-duplicate", self.prefix, finding, survivor
                )
                link = {"kind": "duplicate", "id": finding, "of": survivor}
                self.assertEqual(
                    (result.returncode, self.records("analyses.jsonl")),
                    (0, [*records, link]) if accepted else (2, records),
                    result.stdout + result.stderr,
                )


if __name__ == "__main__":
    unittest.main()
