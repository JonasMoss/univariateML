"""Lean citation checks for both maps and the supplementary audit (#171)."""
from pathlib import Path
import tempfile
import unittest

from existence_atlas import lean_map, modifier_lean_source, ATLAS, read_csv
from lean_sources import ROOT, check_sources, check_uniqueness, declarations


class LeanSourcesTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve()
        self.location, self.row = next((source, row) for source, row in lean_map()
                                       if row["theorem"] == "UnivariateML.Beta.jointMLE_iff")
        self.path = self.root / self.row["file"]
        self.path.parent.mkdir(parents=True)
        self.text = (ROOT / self.row["file"]).read_text()

    def check_beta(self, text):
        self.path.write_text(text)
        return check_sources([(self.location, self.row)], self.root)

    def test_move_does_not_break_reference(self):
        self.assertEqual(self.check_beta("\n\n" + self.text), [])

    def test_mapped_theorem_must_still_be_in_that_file_and_namespace(self):
        for text in ["", self.text.replace("jointMLE_iff", "replacement"),
                     self.text.replace("namespace UnivariateML.Beta", "namespace UnivariateML.Other")]:
            with self.subTest(length=len(text)):
                issues = self.check_beta(text)
                self.assertEqual(len(issues), 1)
                for detail in ("beta / all free", self.location, self.row["theorem"], self.row["file"]):
                    self.assertIn(detail, issues[0])

    def test_nested_scopes_and_comments(self):
        lines = [
            "@[expose] public section", "namespace Outer.Inner", "noncomputable section",
            "/- a /- nested -/ comment", "theorem hidden : True := trivial", "-/",
            '-- theorem hidden : True := trivial',
            'def text := "a string with /- and --"', "namespace Child",
            "@[simp] private lemma visible : True := trivial", "end Child", "end",
            "theorem kept : True := trivial", "end Outer.Inner", "end",
        ]
        self.assertEqual(declarations(lines), {"Outer.Inner.Child.visible": 9, "Outer.Inner.kept": 12})

    def test_ignored_marker_and_missing_file(self):
        self.assertTrue(check_sources([(self.location, self.row)], self.root))
        marker = dict(self.row, proof_marker="partial")
        self.assertFalse(check_sources([(self.location, marker)], self.root))

    def test_extra_uniqueness_evidence_needs_the_full_name(self):
        rows = {("beta", "all free"): {"theorem": "Beta.jointMLE_iff"}}
        self.path.write_text(self.text)
        self.assertEqual(check_uniqueness(rows, self.path.parent), [])
        self.path.write_text(self.text.replace("namespace UnivariateML.Beta", "namespace Wrong"))
        self.assertIn("UnivariateML.Beta.jointMLE_iff", check_uniqueness(rows, self.path.parent)[0])

    def test_modifier_line_is_a_hint_but_signature_is_checked(self):
        path = next((ATLAS / "modifier-lean-map.d").glob("*.csv"))
        row = next(r for r in read_csv(path) if not r["proof_marker"])
        sources = {}
        modifier_lean_source(dict(row, line="1"), sources)
        with self.assertRaisesRegex(ValueError, "statement does not match"):
            modifier_lean_source(dict(row, hypotheses_and_conclusion=": False"), sources)
        with self.assertRaisesRegex(ValueError, "missing declaration"):
            modifier_lean_source(dict(row, theorem="Wrong." + row["theorem"]), sources)


if __name__ == "__main__":
    unittest.main()
