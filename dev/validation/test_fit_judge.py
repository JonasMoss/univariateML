"""Command-line regressions for snapshot coverage (#170)."""

import gzip
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest


JUDGE = Path(__file__).with_name("fit-judge.py")
CASE = dict(family="exp", source="class", case="empty", input_sha256="f54b1bfcb56c343e",
            held={}, mask=0, n=0, result=dict(kind="invalid", reason="invalid-input"))


class SnapshotTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.known = self.root / "known.json"
        self.known.write_text('{"known": {}}')

    def write(self, name, *rows, mode=None):
        path = self.root / name
        data = "".join(json.dumps(row) + "\n" for row in rows)
        if path.suffix == ".gz":
            path.write_bytes(gzip.compress(data.encode()))
        else:
            path.mkdir()
            (path / "exp.jsonl").write_text(f"# digest {mode or 'native'}\n" + data)
        return path

    def judge(self, *args, status=2):
        result = subprocess.run([sys.executable, JUDGE, "--known", self.known, *args],
                                text=True, capture_output=True)
        output = result.stdout + result.stderr
        self.assertEqual(result.returncode, status, output)
        self.assertNotIn("Traceback", output)
        return output

    def test_missing_or_empty_input_even_in_a_list(self):
        good = self.write("base", CASE)
        empty = self.root / "empty"
        empty.mkdir()
        for bad in [self.root / "missing", empty, self.write("no-rows"),
                    self.write("empty.jsonl.gz"), ""]:
            with self.subTest(bad=bad):
                self.judge(bad)
                self.judge(f"{good},{bad}")
                self.judge(good, bad)
        (good / "stale.jsonl").write_text("")
        self.assertIn("stale.jsonl", self.judge(good))

    def test_double_only_may_refuse_but_not_disagree(self):
        row = lambda **r: dict(CASE, case="tie3", n=3, result=r)
        native = self.write("native", row(kind="ok", reason="none", estimates={"rate": (2.0).hex()}, logLik=(-1.0).hex()))
        for rate, status in [(2.0+1e-10, 0), (2.1, 1)]:
            candidate = dict(estimates={"rate": rate.hex()}, loglik_lower=(-1.0).hex(),
                             loglik_upper=(-1.0).hex(), model="")
            double = self.write(f"double{status}", row(kind="conditioning", reason="conditioning",
                                                       estimates={}, candidates=[candidate]), mode="double")
            output = self.judge(native, double, status=status)
            self.assertEqual("mode|both" in output, bool(status), output)

    def test_duplicate_within_and_across_parts(self):
        for args in [self.write("dupe.jsonl.gz", CASE, CASE),
                     f'{self.write("base", CASE)},{self.write("more.jsonl.gz", CASE)}']:
            self.assertIn("duplicate snapshot case", self.judge(args))

    def test_bad_record(self):
        path = self.write("broken", CASE)
        (path / "exp.jsonl").write_text("# header\n{")
        self.assertIn("exp.jsonl:2", self.judge(path))

    def test_mismatched_sets_do_not_prune_or_add(self):
        native = self.write("base", CASE, dict(CASE, case="one"))
        double = self.write("dbl", CASE, dict(CASE, case="two"), mode="double")
        original = '{"known":{"mode|both|exp|class|one":{"ref":"#170"}}}'
        self.known.write_text(original)
        output = self.judge(native, double, "--prune", "--add", "#170")
        for key in ("one", "two", "missing from native", "missing from double"):
            self.assertIn(key, output)
        self.assertEqual(self.known.read_text(), original)
        self.assertIn("native 2, double 1", self.judge(native, self.write("partial.jsonl.gz", CASE)))

    def test_wrong_inputs_or_missing_hash(self):
        native = self.write("base", CASE)
        for i, changes in enumerate([dict(input_sha256=None), dict(input_sha256="other"),
                                     dict(held={"rate": 1}), dict(controls={"tol": 1e-5})]):
            with self.subTest(changes=changes):
                other = self.write(f"d{i}.jsonl.gz", dict(CASE, **changes))
                self.assertIn("input", self.judge(native, other))

    def test_wrong_precision(self):
        native = self.write("base", CASE)
        self.assertIn("expected double", self.judge(native, native))
        other = self.write("other.jsonl.gz", CASE)
        (self.root / "other.provenance.json").write_text('{"no_long_double": false}')
        self.assertIn("expected double", self.judge(native, other))
        merged = self.write("snapshot.jsonl.gz", CASE)
        (self.root / "provenance.json").write_text('{"no_long_double": false}')
        self.assertIn("expected double", self.judge(native, merged))
        (self.root / "provenance.json").write_text('{"no_long_double": "false"}')
        self.assertIn("invalid no_long_double", self.judge(native, merged))

    def test_unlabelled_file_cannot_supply_both_modes(self):
        one = self.write("one.jsonl.gz", CASE)
        alias = self.root / "alias.jsonl.gz"
        alias.hardlink_to(one)
        for other in [one, alias]:
            self.assertIn("same snapshot file", self.judge(one, other))
        route = dict(CASE, family="pois +truncate=tpois")
        a = self.write("native.jsonl.gz", route)
        b = self.write("double.jsonl.gz", route)
        self.assertIn("same snapshot file", self.judge(f"{a},{one}", f"{b},{alias}"))

    def test_single_and_combined_with_modifier(self):
        native = self.write("base", CASE)
        self.assertIn("native 1", self.judge(native, status=0))
        route = dict(CASE, family="pois +truncate=tpois")
        routes = self.write("routes.jsonl.gz", route)
        double = self.write("double.jsonl.gz", route, CASE)
        self.assertIn("native 2, double 2", self.judge(f"{native},{routes}", double, status=0))

    def test_valid_inputs_still_judge_outcomes(self):
        native = self.write("base", CASE)
        bad = self.write("double.jsonl.gz", dict(CASE, result=dict(kind="budget")))
        self.assertIn("mode|both|exp|class|empty", self.judge(native, bad, status=1))


if __name__ == "__main__":
    unittest.main()
