"""Run with python3 dev/tools/test_atlas_supplement.py."""

import json
import unittest

from existence_atlas import check_supplement, read_csv


class SupplementTest(unittest.TestCase):
    def setUp(self):
        self.metadata = {"ferguson": {"params": [{"name": "theta"}]}}
        self.row = next(row for row in read_csv("supplement.csv") if row["family"] == "ferguson")

    def test_catalogue_partition(self):
        check_supplement(self.metadata, set(), [self.row])
        for rows in ([], [self.row, self.row], [dict(self.row, held="theta", free="")],
                     [dict(self.row, evidence="missing.md")], [dict(self.row, uniqueness="")]):
            with self.subTest(rows=rows), self.assertRaises(ValueError):
                check_supplement(self.metadata, set(), rows)
        with self.assertRaises(ValueError):
            check_supplement(self.metadata, {"ferguson"}, [self.row])

    def test_missing_family_or_parameter(self):
        for extra in ({"other": self.metadata["ferguson"]},
                      {"ferguson": {"params": [{"name": "theta"}, {"name": "extra"}]}}):
            with self.subTest(extra=extra), self.assertRaises(ValueError):
                check_supplement({**self.metadata, **extra}, set(), [self.row])

    def test_pgw_path_scopes(self):
        cases = {row["held"]: json.loads(row["limits"]) for row in read_csv("atlas.csv")
                 if row["family"] == "pgw"}
        self.assertEqual([x["name"] for x in cases["all free"]],
                         ["power-transformed Gompertz", "lower-threshold conditional Weibull",
                          "unbounded concentration"])
        for number, expected in [(1, {"all free", "shape"}), (2, {"all free", "scale"}),
                                 (3, {"all free", "exponent", "scale", "exponent+scale"})]:
            self.assertEqual({h for h, limits in cases.items() if any(x["index"] == number
                              for x in limits)}, expected)


if __name__ == "__main__":
    unittest.main()
