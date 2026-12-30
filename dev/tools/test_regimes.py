"""Regression tests for the base regime table (#172)."""
from collections import Counter
from copy import deepcopy
from itertools import combinations
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import regimes


class RegimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.data = regimes.inputs()
        cls.rows = regimes.collect(*cls.data)
        cls.by_key = {(r['family'], r['held']): r for r in cls.rows}

    def test_every_hold_set_once(self):
        expected = set()
        for family, meta in self.data[0].items():
            names = sorted(p['name'] for p in meta['params'])
            for n in range(len(names) + 1):
                for held in combinations(names, n):
                    key = family, '+'.join(held) or 'all free'
                    expected.add(key)
                    self.assertEqual(self.by_key[key]['free'], '+'.join(sorted(set(names) - set(held))))
        self.assertEqual(expected, self.by_key.keys())
        self.assertEqual(len(expected), len(self.rows))

    def test_proof_and_support_are_independent(self):
        fatigue = self.by_key['fatigue', 'alpha']
        self.assertEqual(fatigue['uniqueness_rule_in_lean'], 'yes')
        self.assertEqual(fatigue['package'], 'not-implemented')
        self.assertEqual(fatigue['family_certified'], '')
        self.assertEqual(self.by_key['fatigue', 'all free']['package'], 'no-mle')
        self.assertEqual(self.by_key['dgamma', 'all free']['uniqueness_rule_in_lean'], 'part')
        self.assertEqual(self.by_key['ferguson', 'all free']['source'], 'supplement')
        self.assertFalse(self.by_key['ferguson', 'all free']['uniqueness_rule_in_lean'])

    def test_free_endpoint_exceptions(self):
        # The two binding sweeps read the dossiers. Detect a lost declaration
        # even if the capability table was regenerated without it (#173).
        counts = Counter()
        for row in self.rows:
            family = row['family']
            free = set(row['free'].split('+'))
            if family == 'fatigue' and 'mu' in free:
                unbounded = {'alpha', 'beta'} <= free
            elif family == 'genbeta' and 'scale' in free:
                unbounded = 'shape2' in free
            elif family == 'fpareto' and 'min' in free and (
                    {'shape2', 'shape3'} & free or {'shape1', 'scale'} <= free):
                unbounded = True
            elif family == 'pareto2' and row['held'] == 'all free':
                unbounded = True
            elif family == 'pareto3' and {'min', 'shape'} <= free:
                unbounded = True
            else:
                continue
            expected = 'no-mle' if unbounded else 'not-implemented'
            self.assertEqual(row['package'], expected, (family, row['held']))
            counts[expected] += 1
        self.assertEqual(counts, {'no-mle': 21, 'not-implemented': 7})

    def test_restrictions_and_omissions(self):
        joint = self.by_key['bbinom', 'all free']
        self.assertEqual((joint['uniqueness'], joint['package']), ('open', 'implemented'))
        self.assertEqual(joint['family_certified'], 'partial')
        self.assertIn('zero', joint['restriction'])
        self.assertIn('n = 2', self.by_key['st', 'all free']['restriction'])
        held = self.by_key['bbinom', 'alpha+beta']
        self.assertEqual((held['source'], held['uniqueness'], held['restriction']), ('ungraded', '', ''))
        fixed = self.by_key['bbinom', 'alpha+beta+size']
        self.assertEqual((fixed['package'], fixed['family_certified']), ('evaluation', ''))

    def test_staged_with_or_without_a_review(self):
        # Exercise the staged case without assuming any current family stays staged.
        metadata, atlas, audit, supplement, caps = deepcopy(self.data)
        metadata['fkml']['stage'] = 'dpqr'
        metadata['fkml'].pop('fit')
        caps = [c for c in caps if c['family'] != 'fkml']
        metadata['pending'] = {'stage': 'dpqr', 'params': [{'name': 'x'}]}
        rows = regimes.collect(metadata, atlas, audit, supplement, caps)
        for row in rows:
            if row['family'] in ('pending', 'fkml'):
                self.assertEqual((row['package'], row['family_certified']), ('probability only', ''))
        pending = [r for r in rows if r['family'] == 'pending']
        self.assertEqual(len(pending), 2)
        self.assertTrue(all(r['source'] == 'ungraded' for r in pending))

    def test_missing_duplicate_or_inconsistent_capabilities(self):
        for change in ('missing', 'duplicate', 'status', 'certified', 'held'):
            data = deepcopy(self.data)
            base = data[-1]
            if change == 'missing':
                base.pop()
            elif change == 'duplicate':
                base.append(dict(base[0]))
            else:
                base[0][change] = 'wrong'
            with self.subTest(change=change), self.assertRaisesRegex(ValueError, 'capabilities'):
                regimes.collect(*data)

    def test_no_inference_from_goldens(self):
        data = deepcopy(self.data)
        for cap in data[-1]:
            cap['golden_coverage'] = ''
        self.assertEqual(regimes.collect(*data), self.rows)

    def test_inconsistent_math_and_conditions(self):
        for i in (1, 2, 3):
            data = deepcopy(self.data)
            data[i].pop()
            with self.subTest(source=i), self.assertRaises(ValueError):
                regimes.collect(*data)
        data = deepcopy(self.data)
        data[1][0]['free'] = 'bogus'
        with self.assertRaisesRegex(ValueError, 'free parameters'):
            regimes.collect(*data)
        data = deepcopy(self.data)
        data[0]['bbinom']['fit']['sample_restrictions'][0]['held'] = ['bogus']
        with self.assertRaisesRegex(ValueError, 'sample restriction'):
            regimes.collect(*data)

    def test_stale_page_fails_without_rewriting(self):
        with tempfile.TemporaryDirectory() as tmp, patch.object(regimes, 'inputs', return_value=self.data):
            page = Path(tmp) / 'REGIMES.md'
            page.write_text('stale')
            with patch.object(regimes, 'PAGE', page), patch.object(sys, 'argv', ['regimes', '--check']):
                with self.assertRaisesRegex(SystemExit, 'out of date'):
                    regimes.main()
                self.assertEqual(page.read_text(), 'stale')


if __name__ == '__main__':
    unittest.main()
