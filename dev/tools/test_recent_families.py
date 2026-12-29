"""Mutation tests for the ten-family evidence and binding checks."""

import unittest

from recent_families import (cases, check_records, compare_bindings, dossiers, examples, read_csv, verify)


class RecentFamilyTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.meta = {m['id']: m for _, m, _ in dossiers()}
        cls.atlas = read_csv('atlas.csv')
        cls.extra = read_csv('supplement.csv')
        cls.proofs = read_csv('proofs.csv')
        cls.rows = check_records(cls.meta, cls.atlas, cls.extra, cls.proofs)

    def test_complete_and_disjoint(self):
        batch = list(cases(self.meta, self.rows))
        self.assertEqual(len(batch), 112)
        self.assertEqual(len({c['key'] for c in batch}), len(batch))
        self.assertEqual(sum(c['reason'] == 'unbounded' for c in batch), 12)
        self.assertEqual(sum(c['reason'] == 'unattained' for c in batch), 1)
        extra = list(examples(self.meta))
        self.assertEqual({c['id'] for c in extra}, {c['id'] for c in batch})
        for case in extra:
            self.assertTrue(case['held'].keys() <= set(case['names']))

    def test_stale_numbered_path(self):
        proofs = [dict(row, question='path:2') if row['family'] == 'pgw'
                  and row['question'] == 'path:1' else row for row in self.proofs]
        with self.assertRaisesRegex(ValueError, 'stale path'):
            check_records(self.meta, self.atlas, self.extra, proofs)

    def test_inconsistent_evidence(self):
        for update in [dict(evidence='2026-12-28-gh.md'), dict(fixed_truth='regular'),
                       dict(attainment='always'), dict(intrinsic_geometry='open')]:
            rows = [dict(r, **update) if (r['family'], r['held']) == ('gh', 'all free')
                    else r for r in self.extra]
            with self.subTest(update=update), self.assertRaises(ValueError):
                check_records(self.meta, self.atlas, rows, self.proofs)

    def test_estimate_contract(self):
        case = dict(key='example', id='ssqnorm', held={'mu': 1.}, names=['mu', 'sigma'],
                    x=[3., -1.], floor=-5., unique=True)
        fit = dict(kind='estimate', estimates={'mu': 1., 'sigma': 2.}, fixed=['mu'],
                   logLik=-5., density_sum=-5., unique=True, certified=True)
        verify(case, fit)
        for bad in [dict(estimates={'mu': 1.1, 'sigma': 2.}), dict(fixed=[]),
                    dict(kind='nomle'), dict(unique=False), dict(certified=None), dict(density_sum=-1.),
                    dict(logLik=-6., density_sum=-6.), dict(logLik=None)]:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                verify(case, dict(fit, **bad))

    def test_unknown_uniqueness_is_distinct_from_multiple_maxima(self):
        case = {'key': 'example'}
        fit = dict(kind='estimate', logLik=-3., certified=False, unique=None)
        for bad in [dict(unique=False), dict(unique=True), dict(certified=True)]:
            with self.subTest(bad=bad), self.assertRaisesRegex(ValueError, 'disagreement'):
                compare_bindings([case], [fit], [dict(fit, **bad)])

    def test_limit_and_nonexistence_are_distinct(self):
        sample = {c['key']: c for c in examples(self.meta)}
        result = dict(kind='limit', model='vg', estimates={'lambda': 2, 'mu': 1, 'alpha': 2, 'beta': 0},
                      logLik=sample['gh VG']['ll'], certified=True)
        verify(sample['gh VG'], result)
        for bad in [dict(kind='nomle'), dict(model='norm'), dict(certified=False), dict(estimates={'mu': 1})]:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                verify(sample['gh VG'], dict(result, **bad))
        with self.assertRaises(ValueError):
            verify(sample['sinexp rounded phases'], dict(kind='nomle', reason='unbounded'))


if __name__ == '__main__':
    unittest.main()
