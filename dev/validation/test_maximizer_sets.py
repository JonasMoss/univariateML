"""Exact odds, coverage, and both slices of the two-rank relation."""
import unittest

from maximizer_sets import compare, member, normalize


def curve(n1, n2):
    return dict(version=1, coordinates=['N', 's', 'v'], pieces=[dict(
        kind='relation', form='two_rank_odds', driver=2, dependent=1,
        level=dict(numerator=str(n1), denominator=str(n2)),
        axes=[dict(lower=2, upper=2, closed=[True, True], integer=True),
              dict(lower='-inf', upper='inf', closed=[False, False], integer=False),
              dict(lower=-1, upper='inf', closed=[False, False], integer=False)])])


class RankOddsTests(unittest.TestCase):
    def test_curve(self):
        for n1, n2, exponent in [(2, 1, 1), (1, 2, -1)]:
            wire = curve(n1, n2)
            decoded = compare(wire, curve(2*n1, 2*n2), {})
            self.assertTrue(member((2, exponent, 0), decoded))
            self.assertFalse(member((2, exponent, 1), decoded))
            point = dict(version=1, coordinates=wire['coordinates'], pieces=[
                dict(kind='points', points=[dict(estimate=[2, exponent, 0])])])
            for hold in [{'v': 0}, {'s': exponent}]:
                compare(point, wire, hold)
            shortened = curve(n1, n2)
            shortened['pieces'][0]['axes'][2]['lower'] = 0
            with self.assertRaises(ValueError):
                compare(shortened, wire, {})

    def test_invalid(self):
        for n1, n2 in [(1, 1), (0, 1)]:
            wire = curve(n1, n2)
            with self.assertRaises(ValueError):
                normalize(wire, wire['coordinates'])
