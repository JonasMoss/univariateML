#!/usr/bin/env python3
"""Recompute the row counts quoted in the notes and the family table in applications.md.

Inputs: coverage.csv, windows.csv and ../law-closure/slices.csv. The assignments encode
written arguments. The script checks bookkeeping, not mathematics.
Usage: python3 screens.py [--check]
"""
from collections import Counter
import csv
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
BEGIN, END = '<!-- family table: python3 screens.py -->', '<!-- end of family table -->'

GAP = {
    'Exponential': 'beta exp gamma invgauss naka norm rayleigh invexp invgamma lgamma lnorm logitnorm '
                   'hnorm pareto power binom cmb cmp dlaplace geom lgser pois zeta',
    'Location': 'cauchy gumbel logis slash hcauchy invweibull llogis weibull',
    'Power': 'betapr burr invburr invparalogis invpareto kumar lomax paralogis pareto2 gb2 genbeta '
             'nsbeta fpareto pareto3 pareto4',
    'Thin': 'expweibull gompertz invtrgamma pgw sgomp trgamma gengamma fatigue frechet',
    'Student': 'ht lst std st sstd',
    'Join': 'huber snorm laplace dblpareto triang sn',
    'Cusp': 'ged sged',
    'Counts': 'nbinom bnbinom yulesimon bbinom',
    'Marginal': 'bhatt emg nig foldnorm pig skellam dgamma dnorm dweibull',
    'Mixed': 'gev gpd tlambda',
}
GAP = {f: g for g, names in GAP.items() for f in names.split()}
EDGE = dict(fatigue='mu', frechet='mu', genbeta='scale', nsbeta='min max',
            fpareto='min', pareto3='min', pareto4='min')


def read(path):
    with (HERE / path).open(encoding='utf8', newline='') as stream:
        return list(csv.DictReader(stream))


def free(r):
    return set(r['free'].split('+'))


def gap(r):
    """Argument for the log-increment bound in envelopes.md, Section 5."""
    if set(EDGE.get(r['family'], '').split()) & free(r):
        return 'Moving'
    return GAP[r['family']]


def modulus(r):
    """Argument for the square modulus (SM)."""
    route, f = r['route'], r['family']
    if route == 'M':
        return 'fiber norm'
    if route == 'Q':
        return 'quantile tails'
    if route == 'J' and f in {'ged', 'sged'}:
        return 'moving power'
    if route == 'B' and (f == 'genbeta' and 'scale' in free(r) or f == 'nsbeta' and free(r) & {'min', 'max'}):
        return 'moving power'
    if route == 'P' and 'min' in free(r):
        return 'moving power'
    return 'Lipschitz root'


def selector(r):
    """Argument for short selectors of the raw kernel, or the smooth envelope."""
    f, c = r['family'], r['continuous_coordinates']
    if f == 'cmp':
        return 'smooth' if c == 'lambda+nu' else 'elementary'
    if f == 'dgamma':
        return 'Pfaffian' if c == 'rate' else 'smooth'
    if f == 'nbinom' and c == 'prob':
        return 'elementary'
    if f in {'nbinom', 'bnbinom', 'yulesimon', 'pig', 'skellam'}:
        return 'smooth'
    if f == 'st':
        return 'analytic'
    if f in {'nig', 'sn', 'emg', 'bhatt', 'dnorm'}:
        return 'Pfaffian'
    if f in {'cmb', 'bbinom', 'binom'}:
        return 'finite'
    return 'elementary'


def dominated(r):
    """Dominated C1 screen: Lean, Written, Partial or Blocked."""
    f, group, coords = r['family'], gap(r), free(r)
    if group == 'Moving':
        return 'Blocked'
    if group == 'Mixed':
        return 'Blocked' if f == 'gev' and 'xi' in coords else 'Partial'
    if group == 'Cusp':
        if f == 'ged' and 'mean' not in coords:
            return 'Written'
        if r['point'] == '1/2<nu<=1' and not (f == 'sged' and not coords & {'mean', 'xi'}):
            return 'Blocked'
        return 'Partial'
    if group == 'Join':
        if f in {'huber', 'snorm'}:
            return 'Lean'
        knot = dict(laplace='mu', dblpareto='scale', triang='c').get(f)
        return 'Blocked' if knot in coords else 'Written'
    return 'Written'


def recovery(r):
    if r['comparison'] == 'Within cell':
        return 'Size one'
    if r['family'] == 'bnbinom' and {'beta', 'size'} <= free(r):
        return 'Exchange'
    return 'Local only' if r['comparison'] == 'Local only' else 'Ordinary'


def expect(name, found, wanted):
    found = dict(found)
    print(name, found)
    assert found == wanted, (name, wanted)


rows = read('coverage.csv')
windows = {(w['family'], w['held'], w['free'], w['point']): w for w in read('windows.csv')}
slices = {(s['family'], s['held'], s['free']): s['chapter'] for s in read('../law-closure/slices.csv')}
assert len(rows) == len(windows) == 422 and {r['family'] for r in rows} == set(GAP)
for r in rows:
    w = windows[r['family'], r['held'], r['free'], r['point']]
    assert w['comparison'] == r['comparison'] and w['conditions'] == r['conditions']
    r.update(gap=gap(r), modulus=modulus(r), selector=selector(r), c1=dominated(r), recovery=recovery(r),
             chapter=slices[r['family'], r['held'], r['free']], window=w['proof'],
             open=r['comparison'] in ('Interior candidate', 'Interior and bound'))

expect('Comparison', Counter(r['comparison'] for r in rows),
       {'Interior candidate': 366, 'Local only': 32, 'Interior and bound': 12, 'Bound only': 9, 'Within cell': 3})
expect('Selectors', Counter(r['selector'] for r in rows),
       {'elementary': 351, 'finite': 13, 'analytic': 9, 'Pfaffian': 30, 'smooth': 19})
expect('Log gap', Counter('direct' if r['gap'] not in ('Marginal', 'Mixed', 'Moving') else r['gap'] for r in rows),
       {'direct': 318, 'Marginal': 35, 'Mixed': 13, 'Moving': 56})
expect('Square modulus, open rows', Counter(r['modulus'] for r in rows if r['open']),
       {'Lipschitz root': 282, 'fiber norm': 35, 'moving power': 48, 'quantile tails': 13})
expect('Square modulus, other rows', Counter(r['modulus'] for r in rows if not r['open']),
       {'Lipschitz root': 4, 'moving power': 40})
expect('Dominated C1', Counter(r['c1'] for r in rows), {'Lean': 14, 'Written': 295, 'Partial': 31, 'Blocked': 82})
passed = [r for r in rows if r['c1'] in ('Lean', 'Written')]
interior = [r for r in passed if r['open'] and int(r['dimension']) < 4]
print('Dominated C1 families', len({r['family'] for r in passed}), 'interior', len(interior))
assert len(interior) == 301 and len({r['family'] for r in passed}) == 79
expect('Recovery', Counter(r['recovery'] for r in rows),
       {'Ordinary': 385, 'Exchange': 2, 'Size one': 3, 'Local only': 32})
edges = [r for r in rows if r['family'] in ('genbeta', 'nsbeta') and r['modulus'] == 'moving power']
expect('Moving beta edges', Counter((r['family'], r['open']) for r in edges),
       {('genbeta', True): 4, ('genbeta', False): 4, ('nsbeta', True): 5, ('nsbeta', False): 7})

# Chapter counts of the recovery audit.
for c in sorted({r['chapter'] for r in rows}):
    print('Chapter', c, dict(Counter(r['recovery'] for r in rows if r['chapter'] == c)))


def cell(values):
    return ', '.join(dict.fromkeys(values))


table = ['| Family | Route | Rows | Open | Local only | Bound or cell | Square modulus | Selectors '
         '| Dominated $C^1$ | Consistency | Recovery | Truths beyond a strict interior point |',
         '|---|---|---:|---:|---:|---:|---|---|---:|---|---|---|']
for f in [*sorted(GAP), None]:
    part = [r for r in rows if f in (None, r['family'])]
    c = Counter(r['comparison'] for r in part)
    numbers = [len(part), sum(r['open'] for r in part), c['Local only'], c['Bound only'] + c['Within cell']]
    ok = sum(r['c1'] in ('Lean', 'Written') for r in part)
    if f:
        words = [cell(r['modulus'] for r in part), cell(r['selector'] for r in part), str(ok),
                 cell(r['window'] for r in part),
                 f'[{Path(part[0]["chapter"]).stem}](../law-closure/{Path(part[0]["chapter"]).name})',
                 ' '.join(sorted({r['conditions'] for r in part if not r['conditions'].startswith('Strict interior')}))]
        assert len({r['chapter'] for r in part}) == 1
    else:
        words = ['', '', str(ok), '', '', '']
    table.append('| ' + ' | '.join([f or '**Total**', cell(r['route'] for r in part) if f else '',
                                    *map(str, numbers), *words]) + ' |')
target = HERE / 'applications.md'
text = target.read_text(encoding='utf8')
head, rest = text.split(BEGIN)
new = head + BEGIN + '\n' + '\n'.join(table) + '\n' + END + rest.split(END)[1]
if '--check' in sys.argv:
    assert new == text, 'Run python3 screens.py'
else:
    target.write_text(new, encoding='utf8')
