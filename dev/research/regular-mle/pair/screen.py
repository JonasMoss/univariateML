"""Written screen of the dominatedC1 hypotheses. Run with --check to detect drift."""
import csv
import io
import sys
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
with (ROOT / 'contrast/screen.csv').open() as f:
    routes = {r['regular_row']: r['route'] for r in csv.DictReader(f)}
with (ROOT / 'raw_table.csv').open() as f:
    source = list(csv.DictReader(f))
assert len(source) == 1049 and len(routes) == 422
assert Counter(r['regular_row'] for r in source if not r['group'].startswith('X')) == Counter(routes.keys())


def classify(r):
    if r['group'].startswith('X'):
        return 'Outside', r['group'], r['setting']
    route = routes[r['regular_row']]
    f = r['family']
    free = set(r['free'].split('+'))
    if route == 'Moving':
        return 'Blocked', 'Support', 'Free endpoint changes the carrier'
    if route == 'Mixed':
        guard = {'gpd': 'xi > 0 or fixed xi = 0', 'gev': 'Only fixed xi = 0',
                 'tlambda': 'lambda < 0 or fixed lambda = 0'}[f]
        if f == 'gev' and 'xi' in free:
            return 'Blocked', 'Support', 'Varying xi changes the carrier'
        return 'Partial', 'Support', guard
    if route == 'Cusp':
        if f == 'ged' and 'mean' not in free:
            return 'Written', 'Fixed knot', 'No location derivative'
        if r['point'] == '1/2<nu<=1':
            if f == 'sged' and not free.intersection({'mean','xi'}):
                return 'Partial', 'Cusp', 'Fixed symmetric skew xi = 1 suffices'
            return 'Blocked', 'Cusp', 'Moving knot lacks a log derivative on the ball'
        return 'Partial', 'Cusp', 'nu > 7/4 suffices. Also check genuinely fixed knots'
    if route == 'Join':
        if f in ('huber', 'snorm'):
            return 'Lean', 'Join', 'Full chart and coordinate restrictions'
        if f == 'sn':
            return 'Written', 'Skew normal', 'Respect the rank restriction at zero slant'
        key = {'laplace':'mu', 'dblpareto':'scale', 'triang':'c'}[f]
        if key in free:
            return 'Blocked', 'Kink', 'Moving knot lacks a log derivative on the ball'
        return 'Written', 'Fixed knot', 'The knot is held'
    if route == 'Marginal':
        if f == 'dweibull':
            return 'Written', 'Binned Weibull', 'Use direct bin probabilities'
        return 'Written', 'Marginal', 'Use conditional exponential moments'
    assert route in {'Exponential','Location','Power','Thin','Student','Counts'}
    return 'Written', route, 'Apply the envelope argument on the stated stratum'


def candidate(status, r):
    if status == 'Outside':
        return ''
    if status == 'Blocked':
        return 'No'
    if int(r['dimension']) >= 4:
        return 'Dimension'
    if r['comparison'] in ('Local only', 'Bound only', 'Within cell'):
        return r['comparison']
    assert r['comparison'] in ('Interior candidate', 'Interior and bound')
    return 'Conditional' if status == 'Partial' else 'Interior'


rows = []
for r in source:
    status, argument, guard = classify(r)
    rows.append(dict(r, envelope=status, argument_c1=argument, guard_c1=guard,
                     interior_c1=candidate(status, r)))
fields = list(rows[0])
out = io.StringIO()
writer = csv.DictWriter(out, fields, lineterminator='\n')
writer.writeheader()
writer.writerows(rows)
path = HERE / 'screen.csv'
if '--check' in sys.argv:
    assert path.read_text() == out.getvalue(), 'Regenerate pair/screen.csv'
else:
    path.write_text(out.getvalue())
for status in ['Lean','Written','Partial','Blocked','Outside']:
    a = [r for r in rows if r['envelope'] == status]
    print(status, len(a), len({r['family'] for r in a}), Counter(r['interior_c1'] for r in a))
    print(Counter(r['argument_c1'] for r in a))
both = [r for r in rows if r['envelope'] in ('Written','Lean')]
print('Combined', len(both), len({r['family'] for r in both}), Counter(r['comparison'] for r in both))
print('Dimensions', Counter(r['dimension'] for r in both))
print('Large', [(r['family'], r['regular_row']) for r in both if int(r['dimension']) > 3])
print('Interior', Counter(r['comparison'] for r in both if r['interior_c1'] == 'Interior'))

# Keep masks as the primary data. This is a navigation index, not a count of models.
regular = [r for r in rows if r['envelope'] != 'Outside']
assert len(regular) == 422 and len(both) == 309
assert sum(r['interior_c1'] == 'Interior' for r in regular) == 301
assert all(r['family'] in ('huber','snorm') for r in rows if r['envelope']=='Lean')
index = ['# Dominated C1 by family', '',
         '[Interpretation and proofs](coverage.md) · [Masks and restrictions](screen.csv)', '',
         'The last column counts eligible interior cases among the first two verdicts. '
         'An active bound, discrete selection and consistency still need separate proofs.', '',
         '| Family | Lean | Written | Partial | Blocked | Interior |',
         '|---|---:|---:|---:|---:|---:|']
for f in sorted({r['family'] for r in regular}) + ['Total']:
    group = [r for r in regular if f == 'Total' or r['family'] == f]
    counts = Counter(r['envelope'] for r in group)
    cells = [counts[k] for k in ['Lean','Written','Partial','Blocked']]
    cells.append(sum(r['interior_c1'] == 'Interior' for r in group))
    index.append('| ' + f + ' | ' + ' | '.join(map(str,cells)) + ' |')
assert len(index) == 93
report = '\n'.join(index) + '\n'
if '--check' in sys.argv:
    assert (HERE / 'families.md').read_text() == report
else:
    (HERE / 'families.md').write_text(report)
