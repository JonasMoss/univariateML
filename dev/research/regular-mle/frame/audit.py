"""Reproduce the pointwise screen and disjoint source counts. No theorem inference."""
import csv
import io
import re
import sys
from collections import Counter
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from lean_compression import ROOT, strip


def save(name, rows):
    buf = io.StringIO(newline='')
    out = csv.DictWriter(buf, fieldnames=rows[0], lineterminator='\n')
    out.writeheader()
    out.writerows(rows)
    path = HERE / name
    if '--check' in sys.argv:
        assert path.read_bytes() == buf.getvalue().encode(), name
    else:
        path.write_bytes(buf.getvalue().encode())


with (HERE.parent / 'pair/screen.csv').open() as file:
    rows = list(csv.DictReader(file))
with (HERE.parent / 'raw_table.csv').open() as file:
    raw = list(csv.DictReader(file))
assert len(raw) == len(rows) == 1049
branches = {'Interior candidate': 'interior', 'Interior and bound': 'interior branch',
            'Within cell': 'recover cell', 'Bound only': 'cone', 'Local only': 'unbounded'}
radial = dict(E='vertices', L='location and scale', P='power tails', B='bounded powers',
              J='joins and cusps', T='Student and skew', W='thin tails',
              Q='quantile tails', M='fiber norm', D='count envelope')
extra = dict(cmp='log increments', dgamma='bin integration', pig='mixing moments',
             skellam='Poisson convolution', bnbinom='mass ratios',
             nbinom='mass ratios', yulesimon='mass ratios')
report = []
for r, old in zip(rows, raw):
    assert all(r[k] == v for k, v in old.items())
    rec = dict(old)
    rec.update(c1=r['envelope'], branch='outside', radial='', vc='', rank='', cover='', fit='')
    if not r['group'].startswith('X'):
        b = branches[r['comparison']]
        vc = extra[r['family']] if r['proof'] == 'Envelope' else r['proof']
        rec.update(branch=b, radial=radial[r['original_route']], vc=vc,
                   rank='rank.md under guards', cover=r['recovery'] if b != 'unbounded' else 'local patch only',
                   fit='verify versions, measurable fit and gap' if b not in ('unbounded','cone') else 'outside global theorem')
    report.append(rec)
print(Counter(r['branch'] for r in report))
assert Counter(r['branch'] for r in report) == dict(outside=627, interior=366,
    **{'interior branch':12, 'recover cell':3, 'unbounded':32, 'cone':9})
save('settings.csv', report)
for name, sample in [('interior', [r for r in report if r['branch']=='interior']),
                     ('open', [r for r in report if r['branch'].startswith('interior')]),
                     ('with cells',[r for r in report if r['branch'] in ('interior','interior branch','recover cell')])]:
    print(name, len(sample), len(set(r['family'] for r in sample)))
    for k in ['vc','c1','cover']:
        print(k,Counter(r[k] for r in sample))
    print('C1 partial or blocked',Counter(r['family'] for r in sample if r['c1'] in ('Partial','Blocked')))

# Follow same-prefix imports only, including private imports. Split mixed files
# at reviewed declarations so changes in physical line numbers are harmless.
buckets = {
    'base': 'RegularBase Base',
    'global': 'Closure Confine ReportedConsistency Consistency ClosedChartLaw ClosedChartConfine Compact StripConfine SmallShape InverseTrace InverseGap InverseLaw Ordered',
    'local': 'Reference LocalTail LocalDerivatives LocalEnvelope ScoreRank',
    'moments': 'Expectation RegularDensity',
    'endpoint': 'Held Limit Gaussian'}
by_suffix = {s:k for k,v in buckets.items() for s in v.split()}
splits = {
    'HuberLocal': [('gradient_integrable','moments')],
    'TwoPieceNormalLocal': [('gradient_integrable','moments')],
    'BNBinomLocal': [('integral_ratio','moments'),('score_projection_constant','local'),
                     ('score_mean','moments'),('confined','global'),('mle_limit','endpoint')],
    'SkellamRegular': [('radial_pos','global'),('radial_deriv','local'),
                       ('integral_ratio','moments'),('score_projection_constant','local'),
                       ('score_mean','moments'),('mle_limit','endpoint')]}
spans = []
for family in ['Huber','TwoPieceNormal','ExpWeibull','PGW','BNBinom','Skellam']:
    end = {'ExpWeibull':'Gaussian','PGW':'Gaussian','Skellam':'Regular'}.get(family,'Held')
    todo, seen, counts = [family+end], set(), Counter()
    while todo:
        name = todo.pop()
        if name in seen:
            continue
        seen.add(name)
        lines = list(strip((ROOT/'Families'/(name+'.lean')).read_text()))
        todo.extend(re.findall(r'^(?:public )?import (?:all )?Asymptotics\.Families\.('+family+r'\w*)',
                               '\n'.join(lines),re.M))
        bucket = 'base' if name=='SkellamRegular' else ('local' if name in splits else by_suffix[name[len(family):]])
        start = 0
        for decl, nxt in splits.get(name,[]) + [(None,None)]:
            stop = next(i for i,line in enumerate(lines) if re.match(r'theorem '+decl+r'\b',line)) if decl else len(lines)
            assert stop > start
            code = sum(map(bool,lines[start:stop]))
            spans.append(dict(family=family,module=name,first=start+1,last=stop,category=bucket,code=code))
            counts[bucket] += code
            start,bucket = stop,nxt
    print(family, len(seen), *(counts[k] for k in buckets), sum(counts.values()))
print('Total',*(sum(x['code'] for x in spans if x['category']==k) for k in buckets),sum(x['code'] for x in spans))
save('sources.csv',spans)
