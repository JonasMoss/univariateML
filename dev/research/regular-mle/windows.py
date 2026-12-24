"""Route the fixed ledger by family and fitted coordinates, then check verdicts."""
import csv
from collections import Counter
from pathlib import Path

root = Path(__file__).resolve().parent
groups = {
    'C': 'bbinom binom bnbinom cmb cmp dgamma dlaplace dnorm dweibull geom lgser nbinom pig pois skellam yulesimon zeta',
    'L': 'bhatt emg exp foldnorm gompertz gumbel hnorm huber laplace logis norm rayleigh sgomp sn snorm triang',
    'S': 'cauchy ged hcauchy sged slash sstd st std',
    'N': 'nig',
    'T': 'beta dblpareto expweibull gamma gengamma invexp invgamma invgauss invtrgamma invweibull lgamma llogis lnorm logitnorm naka pgw power trgamma weibull',
    'A': 'ht gpd pareto',
    'B': 'genbeta kumar',
    'Q': 'gev',
}
lookup = {f: k for k, names in groups.items() for f in names.split()}
classes = dict.fromkeys('LSNQPF','original')
classes.update(dict.fromkeys('TBV','transformed'))
classes.update(A='envelope', C='countable', X='unbounded')


def route(row):
    f = row['family']
    u = set(row['free'].split('+'))
    if row['route'] == 'P':
        if 'min' not in u:
            return 'T'
        if u & {'shape','shape2','shape3'} or {'scale','shape1'} <= u:
            return 'X'
        return 'P'
    if f == 'nsbeta':
        ends = u & {'min','max'}
        if any({'min':'shape1','max':'shape2'}[e] in u for e in ends):
            return 'X'
        return 'L' if len(ends) == 2 else 'T'
    if f == 'genbeta' and 'scale' in u:
        return 'X' if 'shape2' in u else 'T'
    if f == 'fatigue':
        return 'V' if 'mu' not in u else ('X' if len(u)==3 else 'F')
    if f in ('frechet','tlambda','lst'):
        if 'mu' not in u and ('df' if f=='lst' else 'lambda') in u:
            return 'T' if f=='frechet' else 'A'
        return 'S' if f=='lst' else 'Q'
    return lookup[f]


with (root/'coverage.csv').open() as src:
    rows = list(csv.DictReader(src))
assert len(rows) == 422
out = []
for i,r in enumerate(rows,1):
    code = route(r)
    assert r['global_verdict'] == ('unbounded' if code=='X' else 'law')
    out.append([i, *[r[k] for k in ('family','held','free','point','comparison')],
                classes[code], code, r['conditions'],r['scope']])
with (root/'windows.csv').open('w') as dst:
    w = csv.writer(dst,lineterminator='\n')
    w.writerow('row family held free point comparison certificate proof conditions scope'.split())
    w.writerows(out)
for j in (6,7):
    print(Counter(x[j] for x in out))
for k in sorted(set(x[7] for x in out)):
    print(k,' '.join(sorted(set(x[1] for x in out if x[7]==k))))
