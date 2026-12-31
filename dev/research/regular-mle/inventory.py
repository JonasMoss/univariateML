"""Regenerate the regular chart ledger from both pointwise inventories."""
from pathlib import Path
from collections import Counter
import csv
import io
import sys

here = Path(__file__).resolve().parent
source = here.parent / 'asymptotics-coverage'
dossiers = here.parents[2] / 'univariateML-cpp/include/cppunivariate/distributions'

# These assignments and guards are mathematical annotations. Counts are computed.
routes = {
    'E': 'beta gamma exp norm invgauss naka rayleigh invgamma invexp lgamma lnorm logitnorm hnorm pareto power binom geom pois lgser zeta cmp dlaplace cmb',
    'L': 'cauchy logis gumbel slash laplace weibull invweibull llogis hcauchy',
    'P': 'betapr burr invburr invparalogis paralogis invpareto lomax pareto2 gb2 fpareto pareto3 pareto4',
    'B': 'nsbeta genbeta kumar',
    'J': 'ged sged dblpareto triang huber snorm sstd',
    'T': 'std lst ht st sn',
    'W': 'expweibull pgw gompertz sgomp trgamma invtrgamma gengamma frechet fatigue',
    'Q': 'gev gpd tlambda',
    'M': 'emg bhatt nig foldnorm pig skellam dgamma dnorm dweibull',
    'D': 'bbinom nbinom bnbinom yulesimon',
}
names = dict(E='Exponential', L='Location and scale', P='Power tails',
             B='Bounded edges', J='Joins and cusps', T='Student and skew',
             W='Positive shapes and thin tails', Q='Quantiles', M='Marginalization',
             D='Other counts')
by_family = {f: k for k, fs in routes.items() for f in fs.split()}
assert len(by_family) == sum(len(fs.split()) for fs in routes.values()) == 84
methods = dict(E='Exponential box', M='Marginal gradient', D='Smooth envelope', T='Smooth envelope')
guards = {
    'sn': 'At zero slant do not fit location and slant together in the regular chart.',
    'foldnorm': 'Nonzero location for its free derivative.',
    'gpd': 'Threshold held, xi > -1/2.',
    'gev': 'xi > -1/2. Keep any fitted upper bound.',
    'tlambda': 'lambda < 1/2. Keep any fitted lower bound.',
    'cmb': 'At size one fit probability only within cell. Otherwise size >= 2.',
    'bbinom': 'At size one fit one shape only within cell. Otherwise size >= 2.',
    'bnbinom': 'Use identified labeling. If size and beta both free, exclude equality for inverse information.',
    'binom': 'Fixed positive integer size.',
    'nig': 'alpha > abs(beta), delta > 0.',
    'sstd': 'nu > 2 in mean and SD coordinates.',
    'std': 'nu > 2 in mean and SD coordinates.',
    'triang': 'Fixed endpoints, mode strictly inside.',
    'huber': 'Join finite and positive.',
    'bhatt': 'Positive smoothing SD and positive half-width.',
    'cmp': 'Positive dispersion and intensity.',
    'pgw': 'Mathematical family, no fitter claim.',
}

def read(name):
    with (source / name).open(encoding='utf-8', newline='') as stream:
        return list(csv.DictReader(stream))

def key(r):
    return r['family'], r.get('held', r.get('regime')), r['point']

def chart(f, x):
    free = set(x['free'].split('+'))
    if f in ('ged','sged'):
        return 'nu > 1/2 in ambient moving-knot model. Preserve the fit restriction when nu is free.'
    if f == 'nsbeta':
        return 'Require shape > 2 at each moving endpoint only. Other shapes positive.'
    if f == 'genbeta':
        return 'Free scale requires shape2 > 2. Exclude shape2 = 1 for inverse information if shape1 and shape3 both free.'
    if f in ('fpareto','pareto3','pareto4') and 'min' in free:
        return 'Free minimum, require ' + dict(fpareto='shape2 * shape3',pareto3='shape',pareto4='shape2')[f] + ' > 2.'
    return guards.get(f,'Strict interior on the listed slice. See the stated family conditions.')

def screen(x, y):
    if y['global_verdict'] == 'unbounded':
        return 'Local only'
    assert y['global_verdict'] == 'law'
    if 'Use the constrained law' in y['scope']:
        return 'Bound only'
    if 'Joint projection' in y['scope']:
        return 'Interior and bound'
    if x['family'] in ('bbinom','cmb') and 'size' in x['free'].split('+'):
        return 'Within cell'
    return 'Interior candidate'

a = read('coverage.csv')
b = {key(y):y for y in read('global.csv')}
assert len(a) == len(b) == len(set(map(key,a))) == 1049 and set(map(key,a)) == set(b)
rows = []
for x in a:
    y = b[key(x)]
    assert x['free'] == y['free'] and x['status'] == y['map_status']
    if x['local_type'] not in ('regular','nonsmooth-DQM'):
        continue
    f = x['family']
    k = by_family[f]
    assert (dossiers / f / 'README.md').is_file()
    free = [v for v in x['free'].split('+') if not (f in ('bbinom','cmb') and v=='size')]
    assert free
    rows.append(dict(family=f,held=y['held'],free=x['free'],point=x['point'],
                     continuous_coordinates='+'.join(free),dimension=len(free),
                     route=k,proof=names[k],method=methods.get(k,'Definable energy'),
                     local_result='U and LAN on stated chart',conditions=chart(f,x),
                     comparison=screen(x,y),local_type=x['local_type'],
                     global_verdict=y['global_verdict'],scope=y['scope'],
                     global_source=y['global_source'],map_status=y['map_status'],evidence=x['evidence']))
assert len(rows)==422 and set(by_family)=={x['family'] for x in rows}
out = io.StringIO()
writer = csv.DictWriter(out, fieldnames=list(rows[0]),lineterminator='\n')
writer.writeheader()
writer.writerows(rows)
ledger = here / 'coverage.csv'
if '--check' in sys.argv:
    assert ledger.read_text(encoding='utf-8') == out.getvalue(), 'Regenerate coverage.csv'
else:
    ledger.write_text(out.getvalue(),encoding='utf-8')
for field in ['method','comparison','dimension','local_type']:
    print(field,Counter(r[field] for r in rows))
for k in routes:
    group = [r for r in rows if r['route']==k]
    print(k,len(group),len(routes[k].split()),Counter(r['comparison'] for r in group))

# Written ray verification in applications.md. These are alternative proofs on the
# existing charts, with exactly the same guards and comparison restrictions.
ray_groups = {
    'moving coordinates and piecewise smooth roots': 'LPBJWQ',
    'exponential vertices': 'E',
    'common smooth envelope': 'TD',
    'latent smooth envelope': 'M',
}
assert Counter(''.join(ray_groups.values())) == Counter(routes.keys())
for name, keys in ray_groups.items():
    group = [r for r in rows if r['route'] in keys]
    print('Ray test:', name, len(group), 'rows,', len({r['family'] for r in group}), 'families')
