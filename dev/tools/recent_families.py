"""Cross-check the ten fitters in #151 against the atlas and optional built bindings."""

import argparse
import itertools
import json
import math
from pathlib import Path
import subprocess
import tempfile

from existence_atlas import DIST, ROOT, check_supplement, dossiers, read_csv

ADAPTERS = ROOT / 'dev/validation/recent-families'
STUDIES = {
    'ferguson': 'ferguson-uniqueness',
    'gh': 'gh-geometry',
    'gig': 'gig-faces',
    'hyperbolic': 'hyperbolic-geometry',
    'qgauss': 'qgauss-geometry',
    'sas': 'sas-geometry',
    'sinexp': 'singular-experiments',
    'ssqnorm': 'singular-experiments',
    'vg': 'vg-location',
}
FAMILIES = sorted([*STUDIES, 'pgw'])


def require(ok, message):
    if not ok:
        raise ValueError(message)


def check_records(metadata, atlas, supplement, proofs):
    """Join by held and free sets. A graded evaluation with no free parameters is excluded."""
    check_supplement(metadata, {row['family'] for row in atlas}, supplement)
    registered = {}
    for source in (atlas, supplement):
        for row in source:
            family = row['family']
            if family not in FAMILIES or not row['free']:
                continue
            key = family, row['held']
            require(key not in registered, f'duplicate {key}')
            registered[key] = row
            if family == 'pgw':
                require(source is atlas, f'expected graded PGW row {key}')
                continue
            require(source is supplement, f'expected written study for {key}')
            evidence = row['evidence'].split(';')
            expected = f'2026-12-29-{STUDIES[family]}.md'
            require(expected in evidence, f'{key} missing {expected}')
            for field in ('attainment', 'uniqueness', 'fixed_truth', 'model_geometry',
                          'intrinsic_geometry'):
                require(row[field].strip().lower() not in ('open', 'partial'),
                        f'{key} lost the scope of its {field} result')
            if row['attainment'] == 'unbounded':
                require(row['uniqueness'] == 'no finite MLE' and row['fixed_truth'].startswith('no MLE'),
                        f'{key} inconsistent spike claim')

    # Match a numbered path to the claim itself, not just its current index.
    for row in proofs:
        if row['family'] not in FAMILIES or not row['question'].startswith('path:'):
            continue
        index = int(row['question'].split(':')[1])
        limits = metadata[row['family']]['limits']
        require(1 <= index <= len(limits) and limits[index-1]['when'] == row['claim'],
                f"stale path {row['family']} {row['held']} {row['question']}")
    for family in FAMILIES:
        for rule in metadata[family].get('holds', []):
            if rule['status'] == 'no-mle':
                key = family, '+'.join(sorted(rule['held'])) or 'all free'
                require(registered[key]['attainment'] == 'unbounded', f'unmatched no-MLE rule {key}')
    return registered


def cases(metadata, registered):
    """One frozen-sample comparison per configuration, including full evaluation."""
    expected = set(registered)
    for family in FAMILIES:
        names = [p['name'] for p in metadata[family]['params']]
        g = json.loads((DIST / family / 'golden.json').read_text())
        require(set(names) == set(g['estimates']), f'{family} coefficient drift')
        for size in range(len(names)+1):
            for subset in itertools.combinations(sorted(names), size):
                label = '+'.join(subset) or 'all free'
                held = {name: g['estimates'][name] for name in subset}
                reason = None
                if size != len(names):
                    row = registered[family, label]
                    expected.remove((family, label))
                    free = sorted(set(names)-set(subset))
                    require(row['free'] == '+'.join(free), f'{family} incorrect complement {label}')
                    if row.get('attainment') == 'unbounded':
                        reason = 'unbounded'
                    if family == 'sinexp':
                        reason = 'unattained'
                yield dict(id=family, key=f'{family} [{label}]', names=names,
                           held=held, x=g['data'], reason=reason, floor=g['logLik'])
    require(not expected, f'unvisited records {expected}')


def examples(metadata):
    """Witnesses supplement the frozen samples where their fits never visit a face."""
    def one(family, label, x, held, **expectations):
        names = [p['name'] for p in metadata[family]['params']]
        return dict(id=family, key=f'{family} {label}', x=x, names=names, held=held, **expectations)

    yield one('qgauss', 'plateau', [0, 1], dict(sigma=1, eta=-1), unique=False,
              ll=-2*math.log(2))
    yield one('qgauss', 'critical', [0, 1], dict(mu=0, eta=1), reason='unattained')
    yield one('pgw', 'threshold', [1, 1, 2, 4], dict(scale=1),
              model='unavailable:threshold-weibull', coef={'endpoint_log_factor': -math.log(2)})
    yield one('pgw', 'Gompertz', [1, 2, 3, 4, 5], {}, model='unavailable:power-gompertz',
              ll=-8.48721647083337)
    yield one('hyperbolic', 'normal', [-1, 1], dict(mu=0), model='norm',
              ll=-1-math.log(2*math.pi))
    yield one('gig', 'gamma', [1, 3, 3, 3], {}, model='gamma')
    yield one('gh', 'extreme', [0, 0, 1, 2, 3], {'lambda': -.6}, reason='unbounded')
    # At order -3/2, beta=3 and alpha=5 give E(X)=3/(1+4).
    yield one('gh', 'tilt', [.2, .4, 1.2], {'lambda': -1.5, 'alpha': 5, 'delta': 1, 'mu': 0},
              coef={'beta': 3}, certified=True, unique=True)
    yield one('gh', 'skew t', [0, 1, 2], {'lambda': -2, 'alpha': 2, 'delta': 1, 'mu': 0},
              model='unavailable:gh-skew-t', ll=-4.086280720285978)
    yield one('gh', 'VG', [1, 1, 1], {'lambda': 2, 'alpha': 2, 'mu': 1},
              model='vg', ll=-3*math.log(2))
    yield one('vg', 'extreme', [-3, -1, 1, 3], {'lambda': .75}, reason='unbounded')
    yield one('sas', 'asinh', [-1, 1], dict(mu=0, epsilon=0),
              model='unavailable:asinh-normal', ll=-2.3507911012643774)
    yield one('sinexp', 'progression', [0, 0], {}, unique=False, coef={'freq': .5},
              ll=2*math.log(2))
    yield one('sinexp', 'rounded phases', [900, 901], {}, reason='unattained')
    yield one('ferguson', 'edge', [-1, 1], {}, coef={'theta': 1}, ll=-2*math.log(2))
    yield one('ssqnorm', 'pole', [-1, 0, 1], dict(mu=0), reason='unbounded')
    yield one('ssqnorm', 'scale', [-1, 2], dict(mu=0), unique=True, coef={'sigma': 1.5})


def tilt_cases():
    """Construct empirical means with known GH optima from independent Bessel ratios."""
    import mpmath as mp

    orders = (-30., -4., -1.5, -1.01, -1., -.8, -.1, 0., .5, 1.5, 10., 60.)
    for order, ratio, product in itertools.product(
            orders, (-.99, -1e-5, .4, 1-2**-24), (.01, 1., 100.)):
        with mp.workdps(48):
            r, ad = mp.mpf(ratio), mp.mpf(product)
            t = mp.sqrt(1-r*r)
            h = ad*t
            mean = float(r*ad/t*mp.besselk(order+1, h)/mp.besselk(order, h))
        for a in (1e-6, 1., 1e6):
            yield dict(id='gh', key=f'gh tilt {order} {ratio} {product} {a}',
                       names=['lambda', 'alpha', 'beta', 'delta', 'mu'], x=[mean/a]*3,
                       held={'lambda': order, 'alpha': a, 'delta': product/a, 'mu': 0.},
                       certified=True, unique=True, coef={'beta': a*ratio})


def close(actual, ref):
    return (type(actual) in (float, int) and math.isfinite(actual)
            and math.isclose(actual, ref, rel_tol=1e-9, abs_tol=1e-10))


def verify(case, result):
    key = case['key']
    kind = 'nomle' if case.get('reason') else 'limit' if case.get('model') else 'estimate'
    require(kind == result.get('kind'), f'{key} expected {kind}, got {result}')
    if kind == 'nomle':
        require(case['reason'] == result.get('reason'), f'{key} wrong failure {result}')
        if case['id'] == 'sinexp':
            bound = len(case['x'])*math.log(2)-math.fsum(case['x'])
            require(close(result.get('upper'), bound), f'{key} wrong supremum')
        return
    coef = result['estimates']
    ll = result['logLik']
    require(coef and all(type(x) in (float, int) and math.isfinite(x)
                         for x in [ll, *coef.values()]), f'{key} nonfinite result')
    if kind == 'limit':
        require(case['model'] == result.get('model') and result.get('certified') is True,
                f'{key} incorrect or unverified limit {result}')
        if case['id'] == 'gh':
            names = {'lambda', 'beta', 'mu', 'alpha' if case['model'] == 'vg' else 'delta'}
            require(set(coef) == names, f'{key} incorrect limiting coefficients')
    else:
        require(set(coef) == set(case['names']), f'{key} wrong parameter names {coef}')
        require(type(result.get('certified')) is bool, f'{key} missing certification')
        require('unique' in result and (result['unique'] is None or type(result['unique']) is bool),
                f'{key} invalid uniqueness flag')
        require(set(result.get('fixed') or []) == set(case['held']), f'{key} wrong fixed set')
        for name, value in case['held'].items():
            require(close(coef[name], value), f'{key} changed hold {name}')
        require(close(result.get('density_sum'), ll), f'{key} density sum disagrees {result}')
        if 'floor' in case:
            require(ll >= case['floor']-1e-7*len(case['x']), f'{key} lost to feasible reference')
        for flag in ('certified', 'unique'):
            if flag in case:
                require(result[flag] is case[flag], f'{key} {flag} drift')
    if 'll' in case:
        require(close(ll, case['ll']), f'{key} wrong log likelihood {ll}')
    for name, value in case.get('coef', {}).items():
        require(close(coef.get(name), value), f'{key} wrong {name}')


def run_adapter(batch, module=None):
    name = 'WebAssembly' if module else 'R'
    with tempfile.TemporaryDirectory() as tmp:
        request = Path(tmp) / 'cases.json'
        output = Path(tmp) / 'result.json'
        request.write_text(json.dumps(batch, allow_nan=False))
        command = (['node', ADAPTERS/'fit.mjs', request, output, module.resolve()] if module
                   else ['Rscript', ADAPTERS/'fit.R', request, output])
        subprocess.run(command, cwd=ROOT, check=True)
        observed = json.loads(output.read_text())
    require(len(observed) == len(batch), f'{name} result count changed')
    for case, result in zip(batch, observed):
        verify(case, result)
    print(f'{name} passed {len(batch)} comparisons', flush=True)
    return observed


def compare_bindings(batch, r, js):
    """Compare attained values, certification, uniqueness and named limits."""
    for case, left, right in zip(batch, r, js):
        key = case['key']
        if left['kind'] == 'nomle':
            continue  # Each reason was checked against the same expected outcome.
        require(close(left['logLik'], right['logLik']), f'{key} likelihood disagreement')
        if left['kind'] == 'estimate':
            for flag in ('certified', 'unique'):
                require(left[flag] is right[flag], f'{key} {flag} disagreement')
        if left['kind'] == 'limit':
            a, b = left['estimates'], right['estimates']
            require(a.keys() == b.keys() and all(close(a[k], b[k]) for k in a),
                    f'{key} limit disagreement {a} vs {b}')
    print('R and WebAssembly likelihoods, certification, uniqueness and limit parameters agree')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--r', action='store_true', help='also test the generated R package')
    parser.add_argument('--wasm', type=Path, help='also test this Node-compatible .mjs build')
    parser.add_argument('--gh-tilt', action='store_true', help='add the mpmath GH tilt grid')
    args = parser.parse_args()
    if args.gh_tilt and not (args.r or args.wasm):
        parser.error('--gh-tilt needs --r or --wasm')
    metadata = {m['id']: m for _, m, _ in dossiers()}
    registered = check_records(metadata, read_csv('atlas.csv'), read_csv('supplement.csv'),
                               read_csv('proofs.csv'))
    frozen = list(cases(metadata, registered))
    extra = list(examples(metadata))
    require(len(registered) == 102, 'review the scope after a parameter change')
    print(f'{len(FAMILIES)} families, {len(registered)} fits, {len(FAMILIES)} evaluations, '
          f'{len(extra)} targeted examples', flush=True)
    batch = frozen + extra
    if args.gh_tilt:
        grid = list(tilt_cases())
        batch.extend(grid)
        print(f'Adding {len(grid)} GH tilt cases', flush=True)
    if args.r:
        r = run_adapter(batch)
    if args.wasm:
        js = run_adapter(batch, args.wasm)
    if args.r and args.wasm:
        compare_bindings(batch, r, js)


if __name__ == '__main__':
    main()
