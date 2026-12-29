"""Check the shape-only driver TSV independently in probability coordinates.

Run at the repository root. The fitted code solves in log-tail coordinates.
This check inverts the quantile directly with Brent's method, scans shapes,
then refines the local maxima it finds. This is a numerical cross-check.
"""
import csv
from decimal import Decimal, localcontext
import json
import math
from pathlib import Path
import sys

from scipy.optimize import brentq, minimize_scalar


def log_density(z, shape):
    if shape == 1:
        return -math.log(2) if z <= 1 else -math.inf
    if z == 0:
        return (shape - 2) * math.log(2)
    if shape == 0:
        return -z - 2 * math.log1p(math.exp(-z))
    if shape * z > .5:
        # Solve for q = p**shape near contact. The probability itself
        # can underflow, and the rounded product can land on the edge.
        with localcontext() as ctx:
            ctx.prec = 55
            slack = float(1 - Decimal(shape) * Decimal(z))
        if slack <= 0:
            return -math.inf

        def deficit(q):
            return slack - q + math.expm1(shape * math.log1p(-q ** (1 / shape)))

        q = brentq(deficit, 0, slack, xtol=1e-300, rtol=2e-15)
        lp, lc = math.log(q) / shape, math.log1p(-q ** (1 / shape))
        return (1 - shape) * lp - math.log1p(math.exp((shape - 1) * (lc - lp)))

    def residual(p):
        if p == 0:
            return math.inf if shape <= 0 else 1 / shape - z
        a, b = math.log(p), math.log1p(-p)
        return (math.expm1(shape * b) - math.expm1(shape * a)) / shape - z

    p = brentq(residual, 0, .5, xtol=1e-300, rtol=2e-15, maxiter=1100)
    return -math.log(p ** (shape - 1) + (1 - p) ** (shape - 1))


def check(row, x):
    name = row['case']
    mu, sigma, shape, ll, lo, hi = (float(row[k]) for k in
                                    ('mu', 'sigma', 'lambda', 'logLik', 'lower', 'upper'))
    n = len(x)
    y = [abs((v - mu) / sigma) for v in x]

    def profile(lam):
        return math.fsum(log_density(z, lam) for z in y) - n * math.log(sigma)

    # Include close candidates on each side, the logistic law, and points
    # approaching the positive support cutoff on a geometric scale.
    eps = n * 1e-12
    actual = profile(shape)
    assert abs(ll - actual) <= eps and lo - eps <= actual <= hi + eps, (name, ll, actual)
    if row['certified'] == '0':
        assert row['status'] == '7' and row['candidates'].startswith('1|')
        assert float(row['stop_hi']) == math.inf
        assert float(row['stop_lo']) == lo
        print(name, 'budget' if row['budget'] == '1' else 'numerical', 'witness checked')
        return

    tol = 1e-4 if name == 'coarse' else 1e-7
    assert 0 <= hi - lo <= n * tol + eps
    lower = min(-2, (lo / n + math.log(sigma)) / math.log(2) + 1)
    edge = min(1., 1 / max(y))
    grid = {lower + (edge - lower) * j / 256 for j in range(257)}
    grid.update(edge - 2. ** -j for j in range(1, 54))
    grid.update([0., shape, edge])
    grid.update(shape + d for d in (-1e-7, -1e-9, 1e-9, 1e-7) if shape + d <= edge)
    grid = sorted(grid)
    values = [profile(lam) for lam in grid]
    best = max(values)
    for i in range(1, len(grid) - 1):
        if values[i] >= values[i - 1] and values[i] > values[i + 1]:
            fit = minimize_scalar(lambda l: -profile(l), method='bounded',
                                  bounds=(grid[i - 1], grid[i + 1]), options={'xatol': 1e-14})
            assert fit.success
            best = max(best, -fit.fun)
    assert lo - eps <= best <= hi + eps, (name, best, lo, hi)
    print(name, 'profile gain', format(best - actual, '.5g'), 'upper slack', format(hi - best, '.5g'))


def main(path):
    golden = Path('univariateML-cpp/include/cppunivariate/distributions/tlambda/golden.json')
    interior = [-2, -1, .5, 2]
    samples = dict(golden=json.loads(golden.read_text())['data'], contact=[-1, 0, .5, 1],
                   outside=[-1, 0, .5, math.nextafter(1., 2.)], near_uniform=[-1.00001, 0, .5, 1.00001],
                   interior=interior, symmetric=[-2, -1, 0, 1, 2], tail=[-14, 0, .1, 1, 19],
                   negative=[-100, 0, .1, 1, 200], offset=[100, 101, 103, 104],
                   short=interior, limited=interior, budget=[110000], coarse=interior)
    with open(path) as f:
        for row in csv.DictReader(f, delimiter='\t'):
            check(row, samples.pop(row['case']))
    assert not samples, samples.keys()


if __name__ == '__main__':
    main(sys.argv[1])
