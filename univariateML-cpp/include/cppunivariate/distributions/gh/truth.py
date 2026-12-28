"""GH reference by high-precision integration in observation space.

The production CDF integrates in the latent variance. Here the density
is the Bessel formula with the positive square root for gamma.
"""
from functools import lru_cache
import math

import mpmath as mp

from quality.truth import declarative, encode, input_sha256, quantile_acceptance, read
from quality.truth_reference import Reference, complement, pair


def build(t):
    l, a, b, d, m = (t[k] for k in ('lambda', 'alpha', 'beta', 'delta', 'mu'))
    g = mp.sqrt((a-b)*(a+b))
    nu = l-mp.mpf('.5')
    c = l*mp.log(g/d)-mp.log(2*mp.pi)/2-mp.log(mp.besselk(l, d*g))

    def log_k(x):
        # Half-integer orders have a finite elementary expansion.
        j = abs(nu)-mp.mpf('.5')
        if j == int(j) and 0 <= j <= 10:
            term = total = mp.mpf(1)
            for k in range(1, int(j)+1):
                term *= (j+k)*(j-k+1)/(2*k*x)
                total += term
            return mp.log(mp.pi/(2*x))/2-x+mp.log(total)
        return mp.log(mp.besselk(nu, x))

    def log_density(x):
        if not mp.isfinite(x):
            return -mp.inf
        y = x-m
        r = mp.sqrt(d*d+y*y)
        return c+b*y+nu*mp.log(r/a)+log_k(a*r)

    @lru_cache(maxsize=256)
    def direct(y, sign):
        """Outward tail, factoring out the density at the endpoint."""
        rate = a-sign*b
        base = log_density(m+y)

        def integrand(u):
            return mp.exp(log_density(m+y+sign*u/rate)-base)

        # The exponential tail has unit rate in u. Check at 220 and
        # double the domain until the last panel is negligible.
        end = mp.mpf(220)
        while integrand(end) > mp.mpf('1e-65'):
            end *= 2
        cuts = [0, min(1, rate*d), 8, 40, end]
        area, error = mp.quadgl(integrand, cuts, error=True)
        if error > mp.mpf('1e-31')*area:
            raise ArithmeticError(f'GH tail integration failed at {t}, {y}, {sign}: {error}')
        return base+mp.log(area/rate)

    def tails(x):
        sign = -1 if x < m else 1
        return pair(direct(x-m, sign), sign < 0)

    mass = mp.exp(direct(0, 1))+mp.exp(direct(0, -1))
    if abs(mass-1) > mp.mpf('1e-31'):
        raise ArithmeticError(f'GH normalization at {t}: {mass}')

    def quantile(target, lower):
        sign = -1 if lower else 1
        if target == -mp.inf:
            return sign*mp.inf
        if target == 0:
            return -sign*mp.inf
        if b == 0 and target == mp.log(mp.mpf('.5')):
            return m
        if target > direct(0, sign):
            sign, target = -sign, complement(target)
        lo, hi = mp.mpf(0), (1-target)/(a-sign*b)
        while direct(sign*hi, sign) > target:
            hi *= 2
        h = hi
        for _ in range(120):
            x = m+sign*h
            lp = direct(sign*h, sign)
            error = lp-target
            if abs(error) < mp.mpf('1e-30'):
                return x
            if error > 0:
                lo = h
            else:
                hi = h
            step = h + error*mp.exp(lp-log_density(x))
            h = step if lo < step < hi else (lo+hi)/2
        raise ArithmeticError(f'GH inversion at {t}, {target}')

    ref = Reference(tails, log_density=log_density)
    ref.numerical_tails = True
    ref.normalization_identity = mass
    ref.quantile = quantile
    return ref


GRID = [
    ('interior', (2., 2., .6, 2., 0.), [-500., -5., -.5, 0., .5, 2., 8., 800.]),
    ('reflected', (2., 2., -.6, 2., 1.), [-799., -7., -1., .5, 1., 1.5, 6., 501.]),
    ('symmetric', (0., 1., 0., 1., 0.), [-1000., -1., 0., 1., 1000.]),
    ('skew', (-2., 2., 1.8, 1., 0.), [-50., -2., 0., 1., 15., 150.]),
    ('fractional', (.25, 1., -.3, .5, 0.), [-2., 0., 3.]),
    ('concentrated', (3., 20., 2., 4., 3.), [-2., 2.9, 3., 3.4, 4., 10.]),
    ('near VG', (0., 2., .5, .02, 1.), [-1., .99, 1., 1.01, 3.]),
]


def make_curated(folder):
    with mp.workdps(60):
        return curated_table(folder)


def curated_table(folder):
    meta, golden = read(folder)
    names = [p['name'] for p in meta['params']]
    result = dict(schema=3, id=folder.name, digits=mp.mp.dps, parameter_names=names,
                  parameters=[], normalization=[], values=[], quantiles=[],
                  quantile_limits='nearest binary64 with directed bracket',
                  sampler_points=[[0], [0]], historical_sampler_points=[[0]],
                  input_sha256=input_sha256(folder))
    grid = GRID.copy()
    fitted = tuple(golden['estimates'][k] for k in names)
    if fitted != grid[0][1]:
        result['sampler_points'][1] = [len(grid)]
        grid.append(('fit', fitted, [-5., -1., 0., 2., 5.]))

    for index, (region, theta, xs) in enumerate(grid):
        ref = build(dict(zip(names, map(mp.mpf, theta))))
        logd = declarative(folder, meta, dict(zip(names, theta)), None)
        for x in xs:
            v = mp.mpf(x)
            expected = logd(v)
            if abs(ref.log_density(v)-expected) > mp.mpf('1e-45')*max(1, abs(expected)):
                raise ArithmeticError(f'GH declarative density mismatch at {region}, {v}')
        result['parameters'].append(theta)
        result['normalization'].append(dict(point=index, mass=mp.nstr(ref.normalization_identity, 40)))
        for x in (-mp.inf, *xs, mp.inf):
            v = mp.mpf(x)
            result['values'].append([index, *map(encode, (v, ref.log_density(v), *ref.tails(v)))])
        for lower in (True, False):
            inputs = [(True, -800.), (False, .25)]
            if region == 'interior':
                inputs += [(True, -10000.), (True, -1e-15), (False, 1e-300), (False, .5),
                           (False, .9), (True, -mp.inf), (True, 0.), (False, 0.), (False, 1.)]
            if region == 'symmetric':
                inputs += [(False, .5), (True, -math.log(2))]
            if region == 'fractional':
                # Independent density integrals define these inversion probes.
                # Float rounding in the log-probability is corrected by Newton.
                inputs = [(True, float(ref.tails(mp.mpf(xs[0 if lower else -1]))[not lower]))]
            for logp, p in inputs:
                lp = mp.mpf(p) if logp else mp.log(mp.mpf(p))
                q = ref.quantile(lp, lower)
                left, right, ambiguous, floor = quantile_acceptance(ref, ref.log_density, q, p, lower, logp)
                result['quantiles'].append([index, int(lower), int(logp), encode(p), encode(q),
                                            encode(left), encode(right), ambiguous, encode(floor)])
        print(region, flush=True)
    return result
