"""GIG reference from Bessel K and high-precision tail quadrature."""
from functools import lru_cache
import math

import mpmath as mp

from quality.truth import declarative, encode, input_sha256, quantile_acceptance, read
from quality.truth_reference import Reference, complement, pair


def build(t):
    index, chi, psi = (t[k] for k in ('lambda', 'chi', 'psi'))
    z = mp.sqrt(chi*psi)
    constant = index*mp.log(psi/chi)/2 - mp.log(2*mp.besselk(index, z))
    mode = mp.log(chi/psi)/2 + mp.asinh(index/z)

    def log_density(x):
        if not mp.isfinite(x) or x <= 0:
            return -mp.inf
        return constant + (index-1)*mp.log(x) - (chi/x + psi*x)/2

    @lru_cache(maxsize=256)
    def area(y, sign):
        """Integrate the tail divided by the density of log X at y."""
        p, q = psi*mp.exp(y)/2, chi*mp.exp(-y)/2
        if sign < 0:
            p, q = q, p

        def loss(u):
            return p*mp.expm1(u) + q*mp.expm1(-u) - sign*index*u

        # Scale out the initial slope and curvature. Stop where convexity
        # bounds the omitted area by endpoint height / endpoint slope.
        w = 1/max(1, abs(p-q-sign*index), mp.sqrt(p+q))
        end = w
        while loss(end) < 180:
            end *= 2
        result, error = mp.quadgl(lambda u: mp.exp(-loss(u*w)), [0, 1, end/w], error=True)
        if error > mp.mpf('1e-36'):
            raise ArithmeticError(f'GIG tail quadrature at {t}, {y}, {sign}: {error}')
        return result*w

    def lp(y, sign):
        return log_density(mp.exp(y)) + y + mp.log(area(y, sign))

    def tails(x):
        y = mp.log(x)
        sign = -1 if y < mode else 1
        return pair(lp(y, sign), sign < 0)

    mass = mp.exp(lp(mode, -1)) + mp.exp(lp(mode, 1))
    if abs(mass-1) > mp.mpf('1e-35'):
        raise ArithmeticError(f'GIG normalization at {t}: {mass}')

    def quantile(target, lower):
        if target == -mp.inf:
            return mp.mpf(0) if lower else mp.inf
        if target == 0:
            return mp.inf if lower else mp.mpf(0)
        sign = -1 if lower else 1
        if target > lp(mode, sign):
            target, sign = complement(target), -sign
        # Get close by bracketing the density drop before evaluating tails.
        peak = log_density(mp.exp(mode)) + mode
        lo, hi = mp.mpf(0), mp.mpf(1)

        def drop(h):
            y = mode + sign*h
            return peak-log_density(mp.exp(y))-y

        while drop(hi) < -target:
            hi *= 2
        for _ in range(24):
            mid = (lo+hi)/2
            if drop(mid) < -target:
                lo = mid
            else:
                hi = mid
        h, lo = hi, mp.mpf(0)
        for _ in range(80):
            y = mode+sign*h
            err = lp(y, sign)-target
            if abs(err) < mp.mpf('1e-33'):
                return mp.exp(y)
            if err > 0:
                lo = h
            else:
                hi = h
            step = h+area(y, sign)*err
            h = step if lo < step < hi else (lo+hi)/2
        raise ArithmeticError(f'GIG inversion at {t}, {target}')

    ref = Reference(tails, 0, log_density=log_density)
    ref.numerical_tails = True
    ref.normalization_identity = mass
    ref.quantile = quantile
    return ref


GRID = [
    ('interior', (.5, 1., 1.), [.0005, .01, .25, 1., 2., 10., 2000.]),
    ('inverse Gaussian', (-.5, 1., 1.), [.0005, .1, .5, 1., 4., 100., 2000.]),
    ('symmetric', (0., 1., 1.), [.1, .9, 1., 1.1, 10.]),
    ('concentrated', (0., 500., 500.), [.01, .9, 1., 1.1, 100.]),
    ('skew', (2.75, .1, 2.), [.001, .1, 1., 10., 1000.]),
    ('reflected', (-2.75, 2., .1), [.001, .1, 1., 10., 1000.]),
    ('near gamma', (2., 1e-9, 2.), [1e-10, .1, 1., 100.]),
    ('near inverse gamma', (-2., 2., 1e-9), [.01, 1., 10., 1e10]),
    ('tiny scale', (.25, 1e-260, 1e260), [1e-261, 1e-260, 1e-259]),
    ('huge scale', (-.25, 1e260, 1e-260), [1e259, 1e260, 1e261]),
]


def make_curated(folder):
    with mp.workdps(70):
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
        grid.append(('fit', fitted, [.1, .5, 1., 2., 10.]))

    for index, (region, theta, xs) in enumerate(grid):
        ref = build(dict(zip(names, map(mp.mpf, theta))))
        logd = declarative(folder, meta, dict(zip(names, theta)), None)
        for x in xs:
            v = mp.mpf(x)
            expected = logd(v)
            if abs(ref.log_density(v)-expected) > mp.mpf('1e-45')*max(1, abs(expected)):
                raise ArithmeticError(f'GIG declarative density mismatch at {region}, {v}')
        result['parameters'].append(theta)
        result['normalization'].append(dict(point=index, mass=mp.nstr(ref.normalization_identity, 40)))
        for x in (-mp.inf, 0., *xs, mp.inf):
            v = mp.mpf(x)
            result['values'].append([index, *map(encode, (v, ref.log_density(v), *ref.tails(v)))])
        for lower in (True, False):
            inputs = [(True, -800.), (True, -30.), (False, .25)]
            if region == 'interior':
                inputs += [(True, -10000.), (True, -1e-15), (False, 1e-300), (False, .5),
                           (False, .9), (True, -mp.inf), (True, 0.), (False, 0.), (False, 1.)]
            if region == 'symmetric':
                inputs += [(False, .5), (True, -math.log(2))]
            for logp, p in inputs:
                lp = mp.mpf(p) if logp else mp.log(mp.mpf(p))
                q = ref.quantile(lp, lower)
                left, right, ambiguous, floor = quantile_acceptance(ref, ref.log_density, q, p, lower, logp)
                result['quantiles'].append([index, int(lower), int(logp), encode(p), encode(q),
                                            encode(left), encode(right), ambiguous, encode(floor)])
        print(region, flush=True)
    return result
