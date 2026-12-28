"""Independent VG reference via a difference of two gamma variables."""
from functools import lru_cache
import math

import mpmath as mp

from quality.truth import declarative, encode, input_sha256, quantile_acceptance, read
from quality.truth_reference import Reference, complement, pair


def build(t):
    l, a, b, m = (t[k] for k in ('lambda', 'alpha', 'beta', 'mu'))
    nu = l-mp.mpf('.5')
    c = l*mp.log((a-b)*(a+b)/2)-mp.loggamma(l)-mp.log(2*mp.pi)/2

    def log_density(x):
        if not mp.isfinite(x):
            return -mp.inf
        y = x-m
        if y == 0:
            if nu <= 0:
                return mp.inf
            return c+mp.loggamma(nu)-nu*mp.log(a*a/2)
        return c+b*y+mp.log(2)+nu*mp.log(abs(y)/a)+mp.log(mp.besselk(nu, a*abs(y)))

    @lru_cache(maxsize=256)
    def direct(y, sign):
        """P(G_r - G_s > y), with y nonnegative and rates r and s."""
        r, s = a-sign*b, a+sign*b
        if y == 0:
            return mp.log(mp.betainc(l, l, 0, s/(r+s), regularized=True))
        if l == int(l):
            # Integrate the finite Erlang survival polynomial termwise.
            poly = mp.fsum(r**k/mp.factorial(k)*mp.binomial(k, j)*y**(k-j) *
                           mp.rf(l, j)/(r+s)**j
                           for k in range(int(l)) for j in range(k+1))
            return -r*y+l*mp.log(s/(r+s))+mp.log(poly)
        # z=s G_s = u^4 removes the origin singularity on the quarter grid.
        def integrand(u):
            return (4*u**(int(4*l)-1)*mp.exp(-u**4) *
                    mp.gammainc(l, r*(y+u**4/s), mp.inf))
        val, error = mp.quadgl(integrand, [0, 1, 2, 4], error=True)
        if error > val*mp.mpf('1e-34'):
            raise ArithmeticError(f'VG convolution at {t}, {y}, {sign}: {error}')
        return mp.log(val)-2*mp.loggamma(l)

    def tails(x):
        sign = -1 if x < m else 1
        return pair(direct(abs(x-m), sign), sign < 0)

    mass = mp.exp(direct(0, 1))+mp.exp(direct(0, -1))
    if abs(mass-1) > mp.mpf('1e-50'):
        raise ArithmeticError(f'VG normalization at {t}: {mass}')

    def quantile(target, lower):
        sign = -1 if lower else 1
        if target == -mp.inf:
            return sign*mp.inf
        if target == 0:
            return -sign*mp.inf
        if target == direct(0, sign):
            return m
        if target > direct(0, sign):
            sign, target = -sign, complement(target)
        lo, hi = mp.mpf(0), (1-target)/(a-sign*b)
        while direct(hi, sign) > target:
            hi *= 2
        h = hi
        for _ in range(120):
            x = m+sign*h
            lp = direct(h, sign)
            error = lp-target
            if abs(error) < mp.mpf('1e-43'):
                return x
            if error > 0:
                lo = h
            else:
                hi = h
            step = h + error*mp.exp(lp-log_density(x))
            h = step if lo < step < hi else (lo+hi)/2
        raise ArithmeticError(f'VG inversion at {t}, {target}')

    ref = Reference(tails, log_density=log_density)
    ref.numerical_tails = True
    ref.normalization_identity = mass
    ref.quantile = quantile
    return ref


GRID = [
    ('interior', (2., 2., .6, 0.), [-500., -5., -.5, 0., .5, 2., 8., 800.]),
    ('reflected', (2., 2., -.6, 1.), [-799., -7., -1., .5, 1., 1.5, 6., 501.]),
    ('symmetric', (2., 1., 0., 0.), [-1000., -1., 0., 1., 1000.]),
    ('Laplace', (1., 3., -.25, 1.), [-500., -1., 1., 2., 500.]),
    ('skew', (3., 2., 1.99, -1.), [-5., -1., 0., 20., 400., 10000.]),
    ('spike', (.25, 2., -.5, 0.), [-1., 0., 1.]),
    ('log spike', (.5, 1., 0., 2.), [1., 2., 3.]),
    ('cusp', (.75, 1., .25, 0.), [-1., 0., 1.]),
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
            actual = ref.log_density(v)
            if actual != expected and not (mp.isfinite(actual) and mp.isfinite(expected) and
                                           abs(actual-expected) <= mp.mpf('1e-45')*max(1, abs(expected))):
                raise ArithmeticError(f'VG declarative density mismatch at {region}, {v}')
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
            if theta[0] < 1:
                # The convolution above checks these points directly.
                # Test their inverse below by polishing the rounded target.
                x0 = mp.mpf(xs[0 if lower else -1])
                inputs = [(True, float(ref.tails(x0)[not lower]))]
            for logp, p in inputs:
                lp = mp.mpf(p) if logp else mp.log(mp.mpf(p))
                if theta[0] < 1:
                    q = x0
                    for _ in range(2):
                        tail = ref.tails(q)[not lower]
                        q += (1 if lower else -1)*(lp-tail)*mp.exp(tail-ref.log_density(q))
                else:
                    q = ref.quantile(lp, lower)
                left, right, ambiguous, floor = quantile_acceptance(ref, ref.log_density, q, p, lower, logp)
                result['quantiles'].append([index, int(lower), int(logp), encode(p), encode(q),
                                            encode(left), encode(right), ambiguous, encode(floor)])
        print(region, flush=True)
    return result
