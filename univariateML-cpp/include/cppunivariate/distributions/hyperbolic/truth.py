"""Classical hyperbolic reference by direct integration in observation space.

Run `just dpqr-truth hyperbolic` to regenerate the curated table.
"""
from functools import lru_cache
import math

import mpmath as mp

from quality.truth import declarative, encode, input_sha256, quantile_acceptance, read
from quality.truth_reference import Reference, complement, pair


def scaled_bessel(z):
    """z exp(z) K_1(z), including shapes beyond the binary64 exponent range."""
    if z < mp.mpf('1e10'):
        return z * mp.exp(z) * mp.besselk(1, z)
    # DLMF 10.40.2, with remainder bounded by the first omitted term
    # (10.40.10-12). At z >= 1e10 the relative error is below 1e-80.
    term = total = mp.mpf(1)
    for k in range(1, 10):
        term *= (4 - (2*k-1)**2) / (8*k*z)
        total += term
    return mp.sqrt(mp.pi*z/2) * total


def build(t):
    a, b, d, m = (t[k] for k in ('alpha', 'beta', 'delta', 'mu'))
    g2 = (a-b)*(a+b)
    g = mp.sqrt(g2)
    z = d*g
    mode = d*b/g  # displacement from mu
    c = scaled_bessel(z)
    peak = mp.log(g2 / (2*a*c))

    def log_density(x):
        if not mp.isfinite(x):
            return -mp.inf
        y = x-m
        ar = a*mp.sqrt(d*d+y*y)
        dot = b*y+z
        loss = (g*y-d*b)**2/(ar+dot) if dot > 0 else ar-dot
        return peak-loss

    @lru_cache(maxsize=256)
    def area(y, sign):
        """Integral from mu+y outwards, divided by the endpoint density.

        Choose the horizontal unit w so the log density drops by exactly
        one. Log concavity bounds the integrand between exp(-v) and 1
        for 0 <= v <= 1, and above by exp(-v) thereafter. Truncating at
        180 costs at most exp(-180) in these units. Split at mu to resolve
        the rounded cusp as delta decreases.
        """
        ar = a*mp.sqrt(d*d+y*y)
        slope = sign*(a*a*y-b*ar)
        linear = slope-sign*b
        disc = mp.sqrt(linear**2 + g2*(2*ar+1))
        w = (2*ar+1)/(disc+linear) if linear >= 0 else (disc-linear)/g2

        def integrand(v):
            h = w*v
            end = a*mp.sqrt(d*d+(y+sign*h)**2)
            dot = ar+sign*b*h
            # Rationalize the difference in the concentrated normal limit.
            loss = h*(2*slope+g2*h)/(end+dot) if dot > 0 else end-dot
            return mp.exp(-loss)

        cuts = [0, 1, 180]
        crossing = -sign*y/w
        if 0 < crossing < 180:
            cuts.append(crossing)
        value, error = mp.quad(integrand, sorted(cuts), error=True)
        if error > mp.mpf('1e-37'):
            raise ArithmeticError(f'hyperbolic tail quadrature at {t}, {y}, {sign}: {error}')
        return w*value

    def tails(x):
        sign = -1 if x-m < mode else 1
        return pair(log_density(x)+mp.log(area(x-m, sign)), sign < 0)

    # Check both one-sided integrals separately. In u=asinh(y/d)-atanh(b/a)
    # the exponent is -z cosh(u) and the Jacobian splits into cosh and sinh.
    # Integrating from u=0 gives masses (c +/- b/a)/(2c).
    mass = mp.mpf(0)
    for sign in (-1, 1):
        side = mp.exp(peak)*area(mode, sign)
        expected = (c+sign*b/a)/(2*c)
        if abs(side-expected) > mp.mpf('1e-32')*expected:
            raise ArithmeticError(f'hyperbolic half-integral at {t}: {side} vs {expected}')
        mass += side

    def quantile(lp, lower):
        sign = -1 if lower else 1
        if lp == -mp.inf:
            return sign*mp.inf
        if lp == 0:
            return -sign*mp.inf
        at_mode = mp.log((c+sign*b/a)/(2*c))
        if lp == at_mode:
            return m+mode
        if lp > at_mode:
            lp, at_mode, sign = complement(lp), complement(at_mode), -sign
        # The outward log tail is concave. Its tangent at the mode gives
        # an upper bound on the displacement. Its derivative is -1/area.
        lo = mp.mpf(0)
        hi = area(mode, sign)*(at_mode-lp)
        h = hi
        for _ in range(150):
            y = mode+sign*h
            ratio = area(y, sign)
            err = log_density(m+y)+mp.log(ratio)-lp
            if abs(err) < mp.mpf('1e-35'):
                return m+y
            if err > 0:
                lo = h
            else:
                hi = h
            step = h+ratio*err
            h = step if lo < step < hi else (lo+hi)/2
        raise ArithmeticError(f'hyperbolic quantile at {t}, {lp}, {lower}')

    ref = Reference(tails, log_density=log_density)
    ref.numerical_tails = True
    ref.normalization_identity = mass
    ref.quantile = quantile
    return ref


PREVIOUS_ONE = math.nextafter(1., 0.)
GRID = [
    ('interior', (2., .5, 1., 0.), [-500., -30., -3., -.4, 0., .4, 3., 30., 500.]),
    ('reflected', (2., -.5, 1., 1.), [-499., -29., -2., .6, 1., 1.4, 4., 31., 501.]),
    ('symmetric', (1., 0., 1., 0.), [-1000., -3., -1., 0., 1., 3., 1000.]),
    ('mode', (1.25, .75, 1., 0.), [.749999999, .75, .750000001]),
    ('Laplace limit', (2., .5, 1e-12, 0.), [-500., -3., -1e-12, 0., 1e-12, 3., 500.]),
    ('concentrated', (1e10, 5e9, 1., 0.), [.57, .5773, .57735, .57736, .5774, .58]),
    ('skew', (1., PREVIOUS_ONE, 1., 0.), [-500., -1., 0., 1., 1e8, 1e16, 1e18]),
    ('skew reflected', (1., -PREVIOUS_ONE, 1., 0.), [-1e18, -1e16, -1e8, -1., 0., 1., 500.]),
    ('tiny scale', (2e280, 5e279, 1e-280, 0.), [-3e-280, -1e-280, 0., 1e-280, 3e-280]),
    ('huge scale', (2e-280, 5e-281, 1e280, 0.), [-3e280, -1e280, 0., 1e280, 3e280]),
    ('overflowed shape', (1e300, 0., 1e300, 0.), [-40., -3., 0., 3., 40.]),
    ('underflowed shape', (1e-300, 0., 1e-300, 0.), [-1e303, -1e300, 0., 1e300, 1e303]),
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
        a, b, d, m = fitted
        grid.append(('fit', fitted, [m+k*d for k in (-3, -1, 0, 1, 3)]))

    for index, (region, theta, xs) in enumerate(grid):
        ref = build(dict(zip(names, map(mp.mpf, theta))))
        # The README expression subtracts terms of size alpha*delta even
        # when the final log density is small. Give it enough guard digits.
        a, b, d, m = map(mp.mpf, theta)
        with mp.extradps(max(0, int(mp.ceil(mp.log10(a*d))))):
            logd = declarative(folder, meta, dict(zip(names, theta)), None)
            for v in (m, mp.mpf(xs[-2])):
                expected = logd(v)
                if abs(ref.log_density(v)-expected) > mp.mpf('1e-45')*max(1, abs(expected)):
                    raise ArithmeticError(f'hyperbolic declarative density mismatch at {region}, {v}')
        result['parameters'].append(theta)
        result['normalization'].append(dict(point=index, mass=mp.nstr(ref.normalization_identity, 40)))
        for x in (-mp.inf, *xs, mp.inf):
            v = mp.mpf(x)
            result['values'].append([index, *map(encode, (v, ref.log_density(v), *ref.tails(v)))])
        for lower in (True, False):
            inputs = [(True, -800.), (True, -30.), (False, .25)]
            if region == 'interior':
                inputs += [(True, -10000.), (True, -1e-15), (False, 1e-300), (False, .5),
                           (False, .9), (True, -mp.inf), (True, 0.), (False, 0.), (False, 1.)]
            if region == 'symmetric':
                inputs += [(False, .5), (True, -math.log(2))]
            if region in ('interior', 'reflected'):
                for x in (.002, 1e-9):
                    tail = ref.tails(mp.mpf(x))[not lower]
                    inputs += [(True, float(tail)), (False, float(mp.exp(tail)))]
            for logp, p in inputs:
                lp = mp.mpf(p) if logp else mp.log(mp.mpf(p))
                q = ref.quantile(lp, lower)
                left, right, ambiguous, floor = quantile_acceptance(ref, ref.log_density, q, p, lower, logp)
                result['quantiles'].append([index, int(lower), int(logp), encode(p), encode(q),
                                            encode(left), encode(right), ambiguous, encode(floor)])
        print(region, flush=True)
    return result
