"""Hold-aware phenomenon cases and their exact maximizer sets.

Derivations: dev/research/evaluations/2026-11-22-zero-unique-report.md.
Predicates receive finite named coefficients with the holds already enforced.
"""
from dataclasses import dataclass
import decimal
from fractions import Fraction
import math
from typing import Callable


COUNT_MAX = 2**53 - 1


@dataclass(frozen=True)
class Case:
    data: tuple
    held: dict
    member: Callable[..., bool]
    unique: bool
    loglik: float
    certified: bool
    witness_key: Callable[..., object] | None


def integer(x, lo=0, hi=math.inf):
    return lo <= x <= hi and x == int(x)


def probability(x):
    return 0 <= x <= 1


def urn(m, N):
    return integer(N, 0, COUNT_MAX) and integer(m, 0, N)


CASES = {}


def add(family, label, held, member, *, x=0, data=None, unique=False,
        loglik=0.0, certified=False, witness_key=None):
    data = (x,)*4 if data is None else data
    kind = 'pair' if len(set(data)) > 1 else 'zeros' if x == 0 else 'constant'
    key = kind+'-flat-'+label
    cases = CASES.setdefault(family, {})
    assert key not in cases
    cases[key] = Case(data, held, member, unique, loglik, certified, witness_key)


def patterns(family, member, variants, **kwargs):
    for label, held, unique in variants:
        add(family, label, held, member, unique=unique, **kwargs)


def nhyper_zero(m, N, r):
    return urn(m, N) and r == 0


for label, held, unique in (
    ('free', {}, False), ('m', {'m': 2}, False), ('N', {'N': 5}, False),
    ('m-N', {'m': 2, 'N': 5}, True), ('N-zero', {'N': 0}, True),
    ('m-max', {'m': COUNT_MAX}, True),
):
    for r_held in (False, True):
        args = dict(held, r=0) if r_held else held
        add('nhyper', label+'-r' if r_held else label, args, nhyper_zero,
            unique=unique, certified=True)

patterns('nhyper', lambda m, N, r: urn(m, N) and m == N and r == 7, (
    ('free', {}, False), ('r', {'r': 7}, False), ('N', {'N': 50}, True),
    ('m', {'m': 7}, True), ('N-r', {'N': 50, 'r': 7}, True),
    ('m-r', {'m': 7, 'r': 7}, True), ('m-N', {'m': 7, 'N': 7}, True),
    ('m-N-r', {'m': 7, 'N': 7, 'r': 7}, True),
), x=7)


def hyper_zero(m, N, k):
    return urn(m, N) and integer(k, 0, N) and (m == 0 or k == 0)


patterns('hyper', hyper_zero, (
    ('free', {}, False), ('N', {'N': 50}, False), ('m-zero', {'m': 0}, False),
    ('k-zero', {'k': 0}, False), ('m', {'m': 4}, False), ('k', {'k': 4}, False),
    ('N-m-zero', {'N': 50, 'm': 0}, False), ('N-k-zero', {'N': 50, 'k': 0}, False),
    ('N-m', {'N': 50, 'm': 4}, True), ('N-k', {'N': 50, 'k': 10}, True),
    ('m-k-zero', {'m': 4, 'k': 0}, False), ('m-zero-k', {'m': 0, 'k': 4}, False),
    ('N-zero', {'N': 0}, True), ('m-max', {'m': COUNT_MAX}, True),
    ('k-max', {'k': COUNT_MAX}, True),
))
patterns('hyper', lambda m, N, k: urn(m, N) and integer(k, 0, N) and
         ((m == N and k == 4) or (k == N and m == 4)), (
    ('free', {}, False), ('N', {'N': 50}, False), ('N-four', {'N': 4}, True),
    ('m-four', {'m': 4}, False), ('k-four', {'k': 4}, False),
    ('m-five', {'m': 5}, True), ('k-five', {'k': 5}, True),
    ('N-m', {'N': 50, 'm': 4}, True), ('N-k', {'N': 50, 'k': 4}, True),
    ('m-k', {'m': 4, 'k': 5}, True),
), x=4)


add('hyper', 'adjacent-compositions', {'N': 5, 'k': 2},
    lambda m, N, k: m in (2, 3), x=1, loglik=4*math.log(.6))
add('hyper', 'adjacent-draws', {'N': 5, 'm': 2},
    lambda m, N, k: k in (2, 3), x=1, loglik=4*math.log(.6))
add('hyper', 'adjacent-populations', {'m': 2, 'k': 2},
    lambda m, N, k: N in (3, 4), x=1, loglik=4*math.log(2/3))
for draw in ('m', 'k'):
    add('hyper', 'one-draw-' + draw, {draw: 1},
        lambda m, N, k, draw=draw: 3*m*k == 2*N,
        data=(0, 1, 1), loglik=math.log(1/3) + 2*math.log(2/3))
add('nhyper', 'adjacent-compositions', {'N': 5, 'r': 1},
    lambda m, N, r: m in (2, 3), x=2, loglik=4*math.log(.3))
add('nhyper', 'adjacent-populations', {'m': 2, 'r': 1},
    lambda m, N, r: N in (3, 4), x=2, loglik=-4*math.log(3))
add('nhyper', 'adjacent-stops', {'m': 2, 'N': 5},
    lambda m, N, r: r in (1, 2), x=3, loglik=4*math.log(.2))


def binom_zero(size, prob):
    return integer(size) and probability(prob) and (size == 0 or prob == 0)


patterns('binom', binom_zero, (
    ('free', {}, False), ('size-zero', {'size': 0}, False),
    ('prob-zero', {'prob': 0}, False), ('size', {'size': 12}, True),
    ('prob', {'prob': .5}, True),
))
add('binom', 'adjacent-sizes', {'prob': .5}, lambda size, prob: size in (1, 2),
    x=1, loglik=-4*math.log(2))
add('binom', 'free', {}, lambda size, prob: size == 5 and prob == 1,
    x=5, unique=True)

patterns('bbinom', lambda size, alpha, beta: size == 0 and alpha > 0 and beta > 0, (
    ('free', {}, False), ('alpha', {'alpha': 1}, False), ('beta', {'beta': 1}, False),
    ('size-zero', {'size': 0}, False), ('size-alpha', {'size': 0, 'alpha': 1}, False),
    ('size-beta', {'size': 0, 'beta': 1}, False), ('shapes', {'alpha': 1, 'beta': 1}, True),
))

add('bbinom', 'adjacent-sizes', {'alpha': 1, 'beta': 2},
    lambda size, alpha, beta: size in (1, 2), x=1, loglik=-4*math.log(3))

add('bbinom', 'shape-ray', {'size': 1},
    lambda size, alpha, beta: alpha > 0 and beta > 0 and math.isclose(alpha, 2*beta),
    data=(0, 1, 1), loglik=math.log(1/3) + 2*math.log(2/3))

patterns('cmb', lambda size, prob, nu: integer(size, 0, 10_000_000) and
         probability(prob) and (size == 0 or prob == 0), (
    ('size', {'size': 10}, False), ('free', {}, False),
    ('size-zero', {'size': 0}, False), ('prob-zero', {'prob': 0}, False),
    ('prob', {'prob': .5}, False), ('nu', {'nu': 1}, False),
    ('size-nu', {'size': 10, 'nu': 1}, True), ('prob-nu', {'prob': .5, 'nu': 1}, True),
    ('size-zero-prob', {'size': 0, 'prob': .5}, False),
    ('size-zero-nu', {'size': 0, 'nu': 1}, False),
))
patterns('cmb', lambda size, prob, nu: size == 3 and prob == 1, (
    ('free', {}, False), ('size', {'size': 3}, False),
    ('prob-one', {'prob': 1}, False), ('nu', {'nu': 1}, True),
), x=3)

add('cmb', 'adjacent-sizes', {'prob': .5, 'nu': 1},
    lambda size, prob, nu: size in (1, 2), x=1, loglik=-4*math.log(2))

for value in (0, 1):
    add('cmb', 'bernoulli', {'size': 1, 'prob': .5},
        lambda size, prob, nu: True, x=value, loglik=-4*math.log(2))

patterns('cmp', lambda **p: p['lambda'] == 0 and p['nu'] >= 0, (
    ('free', {}, False), ('lambda-zero', {'lambda': 0}, False),
    ('nu', {'nu': 1}, True),
))


def nb_zero(size, prob):
    return size >= 0 and 0 < prob <= 1 and (size == 0 or prob == 1)


patterns('nbinom', nb_zero, (
    ('free', {}, False), ('size-zero', {'size': 0}, False),
    ('prob-one', {'prob': 1}, False), ('size', {'size': 2}, True),
    ('prob', {'prob': .5}, True),
))
patterns('pig', lambda mean, shape: mean > 0 and shape == 0, (
    ('free', {}, False), ('shape-zero', {'shape': 0}, False), ('mean', {'mean': 1}, True),
))
add('dweibull', 'q', {'shape1': .5}, lambda shape1, shape2: shape2 > 0,
    loglik=-4*math.log(2))
add('skellam', 'free', {}, lambda mu1, mu2: mu1 == mu2 == 0, unique=True)
add('skellam', 'free', {}, lambda mu1, mu2: mu1 == 1 and mu2 == 0,
    x=1, unique=True, loglik=-4)

add('gompertz', 'a', {'a': 1}, lambda a, b: b > 0)
add('gpd', 'threshold-scale', {'mu': 0, 'sigma': 1}, lambda mu, sigma, xi: xi >= -1)
add('gpd', 'uniform-translation', {'sigma': 1, 'xi': -1},
    lambda mu, sigma, xi: -1 <= mu <= 0)
add('gpd', 'scale', {'sigma': 1},
    lambda mu, sigma, xi: (mu == 0 and xi >= -1) or (xi == -1 and -1 <= mu <= 0))
add('gev', 'location-scale', {'mu': 0, 'sigma': 1}, lambda mu, sigma, xi: -1 <= xi <= 1,
    loglik=-4)
add('sn', 'location-scale', {'xi': 0, 'omega': 1}, lambda xi, omega, alpha: True,
    loglik=-2*math.log(2*math.pi))
add('st', 'location-scale-df', {'xi': 0, 'omega': 1, 'nu': 1},
    lambda xi, omega, alpha, nu: True, loglik=-4*math.log(math.pi))
add('genbeta', 'power-product', {'shape2': 1, 'scale': 1},
    lambda shape1, shape2, shape3, scale:
    shape1 > 0 and shape3 > 0 and math.isclose(shape1*shape3, 1/math.log(2), rel_tol=1e-9),
    x=.5, loglik=4*math.log(2/(math.e*math.log(2))),
    witness_key=lambda shape1, **p: shape1)


for shape in (1, 2):
    width = 2/shape
    add('tlambda', 'uniform-%d' % shape, {'sigma': 2, 'lambda': shape},
        lambda mu, width=width, **p: -width <= mu <= width,
        loglik=-4*math.log(2*width))
add('tlambda', 'scale', {'sigma': 2},
    lambda mu, **p: p['lambda'] == 1 and -2 <= mu <= 2, loglik=-4*math.log(4))
# A covering uniform beats every other free shape, on nonconstant data too.
for shape in (None, 1, 2):
    width = 3/(shape or 1)
    add('tlambda', 'covering-uniform-%s' % (shape or 'free'),
        {'sigma': 3} | ({'lambda': shape} if shape else {}),
        lambda mu, width=width, shape=shape, **p:
        p['lambda'] == (shape or 1) and 1-width <= mu <= width,
        data=(0., .5, 1.), loglik=-3*math.log(2*width), certified=True)
add('tlambda', 'support-contacts', {'sigma': 3, 'lambda': 1.5},
    lambda mu, **p: mu in (-2, 2), loglik=-4*math.log(3))

add('tlambda', 'rounded-contacts', {'sigma': 1, 'lambda': 1.5},
    lambda mu, **p: math.isclose(abs(mu), 2/3, rel_tol=1e-14))
add('tlambda', 'rounded-uniform', {'sigma': .2, 'lambda': 1},
    lambda mu, **p: math.isclose(abs(mu-.5), .2) or abs(mu-.5) < .2,
    x=.5, loglik=-4*math.log(.4))


def sged_at_held_mean():
    """The two reciprocal peaks for the centered, variance-one shape 9/4."""
    import mpmath as mp

    with mp.workdps(70):
        nu = mp.mpf(9)/4
        g1, g2, g3 = (mp.gamma(i/nu) for i in (1, 2, 3))
        a = 1 - g2*g2/(g1*g3)
        c = (g2/g1)**nu
        target = (4*a - 1)/(2*nu*c)
        u = mp.findroot(lambda u: u**(nu-2)*(2-u)*(1-u+a*u*u)-target,
                        (mp.mpf('.0008'), mp.mpf('.001')))
        xi = 1/mp.sqrt(1-u)
        normalizer = mp.log(nu/(2*g1*mp.sqrt(g1/g3)))
        log_density = normalizer + mp.log1p(-u+a*u*u)/2 - mp.log1p(-u/2) - c*u**nu
        return float(xi), float(1/xi), float(4*log_density)


_SGED_XI, _SGED_INV_XI, _SGED_LL = sged_at_held_mean()
add('sged', 'reciprocal-skews', {'mean': 0, 'sd': 1, 'nu': 2.25},
    lambda mean, sd, nu, xi: xi > 0 and
    math.isclose(max(xi, 1/xi), _SGED_XI, rel_tol=1e-9), loglik=_SGED_LL,
    witness_key=lambda xi, **p: xi > 1)


def triang_member(a, b, c, points):
    return any(c == mode and math.isclose(a, lo, rel_tol=1e-9, abs_tol=1e-12)
               and math.isclose(b, hi, rel_tol=1e-9, abs_tol=1e-12)
               for lo, hi, mode in points)


add('triang', 'free', {}, lambda a, b, c: triang_member(a, b, c, ((0, 1.5, 0), (-.5, 1, 1))),
    data=(0., 1.), loglik=math.log(16/27), witness_key=lambda c, **p: c)
add('triang', 'held-endpoints', {'a': 0, 'b': 1}, lambda a, b, c: c in (.25, .75),
    data=(.25, .75), loglik=math.log(4/3), witness_key=lambda c, **p: c)


def triang_three_knots(data):
    """Free extreme modes for this reflected three-knot fixture."""
    lo, midpoint, hi = sorted(set(data))
    extreme, center = data.count(lo), data.count(midpoint)
    n = len(data)
    # At the mode lo the likelihood in reciprocal right width q has
    # score n/q - center/(2-q) - extreme/(1-q).
    with decimal.localcontext() as ctx:
        ctx.prec = 70
        a, b, c = map(decimal.Decimal, (n+extreme+center, 3*n+2*extreme+center, 2*n))
        q = (b-(b*b-4*a*c).sqrt())/(2*a)
        width = (decimal.Decimal(hi)-decimal.Decimal(lo))/q
        likelihood = (n*(decimal.Decimal(2)/width).ln() + center*(1-q/2).ln()
                      + extreme*(1-q).ln())
        return float(decimal.Decimal(hi)-width), float(decimal.Decimal(lo)+width), float(likelihood)


_TRIANG_THREE = (0., 0., 0., .5, 1., 1., 1.)
_TRIANG_LEFT, _TRIANG_RIGHT, _TRIANG_LL = triang_three_knots(_TRIANG_THREE)
add('triang', 'free-three-knots', {},
    lambda a, b, c: triang_member(a, b, c, ((0., _TRIANG_RIGHT, 0.), (_TRIANG_LEFT, 1., 1.))),
    data=_TRIANG_THREE, loglik=_TRIANG_LL, certified=True)

add('laplace', 'median', {},
    lambda mu, sigma: -1 <= mu <= 1 and sigma == 1,
    data=(-1., 1.), loglik=-2*(1+math.log(2)), certified=True)
add('laplace', 'held-scale-median', {'sigma': 2},
    lambda mu, sigma: -1 <= mu <= 1,
    data=(-1., 1.), loglik=-1-2*math.log(4), certified=True)
_dlaplace_scale = 1/(math.sqrt(2)+1)
add('dlaplace', 'median-lattice', {},
    lambda location, scale: integer(location, 0, 2) and scale == _dlaplace_scale,
    data=(0, 2), loglik=2*math.log(_dlaplace_scale*(1-_dlaplace_scale)/(1+_dlaplace_scale)),
    certified=True)
add('ged', 'laplace-median', {'nu': 1, 'sd': 1},
    lambda mean, sd, nu: -1 <= mean <= 1,
    data=(-1., 1.), loglik=-math.log(2)-2*math.sqrt(2), certified=True)
add('ged', 'subunit-knots', {'nu': .5, 'sd': 1},
    lambda mean, sd, nu: mean in (-1, 1),
    data=(-1., 1.), loglik=2*math.log(math.sqrt(120)/4)-math.sqrt(2*math.sqrt(120)),
    certified=True)
add('fatigue', 'reciprocal-scales', {'alpha': 3, 'mu': 1},
    lambda alpha, beta, mu: beta > 0 and math.isclose(beta+4/beta, 14, rel_tol=1e-9),
    x=3, loglik=4*(math.log(1/(4*math.sqrt(2*math.pi)))-5/18))


def std_balanced_pair(data, sd):
    """High-precision profile over the off-center location extrema."""
    import mpmath as mp

    with mp.workdps(70):
        low, high = mp.mpf(min(data)), mp.mpf(max(data))
        radius = (high-low)/2
        z = radius/sd
        lo, hi = mp.mpf(0), mp.mpf(1)
        for _ in range(230):
            t = (lo+hi)/2
            derivative = 2*(mp.digamma((t+3)/2)-mp.digamma((t+2)/2))+1+1/t-mp.log(4*z*z/t)
            if derivative > 0:
                lo = t
            else:
                hi = t
        t = (lo+hi)/2
        nu = t+2
        center = (low+high)/2
        delta = mp.sqrt(radius**2-t*sd**2)
        constant = mp.loggamma((nu+1)/2)-mp.loggamma(nu/2)-mp.log(mp.pi)/2
        profile = constant-mp.log(t*sd**2)/2-(nu+1)*mp.log(4*z*z/t)/4
        return float(center-delta), float(center+delta), float(nu), float(len(data)*profile)


_STD_PAIR = (-100., 100.)
_STD_LL = std_balanced_pair(_STD_PAIR, 1)[-1]
add('std', 'held-sd-reflection', {'sd': 1},
    lambda mean, sd, nu: 99 < abs(mean) < 100 and 2 < nu < 3,
    data=_STD_PAIR, loglik=_STD_LL, certified=True)


# Historical route IDs are the source-table keys, before the snapshot adds
# the public base name and modifier configuration to each record.
patterns('zib', lambda size, prob, pi: integer(size) and probability(prob) and probability(pi)
         and (size == 0 or prob == 0 or pi == 1), (
    ('free', {}, False), ('pi-one', {'pi': 1}, False), ('pi', {'pi': .5}, False),
    ('size-zero', {'size': 0}, False), ('prob-zero', {'prob': 0}, False),
    ('size', {'size': 3}, False), ('prob', {'prob': .5}, False),
    ('size-prob', {'size': 3, 'prob': .5}, True),
))
add('zib', 'bernoulli-product', {'size': 1},
    lambda size, prob, pi: math.isclose(prob*(1-pi), 2/3),
    data=(0, 1, 1), loglik=math.log(1/3) + 2*math.log(2/3))
patterns('zinb', lambda size, prob, pi: size >= 0 and 0 < prob <= 1 and probability(pi)
         and (nb_zero(size, prob) or pi == 1), (
    ('free', {}, False), ('pi-one', {'pi': 1}, False), ('pi', {'pi': .5}, False),
    ('size-zero', {'size': 0}, False), ('prob-one', {'prob': 1}, False),
    ('size', {'size': 3}, False), ('prob', {'prob': .5}, False),
    ('size-prob', {'size': 3, 'prob': .5}, True),
))
patterns('zip', lambda **p: p['lambda'] > 0 and p['pi'] == 1, (
    ('free', {}, False), ('pi-one', {'pi': 1}, False), ('lambda', {'lambda': 1}, True),
))

HURDLES = {
    'zmpois': lambda **p: p['lambda'] >= 0,
    'zmgeom': lambda prob: 0 < prob <= 1,
    'zmlogarithmic': lambda prob: 0 <= prob < 1,
    'zmbinom': lambda size, prob: integer(size, 1) and probability(prob),
    'zmnbinom': lambda size, prob: size >= 0 and 0 < prob <= 1,
}
for family, base_domain in HURDLES.items():
    def hurdle_zero(p0, domain=base_domain, **base):
        return 0 < p0 <= 1 and domain(**base)

    add(family, 'free', {}, lambda p0, domain=base_domain, **base: p0 == 1 and domain(**base))
    add(family, 'p0-one', {'p0': 1}, hurdle_zero)
    add(family, 'p0-interior', {'p0': .5}, hurdle_zero, loglik=-4*math.log(2))

for family in ('zmbinom', 'zmnbinom'):
    def mixed_one(size, prob, p0, family=family):
        if family == 'zmbinom':
            return integer(size, 1) and probability(prob) and (size == 1 or prob == 0)
        return size >= 0 and prob == 1
    add(family, 'one-held-mass', {'p0': .4}, mixed_one, data=(0, 1, 1),
        loglik=math.log(.4) + 2*math.log1p(-.4))

for family in ('ztbinom', 'zmbinom'):
    for label, held, unique in (
        ('one', {}, False), ('size-one', {'size': 1}, False),
        ('prob-zero', {'prob': 0}, False), ('prob-half', {'prob': .5}, True),
    ):
        if family == 'ztbinom':
            def one(size, prob):
                return integer(size, 1) and probability(prob) and (size == 1 or prob == 0)
        else:
            def one(size, prob, p0):
                return p0 == 0 and integer(size, 1) and probability(prob) and (size == 1 or prob == 0)
        add(family, label, held, one, x=1, unique=unique)

for family in ('ztnbinom', 'zmnbinom'):
    for label, held in (('one', {}), ('prob-one', {'prob': 1})):
        if family == 'ztnbinom':
            def one(size, prob):
                return size >= 0 and prob == 1
        else:
            def one(size, prob, p0):
                return p0 == 0 and size >= 0 and prob == 1
        add(family, label, held, one, x=1)

# The window bounds are inputs to the modifier seam and do not appear in
# its returned coefficient vectors. Both parent atoms miss these windows.
add('tbinom', 'singleton-window', {'a': 2, 'b': 3, 'size': 12},
    lambda size, prob: 0 < prob < 1, x=3)
add('tbinom', 'singleton-window-free-size', {'a': 2, 'b': 3},
    lambda size, prob: integer(size, 3) and (0 < prob < 1 or (size == 3 and prob == 1)), x=3)
add('tpois', 'singleton-window', {'a': 2, 'b': 3},
    lambda **p: p['lambda'] > 0, x=3)
add('zipf', 'singleton-window', {'N': 1}, lambda s: True, x=1)
add('tbinom', 'singleton-window', {'a': -1, 'b': 0, 'size': 12},
    lambda size, prob: 0 <= prob < 1)
add('tbinom', 'singleton-window-free-size', {'a': -1, 'b': 0},
    lambda size, prob: integer(size) and probability(prob) and (size == 0 or prob < 1))
add('tpois', 'singleton-window', {'a': -1, 'b': 0}, lambda **p: p['lambda'] >= 0)


# The geometric and held-size negative-binomial windows have no retired
# alias in the frozen route snapshots. The bounds below are inclusive.
patterns('zigeom', lambda prob, pi: 0 < prob <= 1 and probability(pi) and
         (prob == 1 or pi == 1), (
    ('free', {}, False), ('prob-one', {'prob': 1}, False),
    ('pi-one', {'pi': 1}, False), ('prob-interior', {'prob': .5}, True),
))
for value in (0, 2):
    for family in ('geom-window', 'nbinom-window'):
        holds = {'a': value, 'b': value}
        if family == 'nbinom-window':
            holds['size'] = 3
        def window_member(prob, value=value, **params):
            return 0 < prob <= 1 if value == 0 else 0 < prob < 1
        add(family, 'singleton-window', holds, window_member, x=value)
add('nbinom-window', 'held-zero-size', {'a': -2, 'b': 3, 'size': 0},
    lambda size, prob: size == 0 and 0 < prob <= 1)


# Typed expectations. Their constants come from the sample and holds,
# independently of the fitter's returned representative or coefficients.
def axis(lower='-inf', upper='inf', closed=(False, False), integer=False):
    return dict(lower=lower, upper=upper, closed=list(closed), integer=integer)


def fixed_axis(value, integer=False):
    return axis(value, value, (True, True), integer)


def box(*axes, order=()):
    return dict(kind='box', axes=list(axes), order=[list(pair) for pair in order])


def points(*estimates):
    return dict(kind='points', points=[dict(estimate=list(x)) for x in estimates])


def count_relation(form, axes, driver, dependent, numerator, denominator, complement=None):
    piece = dict(kind='relation', form=form, axes=list(axes), driver=driver,
                 dependent=dependent, level=dict(numerator=str(numerator), denominator=str(denominator)))
    if complement is not None:
        piece['complement'] = complement
    return piece


def typed_count_expected(family, case):
    held = case.held
    x = case.data[0]
    if family == 'hyper':
        names = ('m', 'N', 'k')
        counts = axis(x, COUNT_MAX, (True, True), True)
        order = [(0, 1), (2, 1)]
        if len(set(case.data)) > 1:
            driver = 2 if 'm' in held else 0
            domain = axis(1, COUNT_MAX, (True, True), True)
            axes = [domain, domain, domain]
            axes[2 - driver] = fixed_axis(1, True)
            pieces = [count_relation('count_ratio', axes, driver, 1, sum(case.data), len(case.data))]
        elif case.loglik == 0:
            left = order + ([(1, 2)] if x else [])
            right = order + ([(1, 0)] if x else [])
            pieces = [box(fixed_axis(x, True), counts, counts, order=left),
                      box(counts, counts, fixed_axis(x, True), order=right)]
        else:
            # At the exact crossing the consecutive mass ratio is one.
            if 'N' not in held:
                # For N -> N+1 the literal ratio is
                # (N+1-m)(N+1-k) / ((N+1)(N+1-m-k+x)).
                upper = held['m'] * held['k'] // x
                pairs = [(held['m'], n, held['k']) for n in (upper - 1, upper)]
            elif 'm' not in held:
                upper = (held['N'] + 1) * x // held['k']
                pairs = [(m, held['N'], held['k']) for m in (upper - 1, upper)]
            else:
                upper = (held['N'] + 1) * x // held['m']
                pairs = [(held['m'], held['N'], k) for k in (upper - 1, upper)]
            pieces = [points(*pairs)]
    elif family in ('bbinom', 'cmb'):
        is_cmb = family == 'cmb'
        names = ('size', 'prob', 'nu') if is_cmb else ('size', 'alpha', 'beta')
        positive = axis(0)
        if case.loglik == 0:
            if not is_cmb:
                pieces = [box(fixed_axis(0, True), positive, positive)]
            elif x == 0:
                pieces = [box(fixed_axis(0, True), axis(0, 1, (True, True)), axis()),
                          box(axis(0, 10_000_000, (True, True), True), fixed_axis(0), axis())]
            else:
                pieces = [box(fixed_axis(x, True), fixed_axis(1), axis())]
        elif not is_cmb and held.get('size') == 1:
            pieces = [count_relation('part_over_sum', [fixed_axis(1, True), positive, positive],
                               1, 2, sum(case.data), len(case.data))]
        elif is_cmb and held.get('size') == 1:
            pieces = [box(fixed_axis(1, True), fixed_axis(held['prob']), axis())]
        else:
            # These fixture shapes give the exact adjacent crossing at 1 and 2.
            pieces = [points(*((size, held[names[1]], held[names[2]]) for size in (1, 2)))]
    elif family == 'cmp':
        names = ('lambda', 'nu')
        pieces = [box(fixed_axis(0), axis(0, 'inf', (True, False)))]
    elif family == 'pig':
        names = ('mean', 'shape')
        pieces = [box(axis(0), fixed_axis(0))]
    elif family == 'dweibull':
        names = ('shape1', 'shape2')
        pieces = [box(fixed_axis(held['shape1']), axis(0))]
    elif family in ('nbinom', 'zib', 'zinb', 'zip'):
        prob = axis(0, 1, (True, True))
        nbprob = axis(0, 1, (False, True))
        size = axis(0, 'inf', (True, False), family == 'zib')
        if family == 'nbinom':
            names = ('size', 'prob')
            pieces = [box(fixed_axis(0), nbprob), box(size, fixed_axis(1))]
        elif family == 'zip':
            names = ('lambda', 'pi')
            pieces = [box(axis(0), fixed_axis(1))]
        elif family == 'zib' and len(set(case.data)) > 1:
            names = ('size', 'prob', 'pi')
            pieces = [count_relation('product', [fixed_axis(1, True), axis(0, 1, (False, True)),
                                           axis(0, 1, (True, False))],
                               1, 2, sum(case.data), len(case.data), [False, True])]
        else:
            names = ('size', 'prob', 'pi')
            baseprob = prob if family == 'zib' else nbprob
            endpoint = 0 if family == 'zib' else 1
            pieces = [box(size, baseprob, fixed_axis(1)),
                      box(fixed_axis(0, family == 'zib'), baseprob, prob),
                      box(size, fixed_axis(endpoint), prob)]
    elif family in HURDLES or family in ('ztbinom', 'ztnbinom'):
        domains = {
            'zmpois': (('lambda',), (axis(0, 'inf', (True, False)),)),
            'zmgeom': (('prob',), (axis(0, 1, (False, True)),)),
            'zmlogarithmic': (('theta',), (axis(0, 1, (True, False)),)),
        }
        p0 = (fixed_axis(held.get('p0', float(x == 0))),) if family in HURDLES else ()
        if family in domains:
            names, domain = domains[family]
            pieces = [box(*domain, *p0)]
        elif family.endswith('nbinom'):
            names = ('size', 'prob')
            size = axis(0, 'inf', (True, False))
            prob = axis(0, 1, (False, True)) if x == 0 else fixed_axis(1)
            pieces = [box(size, prob, *p0)]
        else:
            names = ('size', 'prob')
            size = axis(1, 'inf', (True, False), True)
            prob = axis(0, 1, (True, True))
            pieces = ([box(size, prob, *p0)] if x == 0 else
                      [box(fixed_axis(1, True), prob, *p0), box(size, fixed_axis(0), *p0)])
        names += ('p0',) if p0 else ()
    elif family == 'zigeom':
        names = ('prob', 'pi')
        pieces = [box(fixed_axis(1), axis(0, 1, (True, True))),
                  box(axis(0, 1, (False, True)), fixed_axis(1))]
    elif family in ('geom-window', 'nbinom-window'):
        parent = (fixed_axis(held['size']),) if family.startswith('nbinom') else ()
        names = ('size', 'prob') if parent else ('prob',)
        # The p=1 parent atom is feasible exactly when zero is retained.
        pieces = [box(*parent, axis(0, 1, (False, held['a'] <= 0 <= held['b'])))]
    elif family in ('tbinom', 'tpois', 'zipf'):
        if family == 'tbinom':
            names = ('size', 'prob')
            pieces = [box(axis(x, 'inf', (True, False), True), axis(0, 1, (x == 0, False))),
                      box(fixed_axis(x, True), fixed_axis(1))]
        elif family == 'tpois':
            names = ('lambda',)
            pieces = [box(axis(0, 'inf', (x == 0, False)))]
        else:
            names = ('s',)
            pieces = [box(axis())]
    else:
        return None
    return dict(version=1, coordinates=list(names), pieces=pieces)


def typed_expected(family, case):
    count = typed_count_expected(family, case)
    if count is not None:
        return count
    held = case.held
    x = case.data[0]
    if family == 'binom':
        names = ('size', 'prob')
        if x == 0:
            pieces = [box(fixed_axis(0, True), axis(0, 1, (True, True))),
                      box(axis(0, 'inf', (True, False), True), fixed_axis(0))]
        elif 'prob' in held:
            upper = x / held['prob']
            pieces = [points((upper - 1, held['prob']), (upper, held['prob']))]
        else:
            pieces = [points((x, 1))]
    elif family == 'nhyper':
        names = ('m', 'N', 'r')
        count = axis(x, COUNT_MAX, (True, True), True)
        if all(t == x for t in case.data) and (x == 0 or case.loglik == 0):
            order = [(0, 1)] if x == 0 else [(0, 1), (1, 0)]
            pieces = [box(count, count, fixed_axis(x, True), order=order)]
        else:
            # The per-observation exact ratios at the crossing are one.
            if 'N' not in held:
                upper = held['m'] * x // held['r']
                pieces = [points((held['m'], upper - 1, held['r']), (held['m'], upper, held['r']))]
            elif 'm' not in held:
                upper = held['r'] * (held['N'] + 1) // x
                pieces = [points((upper - 1, held['N'], held['r']), (upper, held['N'], held['r']))]
            else:
                upper = 1 + x * held['m'] // (held['N'] + 1)
                pieces = [points((held['m'], held['N'], upper - 1), (held['m'], held['N'], upper))]
    elif family == 'gpd':
        names = ('mu', 'sigma', 'xi')
        sigma = held['sigma']
        pieces = [box(fixed_axis(x), fixed_axis(sigma), axis(-1, 'inf', (True, False))),
                  box(axis(x - sigma, x, (True, True)), fixed_axis(sigma), fixed_axis(-1))]
    elif family == 'cauchy':
        names = ('location', 'scale')
        lo, hi = min(case.data), max(case.data)
        radius, mid = (hi - lo) / 2, (hi + lo) / 2
        if 'scale' in held:
            from decimal import Decimal, localcontext
            with localcontext() as ctx:
                ctx.prec = 70
                delta = (Decimal(radius)**2 - Decimal(held['scale'])**2).sqrt()
                pieces = [points(*((float(Decimal(mid) + sign * delta), held['scale'])
                                   for sign in (-1, 1)))]
        else:
            pieces = [dict(kind='relation', form='semicircle', anchors=[lo, hi],
                           axes=[axis(lo, hi), axis(0)], driver=0, dependent=1)]
    elif family == 'gev':
        names = ('mu', 'sigma', 'xi')
        pieces = [box(fixed_axis(held['mu']), fixed_axis(held['sigma']),
                      axis(-1, 1, (True, True)))]
    elif family == 'gompertz':
        names = ('a', 'b')
        pieces = [box(fixed_axis(held['a']), axis(0))]
    elif family in ('sn', 'st'):
        names = ('xi', 'omega', 'alpha') + (('nu',) if family == 'st' else ())
        pieces = [box(*(fixed_axis(held[k]) if k in held else axis() for k in names))]
    elif family == 'ged' and held.get('nu', 1) < 1:
        names = ('mean', 'sd', 'nu')
        pieces = [points(*((v, held['sd'], held['nu']) for v in sorted(set(case.data))))]
    elif family in ('laplace', 'dlaplace', 'ged'):
        discrete = family == 'dlaplace'
        names = {'laplace': ('mu', 'sigma'), 'dlaplace': ('location', 'scale'),
                 'ged': ('mean', 'sd', 'nu')}[family]
        ordered = sorted(case.data)
        lo, hi = ordered[(len(ordered)-1)//2], ordered[len(ordered)//2]
        deviation = math.fsum(abs(v-hi) for v in ordered)/len(ordered)
        if names[1] in held:
            scale = fixed_axis(held[names[1]])
        else:
            if discrete:
                value = deviation/(math.hypot(1,deviation)+1)
            else:
                value = math.sqrt(2)*deviation if family == 'ged' else deviation
            scale = fixed_axis(value) | {'rounded': [True, True]}
        pieces = [box(axis(lo, hi, (True, True), discrete), scale,
                      *((fixed_axis(1),) if family == 'ged' else ()))]
    elif family == 'genbeta':
        names = ('shape1', 'shape2', 'shape3', 'scale')
        mean = math.fsum(math.log(held['scale']/v) for v in case.data)/len(case.data)
        pieces = [dict(kind='relation', form='product', driver=0, dependent=2,
                       axes=[axis(0), fixed_axis(1), axis(0), fixed_axis(held['scale'])],
                       complement=[False, False], level=1/mean, level_rounded=True)]
    elif family == 'tlambda':
        names = ('mu', 'sigma', 'lambda')
        sigma, shape = held['sigma'], held.get('lambda', 1)
        width = sigma/shape
        if shape in (1, 2):
            low, high = min(case.data), max(case.data)
            bounds = axis(high-width, low+width, (True, True))
            exact = Fraction(sigma)/Fraction(shape)
            rounded = [Fraction(bounds['lower']) != Fraction(high)-exact,
                       Fraction(bounds['upper']) != Fraction(low)+exact]
            if any(rounded):
                bounds['rounded'] = rounded
            pieces = [box(bounds, fixed_axis(sigma), fixed_axis(shape))]
        else:
            pieces = [points((x-width, sigma, shape), (x+width, sigma, shape))]
    elif family == 'triang':
        names = ('a', 'b', 'c')
        lo, hi = min(case.data), max(case.data)
        if 'a' in held:
            pieces = [points((held['a'], held['b'], lo), (held['a'], held['b'], hi))]
        elif len(set(case.data)) == 2:
            half_gap = (hi-lo)/2
            pieces = [points((lo, hi+half_gap, lo), (lo-half_gap, hi, hi))]
        else:
            left_end, right_end, _ = triang_three_knots(case.data)
            pieces = [points((lo, right_end, lo), (left_end, hi, hi))]
    elif family == 'sged':
        names = ('mean', 'sd', 'nu', 'xi')
        common = tuple(held[k] for k in names[:-1])
        pieces = [points((*common, _SGED_INV_XI), (*common, _SGED_XI))]
    elif family == 'std':
        names = ('mean', 'sd', 'nu')
        lo, hi, nu, _ = std_balanced_pair(case.data, held['sd'])
        pieces = [points((lo, held['sd'], nu), (hi, held['sd'], nu))]
    elif family == 'fatigue':
        names = ('alpha', 'beta', 'mu')
        with decimal.localcontext() as ctx:
            ctx.prec = 70
            alpha, mu = decimal.Decimal(held['alpha']), decimal.Decimal(held['mu'])
            z = (alpha + (alpha**2-4).sqrt())/2
            y = decimal.Decimal(x)-mu
            pieces = [points((float(alpha), float(y/z**2), float(mu)),
                             (float(alpha), float(y*z**2), float(mu)))]
    else:
        return None
    return dict(version=1, coordinates=list(names), pieces=pieces)


def cauchy_flat(location, scale):
    return 1 < location < 5 and scale > 0 and math.isclose(
        scale**2, (location - 1) * (5 - location), rel_tol=1e-12)


_cauchy_ll = -2 * math.log(16 * math.pi**2)
add('cauchy', 'semicircle', {}, cauchy_flat, data=(1., 1., 5., 5.),
    loglik=_cauchy_ll, certified=True)
add('cauchy', 'reflected', {'scale': 1.}, lambda location, scale: (
    scale == 1 and math.isclose(abs(location - 3), math.sqrt(3), rel_tol=1e-10)),
    data=(1., 1., 5., 5.), loglik=_cauchy_ll, certified=True)
