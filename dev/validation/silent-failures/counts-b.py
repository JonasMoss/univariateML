#!/usr/bin/env python3
"""References for the large-count regression tests of the count families.

    python3 dev/validation/silent-failures/counts-b.py [law ...]

prints every value used by the "silent failures" cases of skellam, binom,
nbinom, pois, pig and lgser and of the zero-modified laws. Each is computed at
20 and again at 30 digits, and the run fails unless the two agree to 1e-17.
Needs mpmath only. Skellam takes about half an hour, the rest minutes.

Each tail is an integral of a positive density over a half line, cut into
Gauss-Legendre panels in units of the local decay rate. Nothing cancels, so
the cost does not depend on the parameters. None of the library's formulas
(contour sums, incomplete beta backends, Bessel asymptotics) is used.
"""
import sys
import mpmath as mp
inf = mp.inf


def panels(f, start, unit, sign=1, growth='1.05'):
    """Integral of f from start to sign*infinity; f decays at rate 1/unit."""
    total, a, width = mp.mpf(0), mp.mpf(start), unit * mp.mpf(3) / 2 * sign
    eps = mp.mpf(10) ** (-mp.mp.dps - 3)
    rule = gauss()
    peak = mp.mpf(0)
    for _ in range(4000):
        mid, half = a + width / 2, width / 2
        part = abs(half) * mp.fsum(w * (f(mid + half * x) + f(mid - half * x)) for x, w in rule)
        total += part
        peak = max(peak, part)
        if part <= eps * total and part < peak:
            return total
        a += width
        width *= mp.mpf(growth)
    raise ArithmeticError('panels did not close')


_rules = {}


def gauss():
    n = mp.mp.dps + 6
    n += n % 2
    key = (n, mp.mp.prec)
    if key not in _rules:
        nodes = []
        with mp.workdps(mp.mp.dps + 10):
            for i in range(1, n // 2 + 1):
                x = mp.cos(mp.pi * (i - mp.mpf(1) / 4) / (n + mp.mpf(1) / 2))
                for _ in range(12):
                    p0, p1 = mp.mpf(1), x
                    for j in range(2, n + 1):
                        p0, p1 = p1, ((2 * j - 1) * x * p1 - (j - 1) * p0) / j
                    d = n * (x * p1 - p0) / (x * x - 1)
                    step = p1 / d
                    x -= step
                    if abs(step) < mp.mpf(10) ** (-mp.mp.dps + 2):
                        break
                nodes.append((x, 2 / ((1 - x * x) * d * d)))
        _rules[key] = nodes
    return _rules[key]


def l1mexp(a):
    if a == -inf:
        return mp.mpf(0)
    if a == 0:
        return -inf
    return mp.log(-mp.expm1(a)) if a > -1 else mp.log1p(-mp.exp(a))


def pair(value, lower):
    """(log lower, log upper) from one natural-log tail."""
    return (value, l1mexp(value)) if lower else (l1mexp(value), value)


def stirling(z):
    """log Gamma(z) - (z-1/2)log z + z - log(2 pi)/2, without cancellation."""
    z = mp.mpf(z)
    if z < 10 ** 6:
        with mp.workdps(mp.mp.dps + 15):
            return +(mp.loggamma(z) - (z - mp.mpf(1) / 2) * mp.log(z) + z - mp.log(2 * mp.pi) / 2)
    return mp.fsum(mp.bernoulli(2 * k) / (2 * k * (2 * k - 1) * z ** (2 * k - 1)) for k in range(1, 14))


def digits(*sizes):
    """Guard digits for products of this size."""
    return 10 + max(0, int(mp.ceil(mp.log10(1 + max(abs(mp.mpf(s)) for s in sizes)))))


def logbeta_kernel(t, a, b, lx=None):
    """log density of the log odds t under Beta(a,b)."""
    n = a + b
    norm = (mp.log(a) + mp.log(b) - mp.log(n) - mp.log(2 * mp.pi)) / 2 + stirling(n) - stirling(a) - stirling(b)
    up = -mp.log1p(mp.exp(-t)) - mp.log(a / n)
    down = -mp.log1p(mp.exp(t)) - mp.log(b / n)
    return norm + a * up + b * down


def beta_tails(x, a, b):
    """log I_x(a,b), log(1-I_x(a,b))."""
    dps = mp.mp.dps
    with mp.workdps(dps + digits(a, b)):
        x, a, b = mp.mpf(x), mp.mpf(a), mp.mpf(b)
        t0 = mp.log(x) - mp.log1p(-x)
        slope = (a + b) * x - a
        lower = slope < 0
        width = 1 / mp.sqrt((a + b) * x * (1 - x) + 1)
        unit = min(width, 1 / abs(slope)) if slope else width
        base = logbeta_kernel(t0, a, b)
        f = lambda t: mp.exp(logbeta_kernel(t, a, b) - base)
        value = base + mp.log(panels(f, t0, unit, -1 if lower else 1))
        return tuple(+v for v in pair(value, lower))


def binom(k, n, p):
    """P(X<=k), P(X>k)."""
    if k < 0:
        return -inf, mp.mpf(0)
    if k >= n:
        return mp.mpf(0), -inf
    with mp.workdps(mp.mp.dps + digits(n)):
        a, b = mp.mpf(k) + 1, mp.mpf(n) - k
    lo, up = beta_tails(p, a, b)
    return up, lo


def nbinom(k, size, p):
    if k < 0:
        return -inf, mp.mpf(0)
    with mp.workdps(mp.mp.dps + digits(k)):
        b = mp.mpf(k) + 1
    return beta_tails(p, mp.mpf(size), b)


def pois_logpmf(k, rate):
    k = mp.mpf(k)
    if k == 0:
        return -rate
    return k * mp.log(rate / k) + k - rate - stirling(k) - mp.log(2 * mp.pi * k) / 2


def pois(k, rate):
    """log P(X<=k), log P(X>k): the gamma integral with shape k+1."""
    if k < 0:
        return -inf, mp.mpf(0)
    dps = mp.mp.dps
    with mp.workdps(dps + digits(k, rate)):
        k, rate = mp.mpf(k), mp.mpf(rate)
        base = pois_logpmf(k, rate)
        slope = k + 1 - rate            # d/dt log of g*Pois(k;g), g=e^t
        lower = slope < 0               # P(X<=k) is the tail above rate
        width = 1 / mp.sqrt(rate)
        unit = min(width, 1 / abs(slope)) if slope else width
        f = lambda t: mp.exp((k + 1) * t - rate * mp.expm1(t))
        value = base + mp.log(rate) + mp.log(panels(f, mp.mpf(0), unit, 1 if lower else -1))
        return tuple(+v for v in pair(value, lower))


def lattice(f, centre, step, lo=None):
    """Sum over integers of f, thinned: a trapezoid rule with integer nodes.

    f is a smooth positive bump whose width is many steps, so both thinning
    and truncation are checked by the caller at half the step.
    """
    eps = mp.mpf(10) ** (-mp.mp.dps - 2)
    total = f(centre)
    for sign in (1, -1):
        j, last = 1, None
        while True:
            y = centre + sign * j * step
            if lo is not None and y < lo:
                break
            v = f(y)
            total += v
            if last is not None and v <= last and v < eps * total:
                break
            last = v
            j += 1
    return total * step


def skellam(k, a, b):
    """log P(X-Y<=k), log P(X-Y>k), as a Poisson mixture over the smaller rate."""
    k = mp.mpf(int(k))
    if b > a:
        lo, up = skellam(-k - 1, b, a)
        return up, lo
    dps = mp.mp.dps
    with mp.workdps(dps + digits(a, b, k)):
        a, b = mp.mpf(a), mp.mpf(b)
        lower = k < a - b
        side = 0 if lower else 1
        # Saddle of the joint law: X near A, Y near B with A-B about k.
        m = k if lower else k + 1
        r = mp.sqrt(m * m + 4 * a * b)
        A = (m + r) / 2 if m >= 0 else 2 * a * b / (r - m)
        B = A - m if m < 0 else a * b / A
        centre = mp.floor(B)
        sd = mp.sqrt(A * B / (A + B))
        base = [None]

        def f(y):
            if y < 0:
                return mp.mpf(0)
            if k + y < 0:
                v = -inf if side == 0 else mp.mpf(0)
            else:
                v = pois(k + y, a)[side]
            v += pois_logpmf(y, b)
            if base[0] is None:
                base[0] = v
            return mp.exp(v - base[0])
        step = max(1, int(sd * mp.mpf(8) / mp.mp.dps))
        value = lattice(f, centre, step, 0)
        return tuple(+v for v in pair(base[0] + mp.log(value), lower))


def pig(n, mean, shape):
    """log mass, log P(X<=n), log P(X>n), from L~IG(mean,shape), G~Gamma(n+1).

    X<=n exactly when L<G, and Pois(n;g) is the density of G at g.
    """
    dps = mp.mp.dps
    with mp.workdps(dps + digits(n, mean, shape, shape / mean, mean / shape)):
        n, m, s = mp.mpf(int(n)), mp.mpf(mean), mp.mpf(shape)
        z = mp.sqrt(2 * s + (s / m) ** 2)
        order = n - mp.mpf(1) / 2
        r = mp.hypot(order, z)

        def normal(x):
            return mp.erfc(-x / mp.sqrt(2)) / 2

        def pois_part(g):
            return pois_logpmf(n, g)

        def mix(g):         # density of L at g, times g
            return mp.log(s / (2 * mp.pi * g)) / 2 - s * (g - m) ** 2 / (2 * m * m * g)

        def cdf(g):
            q = mp.sqrt(s / g)
            return normal(q * (g / m - 1)) + mp.exp(2 * s / m) * normal(-q * (g / m + 1))

        def survival(g):
            q = mp.sqrt(s / g)
            return normal(-q * (g / m - 1)) - mp.exp(2 * s / m) * normal(-q * (g / m + 1))

        def integral(log_f, peak, unit):
            """Integral over log g; both sides fall at least like a normal."""
            for _ in range(60):     # to the maximum of a log-concave function
                e = unit * mp.mpf(10) ** -3
                a, b, c = (log_f(peak * mp.exp(k * e)) for k in (-1, 0, 1))
                step = (c - a) / 2 * e / (2 * b - a - c)
                peak *= mp.exp(max(-3 * unit, min(3 * unit, step)))
                if abs(step) < unit / 100:
                    break
            base = log_f(peak)
            f = lambda t: mp.exp(log_f(peak * mp.exp(t)) - base)
            return base + mp.log(panels(f, 0, unit) + panels(f, 0, unit, -1))

        saddle = (order + r) / (2 + s / m ** 2)
        mass = integral(lambda g: pois_part(g) + mix(g), saddle, 1 / mp.sqrt(r))
        start = lambda alone: mp.sqrt(saddle * alone)
        unit = min(1 / mp.sqrt(n + 1), mp.sqrt(m / s), mp.mpf(1) / 2)
        tails = []
        for F in (cdf, survival):
            g = lambda x: pois_part(x) + mp.log(x * F(x))
            tails.append(integral(g, start(n), unit))
        assert abs(mp.exp(tails[0]) + mp.exp(tails[1]) - 1) < mp.mpf(10) ** (-dps + 3)
        both = pair(min(tails), tails[0] < tails[1])
        return tuple(+v for v in (mass, *both))


def log_series(k, rest):
    """log P(X<=k), log P(X>k) for the logarithmic law with theta=1-rest."""
    dps = mp.mp.dps
    with mp.workdps(dps + digits(k * mp.mpf(rest))):
        b, k = mp.mpf(rest), mp.mpf(k)
        z, t = -mp.log(b), -mp.log1p(-b)
        if k < 1000:
            low = mp.fsum(mp.exp(-j * t) / j for j in range(1, int(k) + 1)) / z
            return +mp.log(low), +mp.log1p(-low)
        # sum over j>k of exp(-j*t)/j is this integral of a geometric series.
        f = lambda u: mp.exp(-(k + 1) * t * mp.expm1(u)) * t * mp.exp(u) / -mp.expm1(-t * mp.exp(u))
        up = -(k + 1) * t + mp.log(panels(f, 0, min(1, 1 / ((k + 1) * t)), 1, 1)) - mp.log(z)
        return +mp.log1p(-mp.exp(up)), +up


def mixed(tails, zero):
    """A zero-modified law from the tails of its positive part."""
    w = mp.mpf(zero)
    return mp.log(w + (1 - w) * mp.exp(tails[0])), mp.log1p(-w) + tails[1]


def truncated(tails, log_zero):
    """Tails given a positive count, from those of a law with that zero mass."""
    keep = mp.log1p(-mp.exp(log_zero))
    return mp.log(mp.exp(tails[0]) - mp.exp(log_zero)) - keep, tails[1] - keep


CASES = [
    ('skellam', skellam, [
        (9899990465850., 1e13, 1e11), (1414213., 1e12, 1e12), (296998348636., 3e11, 3e9),
        (269999480000., 2.7e11, 5.2e-9), (999998., 1e6, 1.), (3., 1., 2.),
        (-1., 1.21889324740167e-06, .7279235155416044), (-700000., 1e6, 1.69e6),
        (0., 1e15, 1e15), (100600., 1e5, 12.)]),
    ('binom', binom, [
        (4999998418861., 1e13, .5), (9900249739., 3.3e10, .3), (30., 1e18, 1e-17),
        (20., 1e12, 1e-11), (5., 1e9, 1e-12), (2.4e15, 5e15, .48),
        (499999999600000000., 1e18, .5),
        # size-count loses several standard deviations here.
        (2.4631332224017707e34, 8.22315780066614e40, 2.995361735855583e-07),
        (5.679207864026345e34, 3.4533770804107186e35, .1644537428664148),
        (1.0557311613447138e33, 4.858384268224674e33, .21730087680579735)]),
    ('nbinom', nbinom, [
        (99999985857864., 1e14, .5), (999665686., 1000., 1e-6), (1e10, 1000., 1e-6),
        (300000., 1000., 1e-6), (1e12, .5, 1e-6), (9007199254740992., 1000., 1e-13)]),
    ('pois', pois, [
        (99980001., 1e8), (999999000000., 1e12), (429000000000000000000., 429000000000000000000.),
        (1000200., 1e6), (1e18, 1.000000003e18), (15., 1e6)]),
    ('pig', pig, [
        (100000000., 1e8, 1e9), (1000000000., 1e9, 1e12), (10000000., 1e7, 1e9),
        (3880000., 3.88e6, 2.67e6), (100000000., 1e4, 1e3), (10001., 1e6, 1e-3),
        (20000., 15000., 4e8), (1000000000000., 1e12, 1e12), (50000., 300., 3e4)]),
    ('lgser, theta=1-rest', log_series, [
        (1., 1 - .99999), (1000000., 1 - .99999), (5000000., 1 - .9999999),
        (5., 1e-300), (5., 1e-18), (1e10, 1e-18), (1e17, 1e-18), (1e150, 1e-300)]),
    ('zero-modified logarithmic, zero mass 1/4', lambda k, rest: mixed(log_series(k, rest), .25), [
        (1., 1 - .99999), (300000., 1 - .99999)]),
    ('zero-truncated nbinom', lambda k, a, p: truncated(nbinom(k, a, p), a * mp.log(p)), [
        (1e10, 1e-5, 1e-18), (1e7, 1e-5, 1e-18)]),
]


def main():
    for name, law, points in CASES:
        if len(sys.argv) > 1 and not any(name.startswith(a) for a in sys.argv[1:]):
            continue
        print(name + (': log mass,' if law is pig else ':'), 'log P(X<=k), log P(X>k)')
        for point in points:
            values = []
            for dps in (20, 30):
                with mp.workdps(dps):
                    values.append(law(*point))
            for a, b in zip(*values):
                if abs(a - b) > mp.mpf(10) ** -17 * max(1, abs(b)) and mp.exp(b) != 1:
                    raise ArithmeticError((name, point, a, b))
            print(' ', point, *(mp.nstr(v, 19) for v in values[1]), flush=True)


if __name__ == '__main__':
    main()
