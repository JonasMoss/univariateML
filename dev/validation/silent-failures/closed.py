#!/usr/bin/env python3
"""References for univariateML-cpp/tests/test_closed_tails.cpp.

Log densities, both log tails and some quantiles of families with elementary
formulas, at points where a double evaluation used to overflow, underflow or
cancel, and at points around them. Every value comes from the definition of
the law in exact binary64 inputs, without rearrangement: the precision simply
exceeds the cancellation. The skew Student tail is the textbook angular
integral by tanh-sinh quadrature. Quantiles bisect the same tails. Each value
is computed at DIGITS[law] and again at half as many digits more, and the two
must agree to 20 digits.

  python3 dev/validation/silent-failures/closed.py          # rewrite the .inc
  python3 dev/validation/silent-failures/closed.py --check  # compare only
"""
import pathlib
import sys

from mpmath import mp, mpf

ROOT = pathlib.Path(__file__).resolve().parents[3]
TARGET = ROOT / 'univariateML-cpp/tests/closed_tails_reference.inc'
INF = mp.inf
DIGITS = {'st': 40, 'sged': 60, 'huber': 700, 'tlambda': 700, 'bhatt': 1300}


def log(v):
    return mp.log(v) if v > 0 else -INF


def other(tail):
    if tail in (0, -INF):
        return -INF if tail == 0 else mpf(0)
    return mp.log(-mp.expm1(tail)) if tail > -1 else mp.log1p(-mp.exp(tail))


def hazard(density, h):
    """From log(-dS/dx/S) and the cumulative hazard h=-log S."""
    return density - h, other(-h), -h


def power(v, exponent):
    """v**exponent, zero or infinite outside any useful range."""
    e = exponent * mp.log(v)
    return mpf(0) if e < -mpf(10)**7 else INF if e > mpf(10)**7 else mp.exp(e)


def gev(x, mu, s, xi):
    v = 1 + xi * (x - mu) / s
    if v <= 0:
        return (-INF, -INF, mpf(0)) if xi > 0 else (-INF, mpf(0), -INF)
    h = power(v, -1 / xi)
    if h == 0:   # the upper tail is h itself
        return -mp.log(s) - (1 + 1 / xi) * mp.log(v), mpf(0), -mp.log(v) / xi
    return -mp.log(s) - (1 + 1 / xi) * mp.log(v) - h, -h, other(-h)


def gpd(x, mu, s, xi):
    v = 1 + xi * (x - mu) / s
    if x < mu:
        return -INF, -INF, mpf(0)
    if v <= 0:
        return -INF, mpf(0), -INF
    return hazard(-mp.log(s) - mp.log(v), mp.log(v) / xi)


def pareto4(x, a, b, s, m):
    y = (x - m) / s
    z = b * mp.log(y)
    base = mp.log1p(mp.exp(z)) if z < 10**7 else z
    return hazard(mp.log(a * b / s) + (b - 1) * mp.log(y) - base, a * base)


def pareto2(x, a, s, m):
    return pareto4(x, a, mpf(1), s, m)


def triang(x, a, b, c):
    if x <= c and c > a:
        f, p = 2 * (x - a) / ((b - a) * (c - a)), (x - a)**2 / ((b - a) * (c - a))
    else:
        f, p = 2 * (b - x) / ((b - a) * (b - c)), 1 - (b - x)**2 / ((b - a) * (b - c))
    return log(f), log(p), log(1 - p)


def huber(x, mu, s, e):
    z = abs(x - mu) / s
    core = lambda t: mp.sqrt(mp.pi / 2) * mp.erf(t / mp.sqrt(2))
    edge = -e * e / 2 - mp.log(e)
    total = mp.log(2 * core(e) + 2 * mp.exp(edge))
    if z >= e:
        loss = e * (z - e / 2)
        tail = -loss - mp.log(e) - total
    else:
        loss = z * z / 2
        tail = mp.log(core(e) - core(z) + mp.exp(edge)) - total
    return symmetric(-loss - total - mp.log(s), tail, x < mu)


def symmetric(density, tail, negative):
    return (density, tail, other(tail)) if negative else (density, other(tail), tail)


def expweibull(x, s, b, c):
    h = power(x / s, b)
    lower = c * other(-h)
    return mp.log(b * c / x) + mp.log(h) - h + (c - 1) * other(-h), lower, other(lower)


def kumar(x, a, b):
    lx = a * mp.log(x)
    upper = b * other(lx)
    return mp.log(a * b / x) + lx + (b - 1) * other(lx), other(upper), upper


def tlambda(x, mu, s, k):
    """Solves |Q(u)|=|x-mu|/s for the smaller tail u=exp(-t)."""
    z = abs(x - mu) / s
    def q(t):
        return (power(-mp.expm1(-t), k) - mp.exp(-k * t)) / k if k else t + mp.log(-mp.expm1(-t))
    # log(t-log 2) covers both a tiny z and a tail as small as exp(-1e300).
    low, high = mpf(-mp.dps) * mpf('.8'), mpf(700)
    for _ in range(int(mp.prec) + 12):
        mid = (low + high) / 2
        t = mp.log(2) + mp.exp(mid)
        # A huge -k*t decides the side by itself.
        above = k < 0 and -k * t > mpf(10)**7 or q(t) > z
        low, high = (low, mid) if above else (mid, high)
    t = mp.log(2) + mp.exp(low) if z else mp.log(2)
    # log(v^(k-1)+u^(k-1)), from the larger power
    first, second = (k - 1) * mp.log(-mp.expm1(-t)), -(k - 1) * t
    slope = max(first, second) + mp.log1p(mp.exp(-abs(first - second)))
    return symmetric(-mp.log(s) - slope, -t, x < mu)


def normal_tail(z):
    return mp.erfc(z / mp.sqrt(2)) / 2


def logitnorm(x, mu, s):
    z = (mp.log(x / (1 - x)) - mu) / s
    density = -z * z / 2 - mp.log(2 * mp.pi) / 2 - mp.log(s * x * (1 - x))
    if abs(z) > mpf(10)**4:   # beyond the exponent range of erfc
        term = total = mpf(1)
        for j in range(1, 30):
            term *= -(2 * j - 1) / (z * z)
            total += term
        tail = -z * z / 2 - mp.log(abs(z)) - mp.log(2 * mp.pi) / 2 + mp.log(total)
    else:
        tail = mp.log(normal_tail(abs(z)))
    return symmetric(density, tail, z < 0)


def bhatt(x, mu, s, a):
    """The mean of a normal density over [mu-a,mu+a]."""
    z, b = abs(x - mu) / s, a / s
    loss = lambda u: mp.exp(-u * u / 2) / mp.sqrt(2 * mp.pi) - u * normal_tail(u)
    if z - b < -10**4:   # nothing of the near edge is left
        return symmetric(-mp.log(2 * a), mp.log((b - z) / (2 * b)), x < mu)
    if z - b > 10**4:   # only a quantile bracket gets here
        return symmetric(-INF, -INF, x < mu)
    density = (normal_tail(z - b) - normal_tail(z + b)) / (2 * a)
    return symmetric(mp.log(density), mp.log((loss(z - b) - loss(z + b)) / (2 * b)), x < mu)


def st(x, xi, omega, alpha, nu):
    z = (x - xi) / omega
    negative = alpha < 0
    if negative:
        z, alpha = -z, -alpha
    t, edge = abs(z), mp.atan2(1, alpha)
    base = -nu / 2 * mp.log1p(t * t * (1 + alpha**2) / nu)
    # P(X<-t)=int_0^edge (1+t^2/(nu*sin^2))^(-nu/2)/pi, peaked at the edge.
    f = lambda r: mp.exp(-nu / 2 * mp.log1p(t * t / nu / mp.sin(edge * (1 - r))**2) - base) if r < 1 else mpf(0)
    cuts = [mpf(0)] + [mpf(10)**-j for j in range(12, 0, -1)] + [mpf('.3'), mpf('.6'), mpf('.9'), mpf('.99'), mpf(1)]
    thin = base + mp.log(edge * mp.quad(f, cuts) / mp.pi)
    if z <= 0:
        lower, upper = thin, other(thin)
    else:
        w = 1 / (1 + t * t / nu)
        # The central Student mass and the two-sided tail, each by itself.
        if nu < 10**4:
            central = mp.betainc(mpf(1) / 2, nu / 2, 0, 1 - w, regularized=True)
            wide = mp.betainc(nu / 2, mpf(1) / 2, 0, w, regularized=True)
        else:
            central, wide = student_centre(t, nu), 2 * student_lower(-t, nu)
        upper = mp.log(wide - mp.exp(thin))
        lower = mp.log(central + mp.exp(thin))
    h = alpha * z * mp.sqrt((nu + 1) / (nu + z * z))
    skew = student_lower(h, nu + 1)
    density = (mp.log(2 / omega) + mp.loggamma((nu + 1) / 2) - mp.loggamma(nu / 2) - mp.log(nu * mp.pi) / 2
               - (nu + 1) / 2 * mp.log1p(z * z / nu) + mp.log(skew))
    return (density, upper, lower) if negative else (density, lower, upper)


def student_density(nu):
    c = mp.exp(mp.loggamma((nu + 1) / 2) - mp.loggamma(nu / 2)) / mp.sqrt(nu * mp.pi)
    return lambda y: c * mp.exp(-(nu + 1) / 2 * mp.log1p(y * y / nu))


def student_centre(t, nu):
    return 2 * mp.quad(student_density(nu), [t * j / 8 for j in range(9)])


def student_lower(h, nu):
    if h < 0 and nu < 10**4:
        return mp.betainc(nu / 2, mpf(1) / 2, 0, nu / (nu + h * h), regularized=True) / 2
    if h < 0:   # panels in units of the decay length
        f, scale = student_density(nu), min(1, (nu + h * h) / (nu + 1) / -h)
        return mp.quad(f, [-INF] + [h - scale * 2**j for j in range(12, -3, -1)] + [h])
    return 1 - student_lower(-h, nu) if h else mpf(1) / 2


def sged(x, mean, sd, nu, xi):
    """A GED of unit variance, skewed by xi and standardized again."""
    g1, g2, g3 = (mp.gamma(k / nu) for k in (1, 2, 3))
    m = g2 / mp.sqrt(g1 * g3)
    shift = m * (xi - 1 / xi)
    scale = mp.sqrt((1 - m * m) * (xi**2 + xi**-2) + 2 * m * m - 1)
    z = (x - mean) / sd * scale + shift
    side = xi if z >= 0 else 1 / xi
    cost = power(abs(z) / side * mp.sqrt(g3 / g1), nu)
    weight = 2 / (xi + 1 / xi)
    density = mp.log(weight * scale / sd * nu / 2 * mp.sqrt(g3 / g1) / g1) - cost
    tail = mp.log(weight * side / 2 * mp.gammainc(1 / nu, cost, INF, regularized=True))
    return symmetric(density, tail, z < 0)


LAWS = [gev, gpd, pareto4, pareto2, triang, huber, expweibull, kumar, tlambda, logitnorm, bhatt, st, sged]

# Subnormal and extreme inputs are the point, so they are spelled as doubles.
POINTS = {
    'gev': [(1e299, 0, 1e-10, 2), (3.3202942687092635e+306, -6.086697423552182e-05, 88310.39222114967, 1915.1493654251365),
            (-1.6873920425132736e+199, -1.0, 6.223246080227371e+147, -2.899564121076421e+142),
            (-0.65, 0, 2.7e-312, -0.5), (1e-310, 0, 1e-311, 0.25), (1.5e308, -1.5e308, 1e306, 0.5),
            (1e300, 0, 1e299, 1e10), (0.3, 0, 1, 1e-300), (2.5, 1, 2, 0.3), (-1.5, 1, 2, 0.3), (2.5, 1, 2, -0.3)],
    'gpd': [(1e300, 0, 1, 1e9), (1e299, 0, 1e-10, 20), (1e299, 0, 1e-10, 2), (1e-310, 0, 1e-311, 0.25),
            (1.5e308, -1.5e308, 1e306, 0.5), (0.3, 0, 1, 1e-300), (-1e300, 0, 1, 1e300), (2.5, 1, 2, 0.3), (2.5, 1, 2, -0.3)],
    'pareto4': [(1000, 1e-3, 1e5, 1, 0), (1000, 1e-6, 1e8, 1, 0), (1000, 1e-10, 1e12, 1, 0), (1000, 1e-15, 1e17, 1, 0),
                (1.0002173487423065, 2.068301353287605e-296, 9.465868412567596e+301, 1.0, 0),
                (1.0001, 1e-6, 1e8, 1, 0), (0.999, 1e-6, 1e4, 1, 0), (1.5e308, 2, 3, 1e307, -1.5e308), (3, 2, 1.5, 2, 1)],
    'pareto2': [(1e-309, 2, 1e-309, 0), (5e-310, 2, 3e-309, 0), (1.5e308, 2, 1e307, -1.5e308), (1, 2, 1e-309, 0), (3, 2, 2, 1)],
    'triang': [(0, -1e308, 1e308, 0), (-5e307, -1e308, 1e308, 0), (1.2e308, -1.7e308, 1.7e308, 1e308),
               (0, -1e308, 7.9e307, 0), (0, -1e308, 7e307, 0), (0.3, 0, 1, 0.6), (0.7, 0, 1, 0.6)],
    'huber': [(0, 0, 1, 1e-309), (1e300, 0, 1, 1e-309), (1.5e308, -1.5e308, 1e307, 0.001), (1.5e308, -1.5e308, 1e307, 1.5),
              (0, 0, 1, 1e-200), (3e200, 0, 1, 1e-200), (1.2, 0.2, 2, 1.345), (-7, 0.2, 2, 1.345)],
    'expweibull': [(5.318184586371587e+297, 1.3688110721762917e+296, 1.7798648832007213, 2.667536863163945e+295),
                   (2.0333416364344288e+246, 1.4054022880775018e+244, 0.9544073588053298, 4.1429699113110005e+51),
                   (1e-300, 1e8, 0.02, 3), (2e8, 1e-300, 0.01, 1e5), (1.3, 0.7, 1.5, 2.5)],
    'kumar': [(0.9999863738134562, 3.8816117497e-314, 4.063123450506807e-154), (0.5, 1e-310, 0.01), (0.5, 1e-310, 3),
              (0.999, 5e-320, 1e-3), (0.3, 1.7, 2.4)],
    'tlambda': [(0, 0, 1, 1e24), (5e-25, 0, 1, 1e24), (9.9e-25, 0, 1, 1e24), (-9.999999e-25, 0, 1, 1e24), (3e-101, 0, 1, 3e100),
                (3, 0, 1, -1e24), (1e200, 0, 1, -1e24), (-1e300, 0, 1e-5, -8.3e-16), (700, 0, 1, -8.3e-16), (1e17, 0, 1, -1e-18),
                (1e-5, 1e-5 + 2e-21, 1e300, 0.3), (1.1, 0.1, 2, 0.14), (-4, 0.1, 2, -0.5), (0.3, 0, 1, 3)],
    'logitnorm': [(0.04742587317756678, -3, 1e-20), (0.04742587317756678, -3, 1e-17), (0.04742587317756678, -3, 5e-320),
                  (0.5, 1e-300, 1e-300), (0.5, 3e-310, 1e-310), (0.7310585786300049, 1, 1e-16), (0.3, 0.2, 1.1)],
    'bhatt': [(1, 1e-18, 1e-20, 1), (1, 1e-17, 1e-17, 1), (100, 1e-16, 1e-16, 100), (0, 0, 1, 1e-310), (1, 0, 1, 1e-310),
              (2e-310, 0, 1e-309, 1e-309), (0.3, 1e-18, 1e-20, 1), (1.4, 0.3, 0.8, 2), (-3.9, 0.3, 0.8, 2)],
    'st': [(0.67, 0, 1, 93.5, 1000), (0.67, 0, 1, 30, 1000), (-0.02, 0, 1, 30, 1000), (-0.3, 0, 1, 30, 1000), (-3, 0, 1, 2, 1000),
           (-1, 0, 1, 20, 1e6), (-0.9, 0, 1, 40, 1e10), (0.05, 0, 1, 200, 1e10), (1.7, 0, 1, -20, 300), (-0.5, 0, 1, 1e5, 150),
           (2, 0, 1, 0.3, 101), (2, 0, 1, 0.3, 99), (0.6, 0, 1, 50, 0.01), (-3, 0, 1, 2, 0.01), (-4, 0, 1, 7, 0.3), (6, 0, 1, 7, 0.3),
           (-3.42273153101188e-09, 0, 1, -1.4437104702768726, 56.23695091806643),
           (-3.460968810668946e-08, 0, 1, 0.055860850340614374, 2445.837431206214), (1e-4, 0, 1, 0.5, 1e6),
           (0.01, 0, 1, 1.5, 0.05), (1.1, 0.2, 1.3, 2, 7)],
    'sged': [(-15.37640918489249, -0.2857789780833449, 8.712441247327487, 386680.01667659386, 0.7969106592567068),
             (-15.3764, -0.2857789780833449, 8.712441247327487, 386680.01667659386, 0.7969106592567068),
             (1.7, 0, 1, 1000, 1.2), (1.2, 0, 1, 1.5, 1.3), (-2, 0, 1, 1.5, 1.3)],
}
# law, p, parameters, lower, log
QUANTILES = [
    ('huber', -1e5, (0, 1e-10, 1e-305), 1, 1), ('huber', -4.28e36, (0, 2.7e-287, 1.22e-283), 1, 1), ('huber', 0.3, (0, 1, 1e-200), 1, 0),
    ('bhatt', 0.3, (1e-18, 1e-20, 1), 1, 0), ('bhatt', 0.2, (0, 0.8, 2), 1, 0),
    ('st', 0.5, (0, 1, 30, 1000), 1, 0), ('st', 0.1, (0, 1, 30, 1000), 1, 0), ('st', 0.9, (0, 1, 93.5, 1000), 1, 0),
    ('st', 1e-100, (0, 1, 30, 1000), 1, 0), ('st', 1e-100, (0, 1, 30, 1000), 0, 0), ('st', -900.0, (0, 1, 12, 5000), 1, 1),
]


def quantile(law, p, args, lower, is_log):
    target = p if is_log else mp.log(p)
    index = 1 if lower else 2
    below = lambda x: (law(x, *args)[index] <= target) == bool(lower)
    low, high = mpf(-1), mpf(1)
    while not below(low):
        low *= 4
    while below(high):
        high *= 4
    # Secant steps on the log tail inside the bracket, then bisection.
    x = (low + high) / 2
    for _ in range(4000):
        density, *tails = law(x, *args)
        low, high = (x, high) if below(x) else (low, x)
        step = (target - tails[index - 1]) * mp.exp(tails[index - 1] - density) * (1 if lower else -1)
        if abs(step) < abs(x) * mpf(10)**(-min(mp.dps, 60) * 3 // 5):
            return x + step
        x = x + step if low < x + step < high else (low + high) / 2
    raise ArithmeticError('quantile search')


def twice(name, compute):
    """compute() at two precisions, which must agree."""
    digits = DIGITS.get(name, 400)
    values = []
    for dps in (digits, digits * 3 // 2):
        with mp.workdps(dps):
            values.append([+v for v in compute()])
    for a, b in zip(*values):
        if a != b and not abs(a - b) <= mpf(10)**-20 * max(1 if name != 'q' else 0, abs(b)):
            raise ArithmeticError(f'{name}: {mp.nstr(a, 25)} against {mp.nstr(b, 25)}')
    return values[1]


def literal(v):
    text = repr(float(v))
    return {'inf': 'kInf', '-inf': '-kInf'}.get(text, text)


def rows():
    out = ['// Generated by dev/validation/silent-failures/closed.py. Do not edit.',
           '#ifdef CLOSED_TAIL_POINTS']
    laws = {f.__name__: f for f in LAWS}
    for name, points in POINTS.items():
        for x, *args in points:
            args = [float(v) for v in args]
            values = twice(name, lambda: laws[name](mpf(float(x)), *map(mpf, args)))
            padded = args + [0.0] * (4 - len(args))
            out.append(f'{{"{name}",{literal(x)},{{{",".join(map(literal, padded))}}},{",".join(map(literal, values))}}},')
            print(out[-1], flush=True)
    out += ['#else']
    for name, p, args, lower, is_log in QUANTILES:
        args = [float(v) for v in args]
        value, = twice(name, lambda: [quantile(laws[name], mpf(p), list(map(mpf, args)), lower, is_log)])
        padded = args + [0.0] * (4 - len(args))
        out.append(f'{{"{name}",{literal(p)},{{{",".join(map(literal, padded))}}},{"true" if lower else "false"},{"true" if is_log else "false"},{literal(value)}}},')
        print(out[-1], flush=True)
    return '\n'.join(out + ['#endif', ''])


if __name__ == '__main__':
    text = rows()
    if '--check' in sys.argv:
        sys.exit('references differ' if TARGET.read_text() != text else 0)
    TARGET.write_text(text)
