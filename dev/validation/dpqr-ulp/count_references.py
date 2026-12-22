#!/usr/bin/env python3
"""References for the skellam, tpois, tbinom and cmb accuracy tests.

    python3 dev/validation/dpqr-ulp/count_references.py [skellam] [truncated] [cmb]

Prints every value those tests store. Each is computed at two precisions and the
run fails unless they agree to 1e-25. Needs mpmath only; about half a minute.

Skellam, Poisson and binomial tails are the mean of the generating function over
a circle, at 60 digits or more. The number of nodes is increased by a third as a
check, which exposes aliasing. cmb sums its weights by their exact ratios.
"""
import sys
import mpmath as mp

mp.mp.dps = 30


def circle(K, m, c, variance):
    """log P(X>=m) from the cumulant function K, on the circle of radius e^c."""
    exponent = K(c) - m * c

    def mean(nodes):
        nodes = int(mp.ceil(nodes))
        step, total, j = 2 * mp.pi / nodes, mp.mpf(1) / 2 / (1 - mp.exp(-c)), 1
        while j <= nodes // 2:
            s = c + 1j * j * step
            e = K(s) - m * s - exponent
            if mp.re(e) < -4 * mp.mp.dps:
                break
            term = mp.re(mp.exp(e) / (1 - mp.exp(-s)))
            total += term / 2 if 2 * j == nodes else term
            j += 1
        return 2 * total / nodes

    nodes = max(40 + 30 * mp.sqrt(variance + 4), 180 / c + c * variance)
    first, second = mean(nodes), mean(nodes * mp.mpf(4) / 3)
    if abs(first - second) > abs(second) * mp.mpf(10) ** -28:
        raise ArithmeticError('aliasing')
    return exponent + mp.log(second)


def positive(c, variance):
    """Keep the circle outside the pole at zero."""
    return max(c, 2 / mp.sqrt(max(1, variance)))


def skellam_upper(m, a, b):
    root = mp.sqrt(m * m + 4 * a * b)
    if a > 0:
        c = mp.log((m + root) / 2 / a) if m >= 0 else mp.log(2 * b / (root - m))
    else:
        c = mp.log(b / -m)
    c = positive(c, root)
    return circle(lambda s: a * mp.expm1(s) + b * mp.expm1(-s), m, c, a * mp.exp(c) + b * mp.exp(-c))


def complement(v):
    return mp.log(-mp.expm1(v)) if v > -1 else mp.log1p(-mp.exp(v))


def skellam(k, a, b):
    """log P(X<=k), log P(X>k)."""
    k, a, b = map(mp.mpf, (k, a, b))
    if k < a - b:
        v = skellam_upper(-k, b, a)
        return v, complement(v)
    v = skellam_upper(k + 1, a, b)
    return complement(v), v


def upper(m, p, n):
    """log P(X>=m), Poisson with rate p if n is None, else binomial."""
    if m <= 0:
        return mp.mpf(0)
    if n is None:
        return skellam_upper(m, p, mp.mpf(0))
    if m > n:
        return -mp.inf
    if m == n:
        return n * mp.log(p)

    def spread(c):
        q = p * mp.exp(c) / (1 - p + p * mp.exp(c))
        return n * q * (1 - q)
    c = mp.log(m * (1 - p) / ((n - m) * p))
    c = positive(c, spread(max(c, 0)))
    return circle(lambda s: n * mp.log1p(p * mp.expm1(s)), m, c, spread(c))


def lower(m, p, n):
    if m < 0:
        return -mp.inf
    if n is not None:
        return upper(n - m, 1 - p, n)
    return -p if m == 0 else skellam_upper(-m, mp.mpf(0), p)


def log_mass(x, p, n):
    if n is None:
        return x * mp.log(p) - p - mp.loggamma(x + 1)
    return (mp.loggamma(n + 1) - mp.loggamma(x + 1) - mp.loggamma(n - x + 1)
            + x * mp.log(p) + (n - x) * mp.log1p(-p))


def interval(first, last, p, n):
    """log P(first<=X<=last)."""
    if first > last:
        return -mp.inf
    if last - first < 3100:
        term = total = mp.mpf(1)
        for x in range(int(first), int(last)):
            term *= p / (x + 1) if n is None else (n - x) * p / ((x + 1) * (1 - p))
            total += term
        return log_mass(mp.mpf(first), p, n) + mp.log(total)
    mean = p if n is None else n * p
    if first > mean:
        a, b = upper(first, p, n), -mp.inf if last == mp.inf else upper(last + 1, p, n)
        return a + mp.log(-mp.expm1(b - a))
    if last < mean:
        a, b = lower(last, p, n), lower(first - 1, p, n)
        return a + mp.log(-mp.expm1(b - a))
    above = 0 if last == mp.inf else mp.exp(upper(last + 1, p, n))
    return mp.log1p(-above - mp.exp(lower(first - 1, p, n)))


def truncated(x, p, a, b, n):
    """log density, log P(X<=x), log P(X>x) on the window (a,b]."""
    x, p, first = int(x), mp.mpf(p), max(0, int(a) + 1)
    n = None if n is None else int(n)
    last = mp.inf if b == mp.inf else int(b)
    if n is not None:
        last = min(last, n)
    whole = interval(first, last, p, n)
    below, above = interval(first, x, p, n) - whole, interval(x + 1, last, p, n) - whole
    if below < above:
        above = complement(below)
    else:
        below = complement(above)
    return log_mass(mp.mpf(x), p, n) - whole, below, above


def cmb(x, n, p, nu):
    """log mass, log P(X<=x), log P(X>x). Weights under e^-200 of the largest are
    skipped, so give concentrated laws, or sizes that can be summed in full."""
    n, x, nu = int(n), int(x), mp.mpf(nu)
    eta = mp.log(mp.mpf(p)) - mp.log1p(-mp.mpf(p))
    peaks = [0, n]
    if nu > 0:
        peaks = [int(min(n, mp.floor((n + 1) / (1 + mp.exp(-eta / nu)))))]

    def log_weight(k):
        return eta * k + nu * (mp.loggamma(n + 1) - mp.loggamma(k + 1) - mp.loggamma(n - k + 1))
    top = max(log_weight(k) for k in peaks)
    done, sums = set(), [mp.mpf(0), mp.mpf(0)]
    for peak in peaks:
        for direction in (1, -1):
            k, v = peak, log_weight(peak) - top
            while 0 <= k <= n and v > -200:
                if k not in done:
                    done.add(k)
                    sums[k > x] += mp.exp(v)
                if direction > 0 and k < n:
                    v += eta + nu * mp.log(mp.mpf(n - k) / (k + 1))
                elif direction < 0 and k > 0:
                    v -= eta + nu * mp.log(mp.mpf(n - k + 1) / k)
                k += direction
    total = mp.log(sums[0] + sums[1])
    below, above = mp.log(sums[0]) - total, mp.log(sums[1]) - total
    if below < above:
        above = complement(below)
    else:
        below = complement(above)
    return log_weight(x) - top - total, below, above


inf = mp.inf
CASES = {
    'skellam': (skellam, [
        (-1279., 361.3084, 532.1532), (8106., 9591.254, 5549.79), (12560., 16823.921875, .0288),
        (159., 1., 0.), (-86., 0., 1.), (-200., 1.5, 2.5), (100140., 1e5, 12.), (300000., 1e10, 1e10)]),
    'truncated': (truncated, [
        (1e14 + 3e6, 1e14, 1e14 - 2e7, 1e14 + 3e7, None),
        (1e14 + 2.1e8, 1e14, 1e14 + 2e8, 1e14 + 4e8, None),
        (3e14 - 1e7, 3e14 + .125, -1., 3e14 + 5e6, None),
        (1e14 + 4096, 1e14, 1e14 - 5e4, inf, None),
        (1e17 + 3e8, 1e17, 1e17, inf, None),
        (1e17 + 64, 1e17, 1e17, 1e17 + 512, None),
        (5e13 + 1e6, .5, 5e13 - 1e7, 5e13 + 2e7, 1e14),
        (1e14 - 3e7, .1, 1e14 - 9e7, 1e14 + 1e7, 1e15),
        (2.5e13 + 9e7, .25, 2.5e13 + 8e7, 1e14, 1e14),
        (1e10 + 5e5, 1e10, 1e10 - 9e5, 1e10 + 7e5, None)]),
    'cmb': (cmb, [
        (4999000., 1e7, .5, 3.), (9980000., 1e7, .999, 1.1), (2312340., 4625641., .3, 2000.),
        (1., 1e6, .5000001, -.5), (999999., 1e6, .49999995, -.5), (12000., 2e4, .5, 1e-3),
        (300., 5000., .49, 1e-7), (4000., 5000., .5, -1e-4), (12., 1e7, 1e-9, 1.3)]),
}


def digits(value):
    return mp.nstr(value, 20)


if __name__ == '__main__':
    for law in sys.argv[1:] or CASES:
        function, rows = CASES[law]
        for row in rows:
            size = max(abs(v) for v in row if v not in (None, inf))
            values = []
            for dps in (60, 75):
                with mp.workdps(dps + int(mp.log10(1 + size)) * 2):
                    values.append(function(*row))
            for u, v in zip(*values):
                if abs(u - v) > abs(v) * mp.mpf(10) ** -25:
                    raise ArithmeticError((law, row, u, v))
            print(law, *row, '|', *(digits(v) for v in values[1]), flush=True)
