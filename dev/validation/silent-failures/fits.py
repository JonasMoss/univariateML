#!/usr/bin/env python3
"""References for univariateML-cpp/tests/test_fit_regressions.cpp.

Maximum likelihood estimates where a fitter silently returned a worse point,
an unsupported point or too few digits. Every estimate comes from the written
density in mpmath: a scan over the whole range of the profile picks the peak
and its score equation is solved there. Nothing is shared with the library.
Each value is computed at DIGITS and again at half as many digits more; the
two must agree to 25 digits.

  python3 dev/validation/silent-failures/fits.py          # rewrite the .inc
  python3 dev/validation/silent-failures/fits.py --check  # compare only
"""
import pathlib
import sys

from mpmath import mp, mpf

DIGITS = 50
ROOT = pathlib.Path(__file__).resolve().parents[3]
TARGET = ROOT / 'univariateML-cpp/tests/fit_regression_reference.inc'
WIDE = [1.0] * 10 + [10000.0] * 10 + [1e-6] * 2


def bisect(f, lo, hi):
    """Root of a decreasing f with f(lo) > 0 > f(hi)."""
    assert f(lo) > 0 > f(hi)
    for _ in range(int(3.4 * mp.dps) + 20):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if f(mid) > 0 else (lo, mid)
    return (lo + hi) / 2


def best_peak(value, score, grid):
    """Solve the score at every grid-local maximum and keep the best."""
    v = [value(t) for t in grid]
    peaks = [bisect(score, grid[i - 1], grid[i + 1]) for i in range(1, len(grid) - 1)
             if v[i] >= v[i - 1] and v[i] >= v[i + 1]]
    return max(peaks, key=value)


def lomax(x):
    """Rate, shape and log likelihood of k*l*(1+l*x)^(-k-1)."""
    x = [mpf(v) for v in x]
    n = len(x)

    def shape(t):
        return n / sum(mp.log1p(mp.exp(t) * v) for v in x)

    def value(t):
        k = shape(t)
        return n * (mp.log(k) + t) - (k + 1) * n / k

    def score(t):
        l = mp.exp(t)
        return n - (shape(t) + 1) * sum(l * v / (1 + l * v) for v in x)

    t = best_peak(value, score, [mpf(j) / 2 for j in range(-60, 120)])
    return [mp.exp(t), shape(t), value(t)]


def logitnorm(x):
    y = [mp.log(mpf(v) / (1 - mpf(v))) for v in x]
    m = sum(y) / len(y)
    return [m, mp.sqrt(sum((v - m) ** 2 for v in y) / len(y))]


def slash_term(z):
    r = z * z / 2
    return (-mp.log(2) if r == 0 else mp.log(-mp.expm1(-r) / (2 * r))) - mp.log(2 * mp.pi) / 2


def slash_held(x, sigma):
    """The largest maximizer in location at a held scale."""
    s = mpf(sigma)

    def value(m):
        return sum(slash_term((mpf(v) - m) / s) for v in x) - len(x) * mp.log(s)

    def score(m):
        out = mpf(0)
        for v in x:
            z = (mpf(v) - m) / s
            out += 0 if z == 0 else 2 / z - z / mp.expm1(z * z / 2)
        return out

    lo, hi = mpf(min(x)), mpf(max(x))
    grid = [lo + (hi - lo) * (j + mpf('0.31')) / 400 for j in range(400)]
    m = abs(best_peak(value, score, grid))
    return [m, value(m)]


def poisson(x):
    m = mpf(sum(x)) / len(x)
    return [m, sum(v * mp.log(m) - m - mp.loggamma(v + 1) for v in x)]


def choose(n, k):
    return mp.loggamma(n + 1) - mp.loggamma(k + 1) - mp.loggamma(n - k + 1)


def hyper(x, m, N, k):
    m, N, k = mpf(m), mpf(N), mpf(k)
    return [sum(choose(m, v) + choose(N - m, k - v) - choose(N, k) for v in x)]


def binomial(x, size):
    p = mpf(sum(x)) / len(x) / size
    return [sum(choose(mpf(size), v) + v * mp.log(p) + (size - v) * mp.log1p(-p) for v in x)]


def dgamma(x, shape, rate):
    """Newton from a rounded start; the stationary point is unique (dossier)."""
    counts = {v: x.count(v) for v in set(x)}

    def value(a, b):
        a, b = mp.exp(a), mp.exp(b)
        return sum(c * mp.log(cell(a, b, v)) for v, c in counts.items())

    def cell(a, b, v):
        # Gauss-Legendre on the unit cell; the integrand is entire there.
        g = a * mp.log(b) - mp.loggamma(a)
        return mp.quad(lambda y: mp.exp(g + (a - 1) * mp.log(y) - b * y),
                       [v + mpf(j) / 4 for j in range(5)])

    q = mp.matrix([mp.log(mpf(shape)), mp.log(mpf(rate))])
    h = mpf(10) ** (-mp.dps // 5)
    for _ in range(12):
        f = {(i, j): value(q[0] + i * h, q[1] + j * h) for i in range(-2, 3) for j in range(-2, 3)
             if abs(i) + abs(j) <= 2 or abs(i) == abs(j) == 1}
        d = lambda p, m, p2, m2: (8 * (p - m) - (p2 - m2)) / (12 * h)
        g = mp.matrix([d(f[1, 0], f[-1, 0], f[2, 0], f[-2, 0]), d(f[0, 1], f[0, -1], f[0, 2], f[0, -2])])
        cross = (f[1, 1] - f[1, -1] - f[-1, 1] + f[-1, -1]) / (4 * h * h)
        H = mp.matrix([[(f[1, 0] - 2 * f[0, 0] + f[-1, 0]) / h ** 2, cross],
                       [cross, (f[0, 1] - 2 * f[0, 0] + f[0, -1]) / h ** 2]])
        step = mp.lu_solve(H, g)
        q -= step
        if max(abs(step[0]), abs(step[1])) < mpf(10) ** (-30):
            break
    return [mp.exp(q[0]), mp.exp(q[1]), value(q[0], q[1])]


def references():
    cauchy = [1e-8, 1.0, 1.0, 7.0]
    one = 1 - 2.0 ** -53
    ridge = [206, 201, 201, 206, 211, 196, 196, 211]
    counts = [3644, 3650, 3602, 3574, 3562, 3601, 3565, 3550]
    return {
        'lomax_small': lomax(cauchy),
        'lomax_wide': lomax(WIDE),
        'logitnorm_near_one': logitnorm([0.3, 0.6, 0.999999999999]),
        'logitnorm_last_double': logitnorm([0.25, 0.5, one]),
        'logitnorm_all_near_one': logitnorm([one, 1 - 2.0 ** -52, 1 - 2.0 ** -40]),
        'logitnorm_both_ends': logitnorm([1e-300, 0.5, one]),
        'slash_pair': slash_held([-40.0, 40.0], 2.5),
        'slash_four': slash_held([-10.0, -9.0, 9.0, 10.0], 1.0),
        'hyper_poisson': poisson([600, 300, 600]),
        'hyper_dispersed': poisson([421, 266, 1474, 409, 285, 129, 315, 88, 268]),
        'hyper_held': hyper(counts, 8399, 20000, 8557),
        'hyper_binomial': binomial(ridge, 240),
        'dgamma_twenty': dgamma([20, 19, 19, 20, 21, 18, 18, 21], 343.178839575, 17.1588424278),
        'dgamma_ninety': dgamma([94, 92, 92, 94, 93, 93, 93, 93], 21277.2297249, 227.563915142),
    }


def main():
    rows = []
    for digits in (DIGITS, DIGITS * 3 // 2):
        mp.dps = digits
        rows.append(references())
    text = '// Generated by dev/validation/silent-failures/fits.py. Do not edit.\n'
    for name, low in rows[0].items():
        for a, b in zip(low, rows[1][name]):
            assert abs(a - b) <= mpf(10) ** -25 * max(1, abs(b)), (name, a, b)
        text += 'constexpr double ref_%s[] = {%s};\n' % (
            name, ', '.join(mp.nstr(v, 20) for v in rows[1][name]))
    if '--check' in sys.argv:
        assert TARGET.read_text() == text, 'stale references'
        print('references reproduced')
    else:
        TARGET.write_text(text)
        print(text)


if __name__ == '__main__':
    main()
