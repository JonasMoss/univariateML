"""Independent references for the hypergeometric, beta-binomial, beta
negative-binomial and Conway-Maxwell-binomial tails.

Uses log gammas at high precision for the mass and, for the tail, either plain
summation of the exact ratios or Euler-Maclaurin with mpmath quadrature on the
log-gamma mass. Nothing here is shared with special/count_tails.hpp. Every
value is computed twice, the second time with 50% more digits, and must agree.

  python3 counts-a.py            print the references used in the unit tests
  python3 counts-a.py wide DRV SEED N    compare a d/p/q driver at large sizes
  python3 counts-a.py masses DRV SEED N  log masses at unequal and huge shapes
  python3 counts-a.py skewed DRV SEED N  tails at moderate counts, unequal and huge shapes
  python3 counts-a.py heavy DRV SEED N   heavy beta negative-binomial tails (slow)

The driver reads lines "pfamily x parameters... lower log" and prints the value first.
"""
import math
import random
import subprocess
import sys

from mpmath import mp, mpf, exp, floor, loggamma, log, quad, sqrt


def table_mass(r1, r2, c1, c2, cells, total):
    return sum(map(loggamma, (r1, r2, c1, c2))) - loggamma(total) - sum(map(loggamma, cells))


def law(family, t):
    """log mass of a real count, support, centre and standard deviation."""
    t = [mpf(v) for v in t]
    if family == 'nhyper':
        m, N, r = t
        f = lambda x: (loggamma(x) - loggamma(r) - loggamma(x - r + 1) + loggamma(N - x + 1)
                       - loggamma(m - r + 1) - loggamma(N - x - m + r + 1)
                       - loggamma(N + 1) + loggamma(m + 1) + loggamma(N - m + 1))
        mean = r * (N + 1) / (m + 1)
        sd = sqrt(r * (N + 1) * (N - m) * (m + 1 - r) / ((m + 1) ** 2 * (m + 2)))
        return f, r, N - m + r, mean, sd
    if family == 'hyper':
        m, N, k = t
        f = lambda x: table_mass(m + 1, N - m + 1, k + 1, N - k + 1,
                                 (x + 1, m - x + 1, k - x + 1, N - m - k + x + 1), N + 1)
        mean = k * m / N
        return (f, max(mpf(0), k - N + m), min(k, m), mean,
                sqrt(mean * (1 - m / N) * (N - k) / max(N - 1, mpf(1))))
    if family == 'bbinom':
        n, a, b = t
        f = lambda x: (loggamma(n + 1) - loggamma(x + 1) - loggamma(n - x + 1) + loggamma(x + a)
                       + loggamma(n - x + b) - loggamma(n + a + b) + loggamma(a + b)
                       - loggamma(a) - loggamma(b))
        return (f, mpf(0), n, n * a / (a + b),
                sqrt(n * a * b * (a + b + n) / ((a + b) ** 2 * (a + b + 1))))
    if family == 'bnbinom':
        r, a, b = t
        f = lambda x: (loggamma(r + x) - loggamma(r) - loggamma(x + 1) + loggamma(a + r)
                       + loggamma(b + x) - loggamma(a + b + r + x) + loggamma(a + b)
                       - loggamma(a) - loggamma(b))
        mean = r * b / (a + 1)
        return f, mpf(0), None, mean, sqrt(mean * (1 + mean / r + mean / b + mean / (a + 1)))
    raise ValueError(family)


def heavy_tails(x, t):
    """Beta negative binomial lower tail: exact terms, then quadrature in log j."""
    f, *_ = law('bnbinom', t)
    r, a, b = (mpf(v) for v in t)
    x = mpf(x)
    exact = int(min(x, 3000))
    term = total = exp(f(mpf(0)))
    for j in range(exact):
        term *= (r + j) * (b + j) / ((j + 1) * (a + b + r + j))
        total += term
    if x > exact:
        g = lambda u: exp(f(exp(u)) + u)
        lo, hi = log(exact + mpf(1) / 2), log(x + mpf(1) / 2)
        cells = max(1, int(hi - lo) + 1)
        total += quad(g, [lo + (hi - lo) * i / cells for i in range(cells + 1)], maxdegree=5)
        h = lambda s: exp(f(s))
        for end, sign in ((exact + mpf(1) / 2, 1), (x + mpf(1) / 2, -1)):
            for order, weight in ((1, mpf(1) / 24), (3, -mpf(7) / 5760), (5, mpf(31) / 967680)):
                step = end / 1000
                total += sign * weight * mp.diff(h, end, order, h=step * mpf(10) ** -12)
    return f(x), log(total), log(1 - total)


def small_cmb(x, n, p, nu):
    eta = log(mpf(p)) - log(1 - mpf(p))
    w = [eta * k + mpf(nu) * (loggamma(n + 1) - loggamma(k + 1) - loggamma(n - k + 1))
         for k in range(int(n) + 1)]
    top = max(w)
    z = sum(exp(v - top) for v in w)
    return w[int(x)] - top - log(z), sum(exp(v - top) for v in w[:int(x) + 1]) / z


def one_side(f, start, end, sd, upward):
    """Sum of exp f over start, start+-1, ..., end, for sd large."""
    sign = 1 if upward else -1
    g = lambda s: exp(f(start + sign * s) - base)
    base = f(start)
    # local decay length, then geometric panels
    slope = abs(f(start + sign) - base)
    width = min(sd, 1 / slope) if slope > 0 else sd
    h = mpf(-1) / 2
    stop = None if end is None else abs(end - start) + mpf(1) / 2
    total = mpf(0)
    for _ in range(4000):
        to = h + width
        done = stop is not None and to >= stop
        if done:
            to = stop
        part = quad(g, [h, (h + to) / 2, to])
        total += part
        if done or part < total * mpf(10) ** -30:
            break
        h = to
        width *= mpf(3) / 2
    else:
        raise ArithmeticError('no convergence')
    # Euler-Maclaurin midpoint corrections; the end is taken to be negligible.
    d1 = mp.diff(g, mpf(-1) / 2)
    d3 = mp.diff(g, mpf(-1) / 2, 3)
    return total + d1 / 24 - 7 * d3 / 5760, base


def wide_tails(family, x, t):
    f, lo, hi, mean, sd = law(family, t)
    x = mpf(x)
    if x < mean:
        s, base = one_side(f, x, lo, sd, False)
        lower = s * exp(base)
        return f(x), log(lower), log(1 - lower)
    s, base = one_side(f, x + 1, hi, sd, True)
    upper = s * exp(base)
    return f(x), log(1 - upper), log(upper)


def summed_tails(family, x, t):
    f, lo, hi, mean, sd = law(family, t)
    lower = sum(exp(f(lo + j)) for j in range(int(x - lo) + 1))
    return f(mpf(x)), log(lower), log(1 - lower)


def wide_cmb(x, n, p, nu):
    n, p, nu = mpf(n), mpf(p), mpf(nu)
    eta = log(p) - log(1 - p)
    f = lambda k: eta * k + nu * (loggamma(n + 1) - loggamma(k + 1) - loggamma(n - k + 1))
    odds = exp(eta / nu)
    share = odds / (1 + odds)
    mode, sd = floor(n * share), sqrt(n * share * (1 - share) / nu)
    up, base = one_side(f, mode, n, sd, True)
    down, _ = one_side(f, mode - 1, mpf(0), sd, False)
    z = up + down * exp(f(mode - 1) - base)
    return [f(mpf(x)) - base - log(z)]


def confirmed(function, *arguments):
    values = []
    for digits in (60, 80) if function is heavy_tails else (60, 90):
        mp.dps = digits
        values.append([+v for v in function(*arguments)])
    for a, b in zip(*values):
        if abs(a - b) > mpf(10) ** (-14 if function is heavy_tails else -20) * max(1, abs(b)):
            raise ArithmeticError((function.__name__, arguments, a, b))
    return values[1]


SUMMED = [('bnbinom', 320, (80, 20, 80)), ('bnbinom', 4500, (300, 20, 300)),
          ('bnbinom', 146, (76.738, 61.437, 90.722)), ('bnbinom', 30, (316, 5, 0.4)),
          ('bnbinom', 2468, (502, 3, 14.998557492310125)), ('bnbinom', 7128, (80, 0.01, 90)),
          ('hyper', 1500, (5000, 10000, 5000)), ('hyper', 3000, (9000, 20000, 6000)),
          ('nhyper', 9000, (5000, 20000, 2200)), ('bbinom', 9999, (10000, 0.3, 0.2)),
          ('bbinom', 700, (20000, 1.5, 30))]
WIDE = [('bnbinom', 1e6, (1e6, 1e6, 1e6)), ('bnbinom', 1.0001e8, (1e8, 1e8, 1e8)),
        ('bnbinom', 1e12, (1e6, 2, 1e7)),
        ('bbinom', 30084, (1e5, 10, 10)), ('bbinom', 300000, (1e6, 10, 10)),
        ('bbinom', 300000, (1e6, 2, 5)), ('bbinom', 4990000, (1e7, 1e7, 1e7)),
        ('hyper', 2001000, (1e7, 2e7, 4e6)), ('hyper', 1499999950000000, (4e15, 8e15, 3e15)),
        ('nhyper', 799999960000000, (1e15, 8e15, 1e14))]
UNEQUAL = [('bnbinom', 100, (7.6, 100, 1e17)), ('bnbinom', 100, (7.6, 100, 1e9)),
           ('bnbinom', 696, (0.016, 7792084.8, 59719334987.6)),
           ('bnbinom', 40, (3e9, 1e18, 1.2e10)), ('bbinom', 132, (9e6, 4.2e6, 3.5e11))]
UNEQUAL_MASS = [('bnbinom', 1202604, (7.619640220510017, 484477084.26611555, 1.2202292007132e17))]
CMB = [(300, 1000, .3, 1.5), (5, 40, .6, -.3), (520, 1000, .5, 20), (3, 2000, .001, 0.7),
       (1000, 2000, .4, -1e-3)]
WIDE_CMB = [(501000, 1000000, .5, 3), (450000, 1000000, .3, 4.5)]


def show(prefix, values):
    print(prefix, ', '.join(mp.nstr(v, 20) for v in values))


def references():
    for family, x, t in SUMMED:
        show(f'{family} {x} {t}', confirmed(summed_tails, family, x, t))
    for family, x, t in WIDE:
        show(f'{family} {x:.17g} {t}', confirmed(wide_tails, family, x, t))
    for family, x, t in UNEQUAL:
        show(f'{family} {x} {t}', confirmed(forward_tails, family, x, t))
    for family, x, t in UNEQUAL_MASS:
        show(f'{family} {x} {t}', confirmed(lambda x: [law(family, t)[0](mpf(x))], x))
    for row in CMB:
        show(f'cmb {row}', confirmed(small_cmb, *row))
    for row in WIDE_CMB:
        show(f'cmb {row}', confirmed(wide_cmb, *row))


def forward_tails(family, x, t):
    """Plain sums from zero; the working digits cover upper tails to 1e-40."""
    f, _, top, *_ = law(family, t)
    r, a, b = (mpf(v) for v in t)
    term = total = exp(f(mpf(0)))
    for j in range(int(x)):
        if family == 'bnbinom':
            term *= (r + j) * (b + j) / ((j + 1) * (a + b + r + j))
        else:
            term *= (r - j) * (a + j) / ((j + 1) * (b + r - j - 1))
        total += term
    upper = 1 - total if x != top else mpf(0)
    return f(mpf(x)), log(total), log(upper)


def skewed(driver, seed, count):
    """Tails at moderate counts and unequal shapes up to 1e18."""
    r = random.Random(seed)
    lu = lambda a, b: math.exp(r.uniform(math.log(a), math.log(b)))
    cases = []
    while len(cases) < count:
        if r.random() < .6:
            size, beta = lu(1e-2, 1e10), lu(1e-2, 1e18)
            mean = lu(.1, 2000)
            t = (size, size * beta / mean, beta)
            if not 1e-2 < t[1] < 1e25:
                continue
            family = 'bnbinom'
        else:
            n, a = float(int(lu(5, 1e7))), lu(1e-2, 1e12)
            mean = lu(.1, min(2000, n / 2))
            t = (n, a, a * (n - mean) / mean)
            family = 'bbinom'
        mean, sd = law(family, t)[3:]
        x = float(int(max(0, min(8000, mean + min(sd, mean) * r.uniform(-4, 6)))))
        if family == 'bbinom':
            x = min(x, t[0] - 1)
        cases.append((family, x, t))
    compare(driver, cases, lambda family, x, t: confirmed(forward_tails, family, x, t))


def heavy(driver, seed, count):
    """Small power-tail index and shapes of any size."""
    r = random.Random(seed)
    lu = lambda a, b: math.exp(r.uniform(math.log(a), math.log(b)))
    cases = []
    while len(cases) < count:
        t = (lu(1e-3, 300), lu(1e-4, 3), lu(1e-3, 300))
        cases.append(('bnbinom', float(int(lu(1, 1e30))), t))
    compare(driver, cases, lambda family, x, t: confirmed(heavy_tails, x, t))


def masses(driver, seed, count):
    """Log masses at unequal shapes from 1e-3 to 1e18, by log gammas alone."""
    r = random.Random(seed)
    lu = lambda a, b: math.exp(r.uniform(math.log(a), math.log(b)))
    cases = [('bnbinom', 100., (7.6, 100., 1e17)), ('bnbinom', 100., (7.6, 100., 1e9)),
             ('bnbinom', 1202604., (7.619640220510017, 484477084.26611555, 1.2202292007132e17))]
    while len(cases) < count:
        if r.random() < .6:
            t = (lu(1e-3, 1e18), lu(1e-3, 1e18), lu(1e-3, 1e18))
            mean = t[0] * t[2] / t[1]
            x = float(int(min(1e15, r.choice([lu(1, 1e12), mean * lu(.1, 10)]))))
            cases.append(('bnbinom', x, t))
        else:
            n = float(int(lu(1, 1e7)))
            a, b = lu(1e-3, 1e18), lu(1e-3, 1e18)
            x = float(int(r.choice([r.random() * n, n * a / (a + b)])))
            cases.append(('bbinom', x, (n, a, b)))
    lines = [' '.join(['d' + f] + [repr(v) for v in (x, *t)] + ['1 1']) for f, x, t in cases]
    truth = []
    for f, x, t in cases:
        truth += confirmed(lambda *a: [law(f, t)[0](mpf(x))])
    report(driver, lines, truth)


def wide(driver, seed, count):
    r = random.Random(seed)
    lu = lambda a, b: math.exp(r.uniform(math.log(a), math.log(b)))
    cases = []
    while len(cases) < count:
        family = r.choice(['hyper', 'nhyper', 'bbinom', 'bnbinom', 'bnbinom'])
        if family in ('hyper', 'nhyper'):
            N = float(int(lu(1e7, 9e15)))
            m = float(int(N * r.uniform(.01, .99)))
            k = float(int(N * r.uniform(.01, .99))) if family == 'hyper' else float(int(m * r.uniform(.01, .99)))
            t = (m, N, k)
        elif family == 'bbinom':
            t = (float(int(lu(1e6, 1e7))), lu(1, 1e9), lu(1, 1e9))
        else:
            t = (lu(5, 1e9), lu(.5, 1e9), lu(5, 1e9))
        mp.dps = 40
        f, lo, hi, mean, sd = law(family, t)
        x = float(floor(mean + sd * r.gauss(0, 2.5)))
        if sd < 3000 or x < lo + 100 or (hi is not None and x > hi - 100):
            continue
        cases.append((family, x, t))
    compare(driver, cases, lambda family, x, t: confirmed(wide_tails, family, x, t))


def compare(driver, cases, oracle):
    lines, truth = [], []
    for family, x, t in cases:
        try:
            v = oracle(family, x, t)
        except ArithmeticError as error:
            print('oracle refused', error.args)
            continue
        truth += [v[0], v[1], v[2]]
        tail = ' '.join('%.17g' % u for u in t)
        lines += [f'd{family} {x:.17g} {tail} 1 1', f'p{family} {x:.17g} {tail} 1 1',
                  f'p{family} {x:.17g} {tail} 0 1']
    report(driver, lines, truth)


def report(driver, lines, truth):
    worst, bad, where = 0, 0, ''
    out = subprocess.run([driver, '20'], input='\n'.join(lines) + '\n', text=True,
                         capture_output=True).stdout.splitlines()
    for line, value, target in zip(lines, out, truth):
        got = value.split()[0]
        error = math.inf if got in ('nan', 'HANG') else float(abs(mpf(float(got)) - target) / max(1, abs(target)))
        if error > 1e-10:
            bad += 1
            print('BAD', line, value, mp.nstr(target, 17), error)
        elif error > worst:
            worst, where = error, line
    print('values', len(lines), 'bad', bad, 'worst accepted %.2g' % worst, where)


if __name__ == '__main__':
    if len(sys.argv) > 1 and sys.argv[1] == 'wide':
        wide(sys.argv[2], int(sys.argv[3]), int(sys.argv[4]))
    elif len(sys.argv) > 1 and sys.argv[1] == 'masses':
        masses(sys.argv[2], int(sys.argv[3]), int(sys.argv[4]))
    elif len(sys.argv) > 1 and sys.argv[1] == 'skewed':
        skewed(sys.argv[2], int(sys.argv[3]), int(sys.argv[4]))
    elif len(sys.argv) > 1 and sys.argv[1] == 'heavy':
        heavy(sys.argv[2], int(sys.argv[3]), int(sys.argv[4]))
    else:
        references()
