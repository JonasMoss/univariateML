#!/usr/bin/env python3
"""References for univariateML-cpp/tests/test_special_tails.cpp.

Log tails of the beta, Student, skew Student and Nakagami laws where a backend
value was silently wrong, and points around them. Every tail is the integral of
the density in the log-odds (or log) coordinate, taken by Gauss-Legendre
panels outwards from the point, so it shares neither series nor continued
fraction with the library. Quantiles solve the same integral. Each value is
computed at DIGITS and again at half as many digits more; the two must agree
to 25 digits.

  python3 dev/validation/silent-failures/special.py          # rewrite the .inc
  python3 dev/validation/silent-failures/special.py --check  # compare only
"""
import pathlib
import sys

from mpmath import mp, mpf

DIGITS = 36
ROOT = pathlib.Path(__file__).resolve().parents[3]
TARGET = ROOT / 'univariateML-cpp/tests/special_tails_reference.inc'
NODES = {}


def rule():
    """Nodes and weights of the 24-point Gauss-Legendre rule on [0,1]."""
    if mp.prec not in NODES:
        n, out = 24, []
        for k in range(1, n + 1):
            x = mp.cos(mp.pi * (k - mpf(1) / 4) / (n + mpf(1) / 2))
            for _ in range(12):
                p, q = mpf(1), mpf(0)
                for j in range(1, n + 1):
                    p, q = ((2 * j - 1) * x * p - (j - 1) * q) / j, p
                slope = n * (x * p - q) / (x * x - 1)
                x -= p / slope
            out.append(((1 + x) / 2, 1 / ((1 - x * x) * slope * slope)))
        NODES[mp.prec] = out
    return NODES[mp.prec]


def log_integral(g, sign):
    """log of int_0^inf exp(g(sign*s)-g(0)) ds for a log-concave exp(g).

    Panels are half of the distance over which g drops by one, and at most
    1/2 wide because of the poles of the logistic function."""
    base = g(mpf(0))
    width = mpf(1)
    while g(sign * width) - base < -1:
        width /= 2
    while width < 1 and g(sign * 2 * width) - base > -1:
        width *= 2
    width /= 2
    total, s = mpf(0), mpf(0)
    while True:
        total += width * sum(w * mp.exp(g(sign * (s + width * v)) - base) for v, w in rule())
        s += width
        if g(sign * s) - base < -80:
            return mp.log(total)


def softplus(t):
    return t + mp.log1p(mp.exp(-t)) if t > 0 else mp.log1p(mp.exp(t))


def other(log_tail):
    return mp.log(-mp.expm1(log_tail)) if log_tail > -1 else mp.log1p(-mp.exp(log_tail))


def beta_tails(t, a, b):
    """Both log tails of a beta law at the log odds t."""
    here = -a * softplus(-t) - b * softplus(t)

    def g(d):
        # Differences of softplus, without cancellation for two large shapes.
        p = 1 / (1 + mp.exp(-t))
        return a * d - (a + b) * mp.log1p(p * mp.expm1(d))
    lower = t < mp.log(a / b)
    norm = mp.loggamma(a + b) - mp.loggamma(a) - mp.loggamma(b)
    small = log_integral(g, -1 if lower else 1) + here + norm
    return (small, other(small)) if lower else (other(small), small)


def beta_density(t, a, b):
    return (mp.loggamma(a + b) - mp.loggamma(a) - mp.loggamma(b)
            - a * softplus(-t) - b * softplus(t))


def beta_logit(log_p, lower, a, b):
    """Log odds of a beta quantile, by Newton on the log tail."""
    if mp.dps > 20 + mp.log10(max(a, b, 1)) * 2:
        with mp.workdps(20 + int(max(mp.log10(max(a, b)), 0)) * 2):
            t = beta_logit(log_p, lower, a, b)
    else:
        t = mp.log(a / b)
    for _ in range(400):
        tail = beta_tails(t, a, b)[0 if lower else 1]
        step = (log_p - tail) * mp.exp(tail - beta_density(t, a, b)) * (1 if lower else -1)
        step = max(-1, min(1, step))
        t += step
        # The error left after the step is about its square, in units of the
        # width of the law.
        if step * step * min(a, b) < mpf(10) ** (5 - mp.dps):
            return t
    raise ArithmeticError('no quantile')


def student_tail(z, nu):
    """Log upper tail of Student's t."""
    if z == 0:
        return -mp.log(2)
    central, outer = beta_tails(mp.log(z * z / nu), mpf(1) / 2, nu / 2)
    return outer - mp.log(2) if z > 0 else other(outer - mp.log(2))


def student(kind, x, nu, lower):
    x, nu = mpf(x), mpf(nu)
    if kind == 'p':
        return student_tail(-x if lower else x, nu)
    log_p = x if x < 0 else mp.log(x)
    t = beta_logit(log_p + mp.log(2), False, mpf(1) / 2, nu / 2)
    z = mp.sqrt(nu * mp.exp(t))
    return -z if lower else z


def skew_student(x, nu, xi, lower):
    """Log tail of the standardized Fernandez-Steel Student law."""
    x, nu, xi = mpf(x), mpf(nu), mpf(xi)
    m1 = mp.sqrt((nu - 2) / mp.pi) * mp.exp(mp.loggamma((nu - 1) / 2) - mp.loggamma(nu / 2))
    mean = m1 * (xi - 1 / xi)
    sd = mp.sqrt((1 - m1 * m1) * (xi * xi + 1 / (xi * xi)) + 2 * m1 * m1 - 1)
    z = x * sd + mean
    k = xi if z >= 0 else 1 / xi
    tail = mp.log(2 / (xi + 1 / xi)) + mp.log(k) + student_tail(abs(z) / k * mp.sqrt(nu / (nu - 2)), nu)
    return tail if (z < 0) == lower else other(tail)


def nakagami(x, shape, scale, lower):
    t = mp.log(mpf(x) ** 2 * mpf(shape) / mpf(scale))
    a = mpf(shape)
    low = t < mp.log(a)
    small = (log_integral(lambda d: a * d - mp.exp(t) * mp.expm1(d), -1 if low else 1)
             + a * t - mp.exp(t) - mp.loggamma(a))
    return small if low == lower else other(small)


def beta(kind, x, a, b, lower):
    x, a, b = mpf(x), mpf(a), mpf(b)
    if kind == 'p':
        return beta_tails(mp.log(x / (1 - x)), a, b)[0 if lower else 1]
    return 1 / (1 + mp.exp(-beta_logit(x if x < 0 else mp.log(x), lower, a, b)))


def beta_prime(kind, x, a, b, lower):
    x, a, b = mpf(x), mpf(a), mpf(b)
    if kind == 'p':
        return beta_tails(mp.log(x), a, b)[0 if lower else 1]
    return mp.exp(beta_logit(x if x < 0 else mp.log(x), lower, a, b))


def rows():
    out = []
    add = lambda law, kind, x, p, q, lower, f: out.append((law, kind, float(x), float(p), float(q), lower, f))
    for z, nu in ((-150.8, 1e15), (-150.8, 1e16), (-150.77, 1e17), (-151.0, 1e16), (-200.0, 1e17),
                  (-500.0, 1e18), (-500.0, 1e19), (-500.0, 1e20), (-500.0, 1e22), (-1e4, 1e22),
                  (-38.5, 1e13), (-38.6, 1e15), (-39.0, 1e16), (-40.0, 1e17), (-60.0, 1e17),
                  (-60.0, 1e18), (-60.0, 1e19), (-150.0, 1e20), (-0.01, 1e17), (-0.6, 1e9), (-0.75, 1e8),
                  (-1.5, 1e8), (-3.0, 1e12), (-20.0, 1e9), (-37.0, 1e15), (-1e3, 1e8), (-1e6, 1e8),
                  (-1e9, 1e12), (-1e160, 1e8), (3.0, 1e17), (0.2, 1e13)):
        add('lst', 'p', z, nu, 0, True, lambda z=z, nu=nu: student('p', z, nu, True))
    for p, nu in ((-11371.7311880155057, 1e17), (-125007.13355, 1e19), (-1805.0135606805668, 1e19),
                  (-1e6, 1e8), (-800.0, 1e9), (-5.0, 1e12), (0.25, 1e8), (1e-10, 1e16), (1e-300, 1e20)):
        add('lst', 'q', p, nu, 0, True, lambda p=p, nu=nu: student('q', p, nu, True))
    for x, nu, xi in ((-150.0, 1e17, 1.5), (90.0, 1e17, 0.7), (40.0, 1e18, 1.2), (-1.0, 1e17, 2.0), (12.0, 1e10, 1.5)):
        add('sstd', 'p', x, nu, xi, x < 0, lambda x=x, nu=nu, xi=xi: skew_student(x, nu, xi, x < 0))
    for x, shape in ((67.56398146437128, 2.5), (67.5188862467384, 2.5), (194.95, 0.3), (34.74, 9.5),
                     (17.26267650163207, 2.5), (17.204650534085253, 2.5), (539.297519317688, 0.002518241687890164),
                     (16.5, 2.5), (100.0, 15.9), (1.2, 2.5), (3.0, 0.01)):
        add('naka', 'p', x, shape, 1, False, lambda x=x, s=shape: nakagami(x, s, 1, False))
    for x, a, b, lower in ((0.42912310212965094, 19.99368651125082, 2090.936691674503, False),
                           (40.421708181895745, 30409.649526369034, 29.186411210099248, True),
                           (0.09275610571541415, 25.943375762624026, 8392.325231964263, False),
                           (0.01891444702157642, 38.35197571502861, 39535.97976880219, False),
                           (0.021, 20.3, 50000.0, False), (0.0135, 39.9, 50000.0, False),
                           (0.0125, 39.9, 50000.0, False), (0.0115, 38.7, 50000.0, False),
                           (0.14, 1.7, 5000.0, False), (1e-18, 14.5, 200.0, True)):
        add('betapr', 'p', x, a, b, lower, lambda x=x, a=a, b=b, l=lower: beta_prime('p', x, a, b, l))
    for x, a, b, lower in ((0.5, 1e20, 1e20, True), (0.5, 1e14, 1.00000002e14, True), (0.3, 3e5, 7.01e5, False),
                           (0.02, 2e4, 1e6, True), (2.1e-14, 20283.2, 1e18, False), (1e-13, 20283.2, 1e18, False),
                           (1e-7, 20283.2, 1e18, False)):
        add('beta', 'p', x, a, b, lower, lambda x=x, a=a, b=b, l=lower: beta('p', x, a, b, l))
    for p, a, b, lower in ((0.2, 20283.2, 1e18, True), (0.2, 20283.2, 1e18, False), (0.5, 99999.0, 1e25, True),
                           (-3000.0, 20283.2, 1e18, True), (-3000.0, 20283.2, 1e18, False),
                           (1e-250, 517.3, 1e20, True), (0.9, 17.2, 1e30, True), (0.1, 17.2, 1e100, True)):
        add('beta', 'q', p, a, b, lower, lambda p=p, a=a, b=b, l=lower: beta('q', p, a, b, l))
        add('betapr', 'q', p, a, b, lower, lambda p=p, a=a, b=b, l=lower: beta_prime('q', p, a, b, l))
    return out


def number(v):
    return repr(v).replace('inf', 'INFINITY')


def main():
    text = ['// Generated by dev/validation/silent-failures/special.py. Do not edit.',
            '// {law, function, argument, parameter, parameter, lower tail, log p or quantile}']
    for law, kind, x, p, q, lower, f in rows():
        values = []
        for digits in (DIGITS, DIGITS * 3 // 2):
            # Shapes up to 1e100 cancel in the normalizer.
            with mp.workdps(digits + int(max(mp.log10(max(p, q, 1)), 0)) * 2):
                values.append(f())
        with mp.workdps(60):
            if abs(values[0] - values[1]) > mpf('1e-25') * abs(values[1]):
                raise ArithmeticError((law, kind, x, p, q, values))
            text.append('{Law::%s,\'%s\',%s,%s,%s,%s,%s},' % (
                law, kind, number(x), number(p), number(q), str(lower).lower(), mp.nstr(values[1], 20)))
    text = '\n'.join(text) + '\n'
    if '--check' in sys.argv:
        if TARGET.read_text() != text:
            sys.exit('references differ')
        print(len(text.splitlines()) - 2, 'references agree')
    else:
        TARGET.write_text(text)


if __name__ == '__main__':
    main()
