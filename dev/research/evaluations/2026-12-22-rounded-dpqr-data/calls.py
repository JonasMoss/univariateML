"""Random and constructed calls for the correctly rounded d/p/q."""
import math
import random
from mpmath import mp, mpf
from reference import EXP, WEIBULL, LOGIS, D, P, Q, LOWER, LOG

TINY, HUGE = 2.0**-1074, 1.7976931348623157e308
MODES = [(D, 0), (D, LOG)] + [(f, t | l) for f in (P, Q) for t in (0, LOWER) for l in (0, LOG)]


def clip(v):
    return min(max(v, TINY), HUGE)


def log_uniform(r, low, high):
    v = r.uniform(low, high)
    return clip(math.ldexp(2**(v % 1), math.floor(v)))


def raw(r):
    """A positive double with uniformly random exponent and fraction bits."""
    return math.ldexp(r.getrandbits(53) | 1, r.randint(-1126, 971)) or TINY


def simple(r):
    """Integers, short dyadics, powers of two and short decimals."""
    k = r.randrange(5)
    if k == 0:
        return float(r.randint(1, 40))
    if k == 1:
        return r.randint(1, 255) / 2.0**r.randint(0, 12)
    if k == 2:
        return 2.0**r.randint(-60, 60)
    if k == 3:
        return r.randint(1, 999) / 10.0**r.randint(0, 4)
    return math.ldexp(r.getrandbits(27) | 1, r.randint(-60, 30))


def probability(r, log):
    k = r.randrange(7)
    if k == 0:
        p = r.random() or 0.5
    elif k == 1:
        p = log_uniform(r, -1074, -1)
    elif k == 2:
        p = 1 - log_uniform(r, -53, -1)
    elif k == 3:
        p = 0.5 + r.choice((-1, 1)) * log_uniform(r, -54, -2)
    elif k == 4:
        p = r.randint(1, 99) / 100
    elif k == 5:
        p = 2.0**-r.randint(1, 1074)
    else:
        p = r.randint(1, 1023) / 1024
    if not log:
        return min(max(p, TINY), 1 - 2.0**-53)
    k = r.randrange(4)
    if k == 0:
        return math.log(p) or -TINY
    if k == 1:
        return -log_uniform(r, -1074, 1023)
    if k == 2:
        return -simple(r)
    return -log_uniform(r, -12, 11)


REGIMES = ('ordinary', 'wide', 'raw', 'simple', 'edge')


def random_call(r, family, regime):
    function, flags = r.choice(MODES)
    log = bool(flags & LOG)
    if regime == 'ordinary':
        draw = lambda: math.exp(r.gauss(0, 1))
    elif regime == 'wide':
        draw = lambda: log_uniform(r, -300, 300)
    elif regime == 'raw':
        draw = lambda: raw(r)
    elif regime == 'simple':
        draw = lambda: simple(r)
    else:
        draw = lambda: log_uniform(r, -30, 30)
    # The cumulative hazard or |z| that places x.
    depth = {'ordinary': lambda: r.expovariate(1), 'wide': lambda: log_uniform(r, -300, 10),
             'raw': lambda: log_uniform(r, -1070, 1000), 'simple': lambda: simple(r),
             'edge': lambda: r.uniform(600, 780) if r.random() < .5 else log_uniform(r, -1080, -1000)}[regime]()
    if family == EXP:
        a, b = draw(), 0.0
        x = clip(depth / a)
    elif family == WEIBULL:
        a = draw() if regime in ('simple', 'raw') else math.exp(r.gauss(0, 1.5 if regime != 'wide' else 6))
        b = draw()
        t = math.log(depth) / a
        x = clip(b * math.exp(t)) if abs(t) < 700 else b
        if r.random() < .1:
            x = clip(b * (1 + r.randint(-8, 8) * 2.0**-52))
    else:
        b = draw()
        a = r.choice((-1, 1)) * draw() if r.random() < .9 else 0.0
        x = a + r.choice((-1, 1)) * min(depth * b, HUGE)
        x = min(max(x, -HUGE), HUGE)
    if regime == 'raw' and r.random() < .5:
        x = raw(r) * (r.choice((-1, 1)) if family == LOGIS else 1)
    if regime == 'simple' and r.random() < .7:
        x = simple(r) * (r.choice((-1, 1)) if family == LOGIS else 1)
    if function == Q:
        x = probability(r, log)
    return function | flags | family, x, a, b


def midpoint(v, r):
    """An exact rounding midpoint near v, as an mpf."""
    e = max(mp.mag(v) - 53, -1074)
    return mp.ldexp(2 * mp.floor(mp.ldexp(v, -e)) + 1, e - 1)


def odd53(r):
    return r.getrandbits(52) | (1 << 52) | 1


def product_near_midpoint(r):
    """Odd 53-bit a, b with a*b = (54-bit odd)*2^(k-1)+d, 53+k bits in all, d+1 odd and at most 5."""
    while True:
        a, d, k = odd53(r), r.choice((-2, 2, -4, 4)), r.choice((52, 53))
        b = pow(a, -1, 1 << k) * ((1 << (k - 1)) + d + 1) % (1 << k) | (r.getrandbits(1) << 52 if k == 52 else 0)
        if b >> 52 == 1 and (a * b).bit_length() == 53 + k:
            return a, b


def quotient_near_midpoint(r):
    """53-bit p, a with p/a within 2^-105 relative of a 54-bit odd m."""
    while True:
        m, d = (r.getrandbits(53) | (1 << 53) | 1), r.choice((-3, -1, 1, 3))
        a = pow(m, -1, 1 << 53) * d % (1 << 53)
        if a >> 52:
            p, rest = divmod(m * a - d, 1 << 53)
            if rest == 0 and p >> 53 == 0:
                return p, a
            p, rest = divmod(m * a - d, 1 << 54)
            if rest == 0 and p >> 53 == 0:
                return p, a


def square_near_midpoint(r):
    """Odd 53-bit x with x^2 = (54-bit odd)*2^(k-1)+1+8i, 53+k bits in all, i <= 3."""
    while True:
        k = r.choice((52, 53))
        t = (1 << (k - 1)) + 1 + 8 * r.randint(0, 3)
        x = r.choice((1, 3, 5, 7))
        for j in range(3, k):  # lift x^2 = t from modulo 2^j to 2^(j+1)
            if (x * x - t) % (1 << (j + 1)):
                x += 1 << (j - 1)
        for y in (x, -x, x + (1 << (k - 1)), (1 << (k - 1)) - x):
            for y in (y % (1 << k), y % (1 << k) | (1 << 52)):
                if y >> 52 == 1 and (y * y).bit_length() == 53 + k and (y * y - t) % (1 << k) == 0:
                    return y


def hard_calls(r, n):
    """Yields (name, call). Every construction is described in the report."""
    mp.prec = 700
    both = (0, LOWER)
    for _ in range(n):
        # Logistic: z = (x-m)/s with a tiny m carries 106 bits.
        s, t = math.exp(r.gauss(0, 1)), r.choice((-1, 1)) * math.exp(r.uniform(-3, 5))
        for function, flags in ((D, 0), (D, LOG), (P, 0), (P, LOWER), (P, LOG), (P, LOWER | LOG)):
            z = mpf(t)
            up = z if flags & LOWER else -z
            if function == P:
                v = 1 / (1 + mp.exp(-up))
                M = midpoint(v, r)
                if flags & LOG:
                    M = midpoint(mp.log1p(-mp.exp(-up) / (1 + mp.exp(-up))) if up > 0 else mp.log(v), r)
                    u = mp.exp(M)
                    root = mp.log(u) - mp.log(-mp.expm1(M))
                else:
                    root = mp.log(M) - mp.log(1 - M)
                z = root if flags & LOWER else -root
            else:
                e = mp.exp(-abs(z))
                v = e / (s * (1 + e)**2)
                M = midpoint(v, r) if not flags else -midpoint(-mp.log(v), r) if v < 1 else midpoint(mp.log(v), r)
                f = (mp.exp(M) if flags else M) * mpf(s)  # w/(1+w)^2 = f
                if not 0 < f < mpf(1) / 4:
                    continue
                w = (1 - 2 * f - mp.sqrt(1 - 4 * f)) / (2 * f)
                z = -mp.log(w) * (1 if t > 0 else -1)
            x = float(z * s)
            yield 'logis tuned', (LOGIS | function | flags, x, float(mpf(x) - z * s), s)
        for flags in (0, LOWER, LOG, LOWER | LOG):
            p = -math.exp(r.uniform(-20, 5)) if flags & LOG else r.random()
            logit = mpf(p) - mp.log(-mp.expm1(mpf(p))) if flags & LOG else mp.log(mpf(p) / (1 - mpf(p)))
            v = (s if flags & LOWER else -s) * logit
            M = midpoint(abs(v), r) * mp.sign(v)
            yield 'logis tuned', (LOGIS | Q | flags, p, float(M - v), s)
        # Exponential log density: a tiny x tunes log(rate)-rate*x.
        rate = math.exp(r.uniform(-40, 40))
        v = mp.log(mpf(rate))
        M = midpoint(abs(v), r) * mp.sign(v)
        if M > v:
            M -= mp.ldexp(1, mp.mag(v) - 53)
        yield 'exp tuned', (EXP | D | LOG, float((v - M) / rate), rate, 0.0)
        k = r.choice((1.5, 2.0, 0.75, 3.7))
        x = float(mp.root((v - M) / rate, k + 1))
        yield 'weibull tuned', (WEIBULL | D | LOG, x, k, 1 / rate)
        # Products, quotients and squares next to a midpoint, with a second-order term.
        a, b = product_near_midpoint(r)
        i, j = r.randint(-200, 100), r.choice((-54, -80, -106, -107, -108, -109, -120, -500, -900))
        for flags in (LOWER, LOG, LOWER | LOG, 0):
            call = (P | flags, math.ldexp(b, j - 105 - i), math.ldexp(a, i), 0.0)
            yield 'product', (EXP | call[0], *call[1:])
        q, c = quotient_near_midpoint(r)
        for flags in (LOWER, LOG):
            yield 'quotient', (EXP | Q | flags, math.ldexp(q, j - 53) * (-1 if flags == LOG else 1),
                               math.ldexp(c, i), 0.0)
            yield 'quotient', (WEIBULL | P | flags, math.ldexp(q, j - 53 + i), 1.0, math.ldexp(c, i))
            yield 'product', (WEIBULL | Q | flags, math.ldexp(b, j - 53) * (-1 if flags == LOG else 1),
                               1.0, math.ldexp(a, i))
        y = square_near_midpoint(r)
        for flags in (LOWER, LOG, 0):
            yield 'square', (WEIBULL | P | flags, math.ldexp(y, j // 2 - 52), 2.0, 1.0)
        yield 'square', (WEIBULL | Q | LOG, -math.ldexp(y, r.randint(-60, 0)), 0.5, 2.0**r.randint(-9, 9))
        # An exact midpoint h (54 bits) less h^2/2, down to h = 2^-1000.
        while True:
            c, e = r.getrandbits(27) | (1 << 26) | 1, r.getrandbits(27) | (1 << 26) | 1
            if (c * e).bit_length() == 54 and (c * c).bit_length() == 54:
                break
        shift = r.randint(-500, -10)
        yield 'tie less square', (EXP | P | LOWER, math.ldexp(c, shift), math.ldexp(e, shift), 0.0)
        yield 'tie less square', (WEIBULL | P | LOWER, math.ldexp(c, shift), 2.0, 1.0)
        c = 3 * (r.getrandbits(25) | (1 << 25) | 1)  # f = 3x^2 e^(-x^3) with 3x^2 a midpoint
        while (3 * (c // 3)**2).bit_length() != 54:
            c = 3 * (r.getrandbits(26) | (1 << 25) | 1)
        yield 'tie less square', (WEIBULL | D, math.ldexp(c // 3, r.randint(-500, -40)), 3.0, 1.0)
        # One step off one: S near 1-h with h an odd multiple of 2^-54.
        h = (2 * r.getrandbits(r.randint(1, 40)) + 1) * 2.0**-54
        for flags in both:
            yield 'near one', (EXP | P | flags, h, 1.0, 0.0)
            yield 'near one', (WEIBULL | P | flags, h, 1.0, 1.0)
        yield 'near one', (EXP | D, h / rate, rate, 0.0)
        # Exact ties and exact values: dyadic powers.
        c = r.getrandbits(27) | (1 << 26) | 1
        e = r.randint(-20, 20)
        for flags in (LOG, 0, LOWER, LOG | LOWER):
            yield 'exact power', (WEIBULL | P | flags, math.ldexp(c, e), 2.0, 2.0**r.randint(-9, 9))
            yield 'exact power', (WEIBULL | P | flags, math.ldexp((r.getrandbits(18) | 1)**2, 2 * e), 1.5, 4.0**r.randint(-9, 9))
        yield 'exact power', (WEIBULL | Q | LOG, -math.ldexp(c, e), 0.5, 2.0**r.randint(-9, 9))
        yield 'exact power', (WEIBULL | Q | LOG, -math.ldexp((r.getrandbits(17) | 1)**3, 3 * e), 1.5, 1.0)
        # A = k h/x = 1: k=2 with x = scale^2/2, and k=1 with scale one.
        g = 2.0**r.randint(-30, 30)
        yield 'unit factor', (WEIBULL | D | LOG, g * g / 2, 2.0, g)
        yield 'unit factor', (WEIBULL | D | LOG, abs(simple(r)), 1.0, 1.0)
        # Rational A = 1 with h = x/3 that is not dyadic: k=3, scale^3 = 3x^2.
        yield 'unit factor', (WEIBULL | D | LOG, 3.0 * g**3, 3.0, 3.0 * g**2)
        # Midpoint plus a term e^-|z| that no working precision reaches.
        n54 = (1 << 53) + 2 * r.getrandbits(51)
        u = 2.0**r.randint(-30, 30)
        for sign in (-1, 1):
            for flags in both:
                yield 'infinitesimal', (LOGIS | P | LOG | flags, sign * n54 * u, sign * -u, 1.0)
                yield 'infinitesimal', (LOGIS | P | LOG | flags, sign * n54 * u, sign * u, u)
                yield 'infinitesimal', (LOGIS | Q | LOG | flags, -float(n54), sign * u, u)
            if n54 * u > 1e6:
                yield 'infinitesimal', (LOGIS | D | LOG, sign * n54 * u, sign * -u, 1.0)
        # A huge x beside a rate next to one.
        near = 1 + r.randint(-3, 3) * 2.0**-52
        yield 'long sum', (EXP | D | LOG, math.ldexp(odd53(r), r.randint(0, 960)), near, 0.0)
        yield 'long sum', (LOGIS | D | LOG, math.ldexp(odd53(r), r.randint(0, 960)), r.choice((-1.0, 1.0)), near)
        # Overflow and underflow thresholds.
        for M, e in ((2 * r.randint(0, 3) + 1, -1075), ((1 << 54) - 1, 970)):
            target = mp.ldexp(M, e)
            rate = math.exp(r.uniform(-3, 3)) if e < 0 else math.ldexp(r.uniform(1, 1.9), 1023)
            if target < rate:
                yield 'threshold', (EXP | D, float(-mp.log(target / rate) / rate), rate, 0.0)
            if e < 0:
                h = -mp.log(target)
                yield 'threshold', (EXP | P, float(h / rate), rate, 0.0)
                k = r.choice((0.5, 1.7, 4.0))
                yield 'threshold', (WEIBULL | P, float(rate * mp.root(h, k)), k, rate)
                yield 'threshold', (LOGIS | P | LOWER, float(-h * rate), 0.0, rate)
                yield 'threshold', (EXP | P | LOWER, float(target / 8) or TINY, r.choice((.5, 1., 1.5)), 0.0)
            big = float(mp.ldexp(M, e) / 2**(3 if e > 0 else 0)) or TINY
            yield 'threshold', (EXP | Q | LOG, -big, 0.125 if e > 0 else r.choice((1.5, 2.0, 4.0)), 0.0)
            yield 'threshold', (LOGIS | Q | LOG, -float(n54), r.choice((-1, 1)) * HUGE, HUGE / n54 * r.choice((.5, 1, 2)))
