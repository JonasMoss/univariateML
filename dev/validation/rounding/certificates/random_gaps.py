"""Random unequal empirical quantiles and their one-word neighbours."""
import math
from fractions import Fraction
from random import Random

from mpmath import mp

import stress_even
import stress_extreme
from check_six import request, word

BANDS = ((-1074, -1023), (-1022, -12), (-11, 5), (6, 1020))


def samples(seed=5902, count=48, *, edges=False):
    rng = Random(seed)
    for i in range((count+2)//3):
        # j*b = (n-j)*a. Integer products stay exact even at subnormal
        # exponents. Keep headroom to step a up or down by one word.
        j, r = rng.sample(range(2, 6), 2)
        band = BANDS[i % len(BANDS)]
        if edges:
            # Reproduce the exploratory run, including its extra draw
            # when the significand must be redrawn for a subnormal.
            exponent = rng.choice(band)
            unit = math.ldexp(rng.randrange(2**48, 2**49), exponent-48)
            if exponent < -1022:
                bits = exponent+1074
                unit = math.ldexp(rng.randrange(2**bits, 2**(bits+1)), -1074)
        else:
            exponent = rng.randint(*band)
            bits = min(48, exponent+1074)
            unit = math.ldexp(rng.randrange(2**bits, 2**(bits+1)), exponent-bits)
        a, b = j*unit, r*unit
        family = rng.choice(("gb2", "fpareto"))
        mu = -0.5 if family == "fpareto" else 0.
        w, x, y, z = sorted(rng.sample(range(1, 128), 4))
        data = [w+mu] + [x+mu]*(j-1) + [y+mu]*(r-1) + [z+mu]
        rng.shuffle(data)
        data = tuple(data)
        neighbours = (("exact", a), ("below", math.nextafter(a, 0.)),
                      ("above", math.nextafter(a, math.inf)))
        for t, (label, upper) in enumerate(neighbours):
            if 3*i+t >= count:
                return
            holds = (upper, b, mu) if mu else (upper, b)
            yield label, request(family, data, *holds), (upper, b, data, mu)


def reference(a, b, data, mu, digits=100):
    # Binary64 arithmetic can round a neighbour back onto an integer split.
    split = len(data)*Fraction(a)/(Fraction(a)+Fraction(b))
    try:
        if min(a, b) < 0.01 and split.denominator == 1:
            return stress_even.reference(a, b, data, mu, digits)
        return stress_extreme.reference(a, b, data, mu, digits)
    except (ArithmeticError, ValueError):
        if not 1e-5 <= min(a, b) <= 1:
            raise
        # Near a split the saturated pivot start can overshoot. Start
        # between the two neighbouring logs instead, solving both scores.
        with mp.workdps(digits):
            a, b = mp.mpf(a), mp.mpf(b)
            z = sorted(mp.log(mp.mpf(x)-mu) for x in data)
            j = round(split)
            mid = (z[j-1]+z[j])/2
            y = [x-mid for x in z]
            k0 = len(y)/sum(v*(a if v > 0 else -b) for v in y)

            def scores(t, k):
                r = [a-(a+b)/(1+mp.exp(t+k*v)) for v in y]
                return sum(r), k*sum(v*w for v, w in zip(y, r))-len(y)

            t, k = mp.findroot(scores, (0, k0), tol=mp.power(10, 20-digits), maxsteps=60)
            if k <= 0 or max(map(abs, scores(t, k))) > mp.power(10, 12-digits//2):
                raise ArithmeticError("unresolved neighbouring split")
            peak = max(abs(t+k*v) for v in y)
            return (word(float(k)), word(float(mp.exp(mid-t/k)))), peak >= 64
