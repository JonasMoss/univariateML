"""Deterministic U1 samples for the five joint profiles.

Ordinary cases sample moderate, distinct dyadic observations. Stress cases
rotate through adjacent words, offsets, repeats, exponent extremes, outliers
and symmetry. They remain finite and nonconstant in the original domain.
Boundary cases lack a finite unique fit or violate input requirements.
The mixtures exercise checker limits and do not estimate population rates.
"""
import math
import random
import struct

from wire import Request

FAMILIES = ("weibull", "gumbel", "frechet", "logistic", "loglogistic")
REAL = {"gumbel", "logistic"}


def _word(x):
    return struct.unpack(">Q", struct.pack(">d", x))[0]


def _sample(family, stratum, i, rng):
    real = family in REAL
    mu = rng.randrange(-16, 17) / 8 if family == "frechet" else 0.
    n = 64 if i % 24 == 23 else 16 if i % 12 == 7 else rng.randint(2, 6)
    xs = [mu + j / 4096 for j in rng.sample(
        range(-8192, 8193) if real else range(2048, 12289), n)]

    if stratum == "stress":
        # Vary the cycle phase to avoid coupling one stress type to n=64.
        mode = (i + i // 24) % 8
        a = rng.randrange(1024, 2048) / 1024
        if mode == 0:
            v = mu + a
            if (i // 8) % 2:
                v = math.nextafter(v, math.inf)
            xs = [v, math.nextafter(v, math.inf)]
        elif mode == 1:
            xs = [x + 2.**rng.randint(12, 20) for x in xs]
            xs[0] = mu + a
        elif mode == 2:
            xs = [mu + a] * (n - 1) + [mu + a / 2]
            rng.shuffle(xs)
        elif mode == 3:
            mu = 0.
            k = rng.randint(200, 1000)
            xs = [2.**-k, a, 2.**k]
        elif mode == 4:
            xs = [mu + a + j * 2.**-32 for j in range(n)]
        elif mode == 5:
            # Reverse pairing has an exact common sum or excess product.
            xs = [mu - a, mu, mu + a] if real else [mu + a / 2, mu + a, mu + 2 * a]
        elif mode == 6:
            if family == "frechet":
                # The first exact excess lies between consecutive words.
                mu = -1.
                xs = [2.**-53, a, 2 * a]
            else:
                xs = [a / 2, a, math.nextafter(2 * a, math.inf)]
        else:
            # A change of origin or units without changing relative spread.
            shift = rng.randrange(7, 65)
            xs = [x + shift if real else mu + (x - mu) * shift for x in xs]
    elif stratum == "boundary":
        mode = i % 6
        if mode == 0:
            xs = xs[:1]
        elif mode == 1:
            xs = [xs[0]] * n
        elif mode == 2:
            xs[0] = math.nan
        elif mode == 3:
            xs[-1] = math.inf
        elif mode == 4:
            if real:
                xs = [-0., 0.] + [rng.choice((-0., 0.)) for _ in range(n - 2)]
            else:
                xs[0] = mu
        elif family == "frechet":
            mu = -math.inf
        else:
            xs[0] = -math.inf if real else -abs(xs[0])

    fixed = _word(mu) if family == "frechet" else None
    return Request(family, tuple(map(_word, xs)), fixed)


def cases(count: int, seed: int):
    for family in FAMILIES:
        for stratum in ("ordinary", "stress", "boundary"):
            rng = random.Random(f"{seed}:{family}:{stratum}")
            for i in range(count):
                yield stratum, _sample(family, stratum, i, rng)
