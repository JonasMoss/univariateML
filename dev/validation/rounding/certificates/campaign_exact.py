"""Stratified U1 inputs for all 14 exact fits.

Ordinary samples have moderate distinct values. Stress samples use adjacent
floats, signed cancellation, extreme exponents or large counts, with valid
inputs even when rounding leaves the domain or overflows. Boundary samples
mix invalid data and holds, constant samples and support endpoints. These
are constructed probes, not draws from the fitted distributions.
"""
import math
import random
import struct
import sys

from wire import EXACT, Request


MAX_INT = 2**63 - 1
MIN_INT = -2**63
MAX_FLOAT = sys.float_info.max
TINY = math.ulp(0.)
COUNTS = {"poisson", "geometric", "binomial", "negbinomial", "discrete_laplace"}
SIZES = (2, 3, 4, 5, 6, 16, 2, 3, 4, 5, 6, 2, 3, 4, 5, 6, 16, 2, 3, 4, 5, 6, 2, 64)


def _bits(x):
    return struct.unpack(">Q", struct.pack(">d", x))[0]


def _integer(x):
    return x % 2**64


def _counts(family, group, i, n, rng):
    size = rng.randint(10, 100)
    fixed = None
    if family == "binomial":
        fixed = size
    elif family == "negbinomial":
        fixed = rng.uniform(.125, 10)
    elif family == "discrete_laplace":
        fixed = rng.randint(-10, 10)
    xs = rng.sample(range(size + 1), 2) + [rng.randrange(size + 1) for _ in range(n - 2)]
    if group == "stress":
        # Concentrate on both sides of the binary64 integer precision limit.
        high = (MAX_INT, 2**53 + 1, 2**54 - 1, MAX_INT - rng.randrange(1024))[i % 4]
        xs = [high, high - 1] + [high - rng.randrange(4096) for _ in range(n - 2)]
        if family == "binomial":
            fixed = high
            if i % 2:
                xs[1] = 0
        elif family == "negbinomial":
            fixed = (TINY, MAX_FLOAT, sys.float_info.min, 2.**53)[i % 4]
        elif family == "discrete_laplace":
            fixed = MIN_INT
            xs[-1] = rng.randrange(MIN_INT, 0)
    elif group == "boundary":
        if family == "discrete_laplace":
            xs = [fixed] * n
            if i % 2:
                xs[0] += 1
        elif i % 4 == 0:
            xs[0] = rng.choice((-1, MIN_INT))
        elif family == "binomial":
            if i % 4 == 1:
                xs[0] = size + 1
            else:
                xs, fixed = [0] * n, (0 if i % 4 == 2 else -1)
        elif family == "negbinomial":
            fixed = 0. if i % 4 != 3 else rng.choice((-1., math.inf, math.nan))
            if i % 4 == 2:
                xs = [0] * n
        else:
            xs = [0] * n
            if i % 4 == 3:
                xs[0] = 1
    encode = _bits if family == "negbinomial" else _integer
    return Request(family, tuple(map(_integer, xs)), None if fixed is None else encode(fixed))


def _continuous(family, group, i, n, rng):
    positive = family in ("exponential", "rayleigh")
    held_scale = family in ("normal_mean", "halfnormal_center")
    held_center = family in ("normal_sd", "halfnormal_spread", "laplace")
    xs = [rng.uniform(.25, 8.) for _ in range(n)]
    if not positive:
        xs[0] *= -1
    if group == "stress":
        if i % 4 == 0:
            # Half the observations are one ulp higher for midpoint means.
            x = math.ldexp(1., rng.randrange(-1022, 1024))
            if i % 8:
                x = math.nextafter(x, math.inf)
            xs = [x] * ((n + 1) // 2) + [math.nextafter(x, math.inf)] * (n // 2)
        elif i % 4 == 1:
            xs = [TINY * rng.randint(1, 100)] * (n - 1)
            xs.append(xs[0] + TINY)
        elif i % 4 == 2:
            xs = [MAX_FLOAT, TINY if positive else -MAX_FLOAT] + [TINY] * (n - 2)
        else:
            xs = [math.ldexp(x, rng.randrange(-1022, 1020)) for x in xs]

    fixed = None
    if held_scale:
        fixed = rng.uniform(.125, 4.) if group != "stress" else (TINY if i % 2 else MAX_FLOAT)
    elif held_center:
        fixed = min(xs) if family == "halfnormal_spread" else xs[0]
        if group == "ordinary":
            fixed -= rng.uniform(.125, 3.)

    if group == "boundary":
        if i % 4 == 0:
            xs[rng.randrange(n)] = rng.choice((math.nan, math.inf, -math.inf))
        elif i % 4 == 1:
            xs = [rng.choice((0., -0.)) for _ in xs]
            if held_center:
                fixed = -0.
        elif positive:
            xs[0] = -TINY if i % 4 == 2 else 0.
        elif fixed is None:
            xs = [xs[0]] * n
        elif i % 4 == 2:
            fixed = math.inf
        elif held_scale:
            fixed = -0.
        elif family == "halfnormal_spread":
            fixed = math.nextafter(min(xs), math.inf)
        else:
            xs = [fixed] * n

    return Request(family, tuple(map(_bits, xs)), None if fixed is None else _bits(fixed))


def cases(count: int, seed: int):
    streams = [(group, family, random.Random(f"{seed}:{group}:{family}"))
               for group in ("ordinary", "stress", "boundary") for family in sorted(EXACT)]
    for i in range(count):
        n = SIZES[i % len(SIZES)]
        for group, family, rng in streams:
            generate = _counts if family in COUNTS else _continuous
            yield group, generate(family, group, i, n, rng)
