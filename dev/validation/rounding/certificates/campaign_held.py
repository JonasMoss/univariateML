"""Deterministic probes for the ten held profiles, not population draws.

Ordinary cases use compact dyadic samples and moderate holds. Stress keeps
the conditional maximum finite, probing adjacent words, extreme predictors,
near collapse, Fréchet excesses and exact or broken logistic reflection.
Boundary mixes invalid inputs and collapsed fits with valid constant centers.
"""
import math
import random
import struct

from wire import HELD, HELD_FRECHET, HELD_LOGGED, Request


def _word(x):
    return struct.unpack(">Q", struct.pack(">d", x))[0]


def _case(family, stratum, i, rng):
    logged = family in HELD_LOGGED
    frechet = family in HELD_FRECHET
    center = family.endswith("_scale" if logged else "_location")
    n = (64 if i % 24 == 23 else 16 if i % 8 == 7 else rng.randint(2, 6))
    mu = rng.choice((-1., -.25, 0., .5, 2.)) if frechet else 0.
    fixed = rng.randint(12, 32) / 16
    if not logged and not center:
        fixed = rng.randint(-12, 12) / 16
    grid = range(12, 49) if logged else range(-32, 33)
    xs = [mu + j / 16 for j in rng.sample(grid, 2)]
    xs.extend(mu + rng.choice(grid) / 16 for _ in range(n - 2))

    if stratum == "stress":
        choice = i % 8
        if choice in (0, 1):
            # Opposite midpoint parities for logistic location and the
            # order-one Weibull power mean. Near collapse for free shape.
            mu = 0.
            a = 1. if choice == 0 else math.nextafter(1., math.inf)
            xs = [a, math.nextafter(a, math.inf)]
            fixed = 1. if center else a
        elif choice == 2:
            xs[-1] = mu + (2.**-15 if logged else -128.)
        elif choice == 3:
            xs[-1] = mu + 2.**15
        elif choice == 4:
            fixed = 2.**-12 if center else 1.
            if not center:
                xs = [mu + 1.] * (n - 1) + [mu + 1. + 2.**-12]
        elif choice == 5:
            # The first Fréchet excess differs from 1 by exactly half an ulp.
            if frechet:
                mu, xs = -1., [2.**-53, 1., 2.]
            elif logged:
                xs = [.25, .5, 2., 4.]
            else:
                xs = [-2., -1., math.nextafter(1., 2.), 2.]
        elif choice == 6:
            fixed = 2.**12 if center else 2.**-14
        else:
            # Multiplicative or additive pairing, with repeated observations.
            a, b = (.5, 2.) if logged else (-1., 1.)
            xs = [mu + a] * (n // 2) + [mu + b] * (n // 2)
    elif stratum == "boundary":
        choice = i % 8
        if choice == 0:
            xs = [mu + fixed] * n
        elif choice == 1:
            fixed = -0. if logged or center else math.inf
        elif choice == 2:
            xs[0] = mu if logged else math.inf
        elif choice == 3:
            xs[-1] = math.nan
        elif choice == 4:
            if frechet:
                mu = -math.inf
            else:
                fixed = math.nan
        elif choice == 5:
            xs = [mu + 1.]
        elif choice == 6:
            xs[0] = math.nextafter(mu, -math.inf) if logged else -math.inf
        else:
            fixed = -1. if logged or center else -0.
            if not logged and not center:
                xs = [0., -0.]
    return Request(family, tuple(map(_word, xs)), _word(fixed), _word(mu) if frechet else None)


def cases(count: int, seed: int):
    streams = [(family, stratum, random.Random(f"{seed}/{family}/{stratum}"))
               for family in sorted(HELD) for stratum in ("ordinary", "stress", "boundary")]
    for i in range(count):
        for family, stratum, rng in streams:
            yield stratum, _case(family, stratum, i, rng)
