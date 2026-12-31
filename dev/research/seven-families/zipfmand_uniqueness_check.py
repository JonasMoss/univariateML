#!/usr/bin/env python3
"""Checks for zipfmand-uniqueness.md. Fixed inputs, single thread, under a minute.

Rigorous (python-flint ball arithmetic, exact rationals): held_tie, joint_tie, flat_set.
Exploratory floating point only: refine, entropy_search.
"""
import sys
from fractions import Fraction as Q

import mpmath as mp
import numpy as np
from flint import arb, ctx, fmpq

ctx.prec = 160


def ball(x):
    x = Q(x)
    return arb(fmpq(x.numerator, x.denominator))


def hull(lo, hi):
    lo, hi = Q(lo), Q(hi)
    return arb(ball((lo + hi) / 2), ball((hi - lo) / 2).upper())


def total(xs):
    return sum(xs, arb(0))


def loglik(n, s, v):
    """Sum of n_k log p_k for the law (s, v). s may be a ball."""
    logs = [(k + v).log() for k in range(1, len(n) + 1)]
    z = total((-s * a).exp() for a in logs)
    return -s * total(c * a for c, a in zip(n, logs)) - sum(n) * z.log()


def bracket_sup(n, h, lo, hi):
    """Upper bound for sup over real th of -th n.h - |n| log sum exp(-th h).

    The function is concave. Its slope is checked positive at lo and negative at hi,
    so the maximum lies between them and below the tangent at lo.
    """
    def value(th):
        z = total((-th * a).exp() for a in h)
        nh = total(c * a for c, a in zip(n, h))
        mean = total(a * (-th * a).exp() for a in h) / z
        return -th * nh - sum(n) * z.log(), sum(n) * mean - nh

    lo, hi = ball(lo), ball(hi)
    g, d = value(lo)
    e = value(hi)[1]
    assert d > 0 and e < 0
    return g + d * (hi - lo)


# ---------------------------------------------------------------- held power

HELD = (1, 5, 0, 0, 4)


def shift_sup_below(n, s, lo, hi, target):
    """Prove l(s, t) < target for every t = (v+1)/(v+2) in [lo, hi], s < 0."""
    a, tot, ks = -ball(s), sum(n), range(1, len(n) + 1)
    n1 = n[0]

    def parts(t):
        # b_k = t + (k-1)(1-t) is proportional to k + v
        return [t + (k - 1) * (1 - t) for k in ks]

    def upper(l, r):
        if l == 0:  # rank one has weight t^a, increasing in t
            t = hull(l, r)
            b = parts(t)
            z = total((a * x.log()).exp() for x in b[1:])
            first = n1 * a * ball(r).log()
            return first + a * total(c * x.log() for c, x in zip(n[1:], b[1:])) - tot * z.log()
        m = (l + r) / 2
        b, c = parts(ball(m)), parts(hull(l, r))
        g = a * total(q * x.log() for q, x in zip(n, b)) - tot * total(
            (a * x.log()).exp() for x in b).log()
        z = total((a * x.log()).exp() for x in c)
        d = a * total(q * (2 - k) / x for q, k, x in zip(n, ks, c)) - tot * a * total(
            (2 - k) * ((a - 1) * x.log()).exp() for k, x in zip(ks, c)) / z
        return g + abs(d) * ball((r - l) / 2)

    todo, boxes = [(Q(lo), Q(hi))], 0
    while todo:
        l, r = todo.pop()
        boxes += 1
        assert boxes < 20000
        if upper(l, r) < target:
            continue
        m = (l + r) / 2
        todo += [(l, m), (m, r)]
    return boxes


def held_tie():
    n = HELD
    left, wall, right = Q(-93, 100), Q(-2, 5), Q(15, 4)
    sa, sb = Q(-41, 200), Q(-19, 100)
    cut = (wall + 1) / (wall + 2)
    uniform = -sum(n) * ball(len(n)).log()
    # (i) for every s in [sa, sb] the law at v = 15/4 beats the wall and the uniform limit
    steps = 300
    for i in range(steps):
        s = hull(sa + (sb - sa) * i / steps, sa + (sb - sa) * (i + 1) / steps)
        q = loglik(n, s, ball(right))
        assert q > uniform and q > loglik(n, s, ball(wall)), i
    # (ii) at sa the right side wins, at sb the left side wins
    b1 = shift_sup_below(n, sa, 0, cut, loglik(n, ball(sa), ball(right)))
    b2 = shift_sup_below(n, sb, cut, 1, loglik(n, ball(sb), ball(left)))
    print(f"held power: counts {n}, tie for some s in ({float(sa)}, {float(sb)}), "
          f"{steps} + {b1} + {b2} boxes, PROVED")


def refine():
    """Floating-point location of the held tie and of a joint tie."""
    mp.mp.dps = 30

    def ll(n, s, v):
        w = [(k + v) ** (-s) for k in range(1, len(n) + 1)]
        z = mp.fsum(w)
        return mp.fsum(c * mp.log(x / z) for c, x in zip(n, w) if c)

    def dv(n, s, v):
        return mp.diff(lambda x: ll(n, s, x), v)

    s, v, w = mp.findroot(
        lambda s, v, w: [dv(HELD, s, v), dv(HELD, s, w), ll(HELD, s, v) - ll(HELD, s, w)],
        (mp.mpf("-0.2"), mp.mpf("-0.93"), mp.mpf("3.757")))
    print("held power, numerics: s =", mp.nstr(s, 12), " v =", mp.nstr(v, 12), mp.nstr(w, 12),
          " log likelihood", mp.nstr(ll(HELD, s, v), 12))


# ---------------------------------------------------------------- both shapes free

JOINT = (6, 0, 6, 7, 0, 0, 0, 4)


def joint_tie():
    n, ranks = JOINT, range(1, len(JOINT) + 1)
    p = (Q(1623, 10000), Q(-9873, 10000))
    q = (Q(16735, 10000), Q(61182, 10000))
    wall = Q(-2, 5)
    lp, lq = (loglik(n, ball(s), ball(v)) for s, v in (p, q))
    low = min(lp.lower(), lq.lower())
    # every law on the wall v = -2/5, for all real s
    up_wall = bracket_sup(n, [(k + ball(wall)).log() for k in ranks], Q(42, 100), Q(43, 100))
    # every geometric law, for all real rates
    up_geo = bracket_sup(n, [arb(k) for k in ranks], Q(16, 100), Q(17, 100))
    # laws (a, c, ..., c) with a + 7c = 1, maximized at a = n_1/n
    tot = sum(n)
    a = ball(Q(n[0], tot))
    up_face = n[0] * a.log() + (tot - n[0]) * ((1 - a) / (len(n) - 1)).log()
    for u in (up_wall, up_geo, up_face):
        assert u < low
    print(f"joint: counts {n}, l(p) = {lp.str(10)}, l(q) = {lq.str(10)}")
    print(f"       wall <= {up_wall.str(8)}, geometric <= {up_geo.str(8)}, "
          f"first-rank face = {up_face.str(8)}, PROVED")


# ---------------------------------------------------------------- flat set

def flat_set():
    # s = -1, N odd, every observation at the median rank: p_c does not depend on v
    for size in range(3, 40, 2):
        c = (size + 1) // 2
        for v in (Q(-1, 2), Q(0), Q(7, 3)):
            assert (c + v) / sum(k + v for k in range(1, size + 1)) == Q(1, size)
    print("flat set at s = -1: exact")


# ---------------------------------------------------------------- entropy search

def entropy_search():
    """Look for two rational parameter pairs with one entropy. Floating point, no proof."""
    vs = sorted({Q(a, b) for b in range(1, 7) for a in range(1 - b, 20 * b + 1)})
    ss = sorted({Q(a, b) * e for b in (1, 2, 3) for a in range(1, 8 * b + 1) for e in (1, -1)})
    f = np.longdouble
    v = np.array([f(x.numerator) / x.denominator for x in vs])
    laws = hits = 0
    for size in range(4, 21):
        logs = np.log(np.arange(1, size + 1).astype(f)[:, None] + v)
        rows = []
        for s in ss:
            a = -(f(s.numerator) / s.denominator) * logs
            a -= a.max(0)
            w = np.exp(a)
            z = w.sum(0)
            rows.append(np.log(z) - (w * a).sum(0) / z)
        h = np.sort(np.array(rows).ravel())
        h = h[h > 1e-6]
        laws += len(h)
        hits += int((np.diff(h) < 1e-16).sum())
    print(f"entropy search, numerics: {laws} rational laws on 4 to 20 ranks, "
          f"{hits} pairs closer than 1e-16")


if __name__ == "__main__":
    held_tie()
    joint_tie()
    flat_set()
    refine()
    entropy_search()
    sys.exit(0)
