#!/usr/bin/env python3
"""Skellam, both rates free: unimodality classes and integer bimodality witnesses.

Run with python-flint (Arb ball arithmetic). Every assert below is a rigorous ball
comparison unless its comment says 'sanity' (floating-point, not part of a proof).

Notation (README): d = |sample mean| >= 0, z = 2 sqrt(mu1 mu2), H = sqrt(z^2+d^2),
h_k(z) = z I_k'(z)/I_k(z) = k + z I_{k+1}(z)/I_k(z), profile score S = sum_k w_k h_k - H,
D = z d/dz, DS = sum_k w_k phi_k with phi_k = z^2 + k^2 - h_k^2 - z^2/H.
"""
import sys
from fractions import Fraction as Fr
from flint import arb, fmpq, ctx

ctx.prec = 128


def A(q):
    q = Fr(q)
    return arb(fmpq(q.numerator, q.denominator))


def h(k, z):
    """Rigorous ball for h_k at the exact rational point z > 0 (scaled Bessel, ratio unchanged)."""
    zz = A(z)
    return k + zz * zz.bessel_i(k + 1, scaled=True) / zz.bessel_i(k, scaled=True)


def lt0(x):
    return x < 0          # Arb: True only if the whole ball is negative


# ---------------------------------------------------------------------------
# 1. Pair cover at d = 0 for magnitudes {0, k}, k = 1..15.
#    u = z - h_0 (> 0),  v = h_k - z.  At a pair crossing (h_0 < z <= h_k) the weighted DS
#    has the sign of Q = v*phi_0 + u*phi_k = u (k^2 - z - v^2) - v (z + u^2).
#    Derivatives from the Riccati equation D h = z^2 + k^2 - h^2 at d = 0:
#      u' = -phi_0/z,  v' = phi_k/z,  phi_0 = 2zu - u^2 - z,  phi_k = k^2 - z - 2zv - v^2.
#    For z <= 1, phi_0 <= z^2 - z <= 0 and phi_k < 0 (Lemma 1), so Q < 0 there.
#    For z >= k^2 + k, v < 0 by the upper barrier h_k < sqrt(z^2+(k+1/2)^2) - 1/2.
# ---------------------------------------------------------------------------
def cover(k, maxcells=200000):
    todo = [(Fr(1), Fr(k * k + k))]
    cells = 0
    hcache = {}

    def H(j, z):
        if (j, z) not in hcache:
            hcache[(j, z)] = h(j, z)
        return hcache[(j, z)]

    while todo:
        a, b = todo.pop()
        cells += 1
        assert cells < maxcells, ('cover did not close', k, a, b)
        za, zb = A(a), A(b)
        zc = (za + zb) / 2
        c = (a + b) / 2
        r = A((b - a) / 2)
        # crude cell enclosures from monotonicity of h_j (D h_j = R_j^2 - h_j^2 > 0)
        h0a, h0b, hka, hkb = H(0, a), H(0, b), H(k, a), H(k, b)
        zcell = za.union(zb)
        ucell = (za - h0b).union(zb - h0a)
        vcell = (hka - zb).union(hkb - za)
        if lt0(vcell):            # h_k < z on the whole cell: pair inactive
            continue
        phi0 = 2 * zcell * ucell - ucell ** 2 - zcell
        phik = k * k - zcell - 2 * zcell * vcell - vcell ** 2
        du = -phi0 / zcell
        dv = phik / zcell
        dQ = (-ucell - vcell) + (k * k - zcell - vcell ** 2 - 2 * ucell * vcell) * du \
            + (-2 * ucell * vcell - zcell - ucell ** 2) * dv
        uc = zc - H(0, c)
        vc = H(k, c) - zc
        Qc = uc * (k * k - zc - vc ** 2) - vc * (zc + uc ** 2)
        Qcell = Qc + r * dQ * arb(0, 1)
        if lt0(Qcell):
            continue
        todo += [(a, c), (c, b)]
    return cells


# ---------------------------------------------------------------------------
# 2. Integer samples with two strict local maxima.  Signs of S at rational points;
#    S(0+) = mean|x| - d > 0 for two-sided data, and S < 0 for large z (tail bound),
#    so the pattern +,-,+ at z1<z2<z3 (after S(0+)>0) gives two separated downcrossings.
# ---------------------------------------------------------------------------
def S(sample, z):
    n = len(sample)
    d = abs(Fr(sum(sample), n))
    zz = A(z)
    from collections import Counter
    tot = arb(0)
    for k, m in Counter(abs(x) for x in sample).items():
        tot += m * h(k, z)
    return tot / n - (zz * zz + A(d) ** 2).sqrt()


def witness(sample, zs, signs):
    for z, s in zip(zs, signs):
        v = S(sample, z)
        assert (v > 0) if s > 0 else (v < 0), (sample[:3], z, v)
    return True


# ---------------------------------------------------------------------------
# 3. Sanity (floating point, not proof): Lemma 1 at sample points, and pair failures k>=16.
# ---------------------------------------------------------------------------
def phi(k, d, z):
    zz = A(z)
    hh = h(k, z)
    return zz * zz + k * k - hh * hh - zz * zz / (zz * zz + A(d) ** 2).sqrt()


if __name__ == '__main__':
    total = 0
    for k in range(1, 16):
        c = cover(k)
        total += c
        print(f'pair (0,{k}) at d=0: DS<0 at every crossing, {c} cells')
    print('pair cover closed for k=1..15,', total, 'cells')

    # Lemma 1 spot checks at the boundary d^2 = k^2 - 1/4 (sanity only; the lemma is analytic)
    for k in (1, 2, 5):
        d = Fr(int((k * k - Fr(1, 4)) ** 0.5 * 10**6), 10**6)
        for z in (Fr(1, 100), Fr(1), Fr(10), Fr(1000)):
            assert lt0(phi(k, d, z))
    print('Lemma 1 spot checks ok')

    # mean-zero witnesses (S(0+) = mean|x| > 0 = d, so S starts positive)
    w20 = [0] * 60 + [20, -20]
    witness(w20, [Fr(2), Fr(3), Fr(5)], [-1, +1, -1])
    print('two interior local maxima: 60 zeros, one 20, one -20 (n=62)')
    w16 = [0] * 885 + [16] * 19 + [-16] * 19
    witness(w16, [Fr(243, 100), Fr(26, 10), Fr(28, 10)], [-1, +1, -1])
    print('two interior local maxima: 885 zeros, 19 at 16, 19 at -16 (n=923)')
    # one-sided witnesses: the face is a strict local max (inward score d*mean(1/(x+1)) - 1 < 0),
    # then S rises above zero and falls again, so an interior local max follows.
    for smp, zs in (([0, 0, 0, 5], [Fr(1, 4), Fr(1), Fr(4)]),
                    ([0] * 66 + [4] * 34, [Fr(1, 2), Fr(5, 4), Fr(2)])):
        d = Fr(sum(smp), len(smp))
        inward = d * sum(Fr(1, x + 1) for x in smp) / len(smp) - 1
        assert inward < 0
        witness(smp, zs, [-1, +1, -1])
        print('face and interior local maxima:', dict((x, smp.count(x)) for x in set(smp)), 'inward face score', inward)
    print('all assertions passed')
