"""Paired local Tukey checks for 2026-12-13-tukey-{branch,joint}.md.

Use b0=1, mu0=0. Evaluate explicit trials, never an optimized profile.
Sign comparisons are strict against zero with no tie tolerance. Check
relative quantile inversion residuals to 2e-12. Floating-point checks
and finite Poisson truncations do not certify any maximum or rate.
"""
import os
for name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np
from scipy.integrate import quad

SEED, REPS, TERMS = 20261213, 160, 65536
SIZES = (1024, 16384, 65536)
INFO = 1 - np.pi**2/12
SHIFT, SHAPE_SHIFT = .5, .25


def depth(u, l):
    return u**l - np.expm1(l*np.log1p(-u))


def invert(x, l):
    # x is normalized inward distance to the nearer fitted edge in (0,1].
    # Newton on log probability against log depth, starting from Q<=2u^l.
    assert 0 < l <= 1 and x.min() > 0 and x.max() <= 1+1e-14
    logu = np.log(.5*x)/l
    for _ in range(5):
        u = np.exp(logu)
        y = depth(u, l)
        err = np.log(y/x)
        if np.max(abs(err)) < 1e-13:
            return u
        logu -= err*y/(l*(u**l + u*(1-u)**(l-1)))
    u = np.exp(logu)
    assert np.max(abs(depth(u, l)/x - 1)) <= 2e-12
    return u


def scores(u, l, left, b, need_shape=True):
    # u may be reflected, left indicates which side supplied the depth.
    v = 1-u
    a, c = u**(l-1), v**(l-1)
    D = l*(a+c)
    grad = l*(1-l)*(a/u-c/v)/D**2
    same = np.sum(grad*left)
    base = -.5*(u.size + grad@depth(u, l))
    ends = (base + np.array([same, np.sum(grad)-same]))/b
    if not need_shape:
        return ends, np.log(2/D).sum()
    # Fixed-endpoint shape score, including movement of inverse quantile.
    lu, lv = np.log(u), np.log1p(-u)
    shape = -1/l-(a*lu+c*lv)/(a+c)-grad*(u*a*lu-v*c*lv)
    return ends, shape


def uniform_trial(U, v, held, factor):
    n = U.size
    l = 1-v/np.sqrt(n)
    y = np.stack((2*U, 2*(1-U)))
    m = y.min(axis=1)
    if held:
        m[:] = m.min()
    gap = factor*v/n**1.5/(2 if held else 1)
    # Form binding gaps exactly before rescaling.
    d = (y-m[:, None])+gap
    hard_width = 2-m.sum()
    b = hard_width/2+gap
    x = np.minimum(*d)/b
    scores_h, log_ratio = scores(invert(x, l), l, d[0] <= d[1], b, False)
    gain = log_ratio - n*np.log1p(2*gap/hard_width)
    if held:
        scores_h = np.array([scores_h.sum()])
    return gain, scores_h


def uniform(U, held):
    n = U.size
    Z = (1+.5*(np.log(U)+np.log1p(-U))).sum()/np.sqrt(n)
    # v=Z/I when separated on the positive side. Use a nonzero probe
    # even on the predicted hard branch, where the limiting gain is negative.
    v = max(Z/INFO, .25)
    gain, _ = uniform_trial(U, v, held, 1.)
    _, lo = uniform_trial(U, v, held, .5)
    _, hi = uniform_trial(U, v, held, 2.)
    return (Z > 0, gain > 0, v*Z-INFO*v*v/2, gain,
            (lo > 0).all() and (hi < 0).all(), Z/INFO >= .25)


def shape_information(l):
    def squared(u):
        x = np.array([u])
        return scores(x, l, x <= .5, 1.)[1][0]**2
    J, err = quad(squared, 0, .5, epsabs=1e-10, epsrel=1e-10)
    assert err < 1e-8
    return 2*J


def fractional_reference(arrivals, l):
    # Cut both processes at the same deterministic Poisson time K.
    # Integral of x^(-l) from zero to K is K^(1-l)/(1-l).
    def cut(K):
        return (1/l-1)*np.array([
            np.sum(1/(row[row <= K]**l+SHIFT))-K**(1-l)/(1-l)
            for row in arrivals])
    return cut(TERMS), cut(TERMS//4)


def bounded(U, l, J, target):
    n = U.size
    r = np.sqrt(n*np.log(n)) if l == .5 else n**l
    left = U <= .5
    u = np.minimum(U, 1-U)
    y = depth(u, l)
    s0, g0 = scores(u, l, left, 1.)
    W = np.sum(g0)/np.sqrt(n)
    ref = s0/r-SHIFT if l == .5 else target
    # A common outward displacement z_L=z_R=.5 allows a direct
    # comparison under all masks. The held-location score is the sum.
    b = 1+SHIFT/r
    x = (y+SHIFT/r)/b
    l1 = l+SHAPE_SHIFT/np.sqrt(n)
    ends, g = scores(invert(x, l1), l1, left, b)
    l2 = l/b  # fitted shape when reported scale is held
    fixed, gf = scores(invert(x, l2), l2, left, b)
    fixed -= l2/(2*b)*np.sum(gf)
    separate, _ = scores(invert(x, l), l, left, b, False)
    return (s0[0]/r, ref[0], ends[0]/r, fixed[0]/r, separate[0]/r,
            (ends/r-ref).sum(), np.sum(g)/np.sqrt(n)-W+SHAPE_SHIFT*J)


def verify_scores():
    # Check ordinary unscaled derivatives independently by central differences.
    U = np.array([.02, .4, .49, .80, .91])
    for l in (.5, .75, .975):
        y = 1+U**l-(1-U)**l

        def ll(hL, hR, p):
            b = 1+(hL+hR)/2
            u = invert(np.minimum(y+hL, 2-y+hR)/b, p)
            return -np.log(b*p*(u**(p-1)+(1-u)**(p-1))).sum()

        ends, g = scores(np.minimum(U, 1-U), l, U < .5, 1.)
        x = np.array([0., 0., l])
        numeric = [(ll(*(x+d))-ll(*(x-d)))/2e-6 for d in 1e-6*np.eye(3)]
        np.testing.assert_allclose(numeric, [*ends, g.sum()], rtol=1e-7)


def report_uniform(rows, n, held):
    positive, trial, prediction, gain, bracket, above_floor = np.array(rows).T
    pos, win, keep = positive > 0, trial > 0, above_floor > 0
    assert np.isfinite(gain).all()
    print(f"{n:5} {'held' if held else 'free'} {pos.sum():3} {win.sum():3} "
          f"{(pos & ~win).sum():3} {(~pos & win).sum():3} "
          f"{np.median(abs(gain[keep]-prediction[keep])):.5f} "
          f"{int(bracket[keep].sum())}/{keep.sum()}", flush=True)


def report_bounded(rows, n, l):
    s0, ref, free, fixed, separate, common, shape = np.array(rows).T
    assert np.isfinite(rows).all()
    def med(x):
        return np.median(abs(x))
    print(f"{l:.2f} {n:5} {np.median(s0): .4f} {np.median(abs(s0)):.4f} "
          f"{med(free-ref):.5f} {med(fixed-ref):.5f} {med(separate-ref):.5f} "
          f"{med(common):.5f} {med(shape):.5f}", flush=True)


if __name__ == "__main__":
    print(f"Seed {SEED}, {REPS} paired samples per row, Poisson time {TERMS}")
    verify_scores()
    rng = np.random.default_rng(SEED)
    samples = {n: [] for n in SIZES}
    changes = []
    for _ in range(REPS):
        # Independent leading spacings from each side. One additional
        # middle spacing completes the Dirichlet construction for even n.
        arrivals = rng.exponential(size=(2, TERMS+4096)).cumsum(axis=1)
        assert (arrivals[:, -1] > TERMS).all()
        middle = rng.exponential()
        ref, small = fractional_reference(arrivals, .75)
        changes.append(abs(ref[0]-small[0]))
        for n in SIZES:
            a = arrivals[:, :n//2]
            u = a/(a[:, -1].sum()+middle)
            samples[n].append((np.concatenate((u[0], 1-u[1])), ref))

    print("Uniform trials only. Gap factors 1/2 and 2. Gain errors and "
          "brackets restricted to Z/I >= .25.")
    print("n location Z_positive trial_positive missed extra median_gain_error brackets")
    for n in SIZES:
        for held in (False, True):
            report_uniform([uniform(U, held) for U, _ in samples[n]], n, held)

    print(f"Median absolute change, left Poisson score at {TERMS//4} vs {TERMS}: "
          f"{np.median(changes):.5f}")
    print("Scores at z_L=z_R=.5, shape shift .25 if independent. "
          "Last five columns are median absolute errors.")
    print("lambda n initial_L_median initial_L_median_abs free_L held_scale_L "
          "held_shape_L held_location_sum shape")
    for l in (.5, .75):
        J = shape_information(l)
        print(f"Fixed-endpoint shape information {J:.8g}")
        for n in SIZES:
            report_bounded([bounded(U, l, J, ref) for U, ref in samples[n]], n, l)
