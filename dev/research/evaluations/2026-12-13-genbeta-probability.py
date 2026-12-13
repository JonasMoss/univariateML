"""Conditional Monte Carlo for §5 of 2026-12-13-genbeta-power.md.

Run OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 ...
Grid brackets and truncation estimates below are mathematical bounds in
exact arithmetic. The implementation uses ordinary floating point. Monte
Carlo errors remain, and this is not an interval arithmetic certificate.
"""
import os
for name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ[name] = "1"

import numpy as np

SEED, REPS, BATCH = 20261214, 196608, 512
K = np.exp(1-np.euler_gamma)
T, CUT, EPS = 128., 3200., .0001
MARK_BINS, SCALE_BINS = 768, 800
RHO, V = 1.02, .8


def truncation():
    # D=t log(R(t)/(t/K-1)). Omitting 0<t-K<EPS costs at most
    # (EPS/K)^K in soft probability, since R>=1.
    small = (EPS/K)**K
    # The discarded Poisson tail of R has mean T exp(-CUT/T) at T.
    # log on [1,infinity), positive part and exp(-positive part) are
    # 1-Lipschitz, so the uniform error in soft probability has mean <=
    marks = T*T*np.exp(-CUT/T)
    # For b=T*RHO^j, a win on [b,RHO*b] requires S(b)<RHO*b/K.
    # E exp(-V S(b)) = exp(-V-b Ein(V)), including the mark at 0.
    # An even partial sum underestimates Ein(.8) by alternation.
    ein, term = 0., 1.
    for j in range(1, 17):
        term *= -V/j
        ein -= term/j
    rate = ein-RHO*V/K
    assert rate > 0
    large = np.exp(-V-T*rate)/(-np.expm1(-T*rate*(RHO-1)))
    return small, marks, large


def mark_weights(rng, edges, count):
    # A unit-rate Poisson process restricted to [0,CUT], independently
    # per row. Conditional on counts its points are independent uniforms.
    sizes = rng.poisson(CUT, count)
    x = rng.uniform(0, CUT, sizes.sum())
    pos = np.log1p(x)*(MARK_BINS/np.log1p(CUT))
    idx = pos.astype(np.int64)
    w = (x-edges[idx])/(edges[idx+1]-edges[idx])
    stride = MARK_BINS+1
    flat = idx+np.repeat(np.arange(count)*stride, sizes)
    weights = np.bincount(flat, 1-w, minlength=count*stride)
    weights += np.bincount(flat+1, w, minlength=count*stride)
    return weights.reshape(count, stride)


def kernels(edges, t):
    # At each t bound exp(-x/t) by interpolation at consecutive marks
    # l,r. Convexity gives an upper bound. Subtract from both nodes at
    # least (r-l)^2 max f'' / 8 to get a lower bound.
    upper = np.exp(-edges[:, None]/t)
    loss = upper[:-1]*(np.diff(edges)[:, None]/t)**2/8
    penalty = np.zeros_like(upper)
    penalty[:-1] = loss
    np.maximum(penalty[1:], loss, out=penalty[1:])
    return upper, upper-penalty


def soft(d):
    return np.exp(-np.maximum(0., d))


def bounds(weights, t, upper, lower):
    # g=t log R(t) is increasing and convex (perspective of log-sum-exp).
    # h=-t log(t/K-1) has h''=(2K-t)/(t-K)^2.
    g_hi = t*np.log1p(weights@upper)
    g_lo = t*np.log1p(np.maximum(0., weights@lower))
    h = -t*np.log(t/K-1)
    # On [t_i,t_{i+1}], extend the previous secant as a minorant
    # using the upper left ordinate and lower right ordinate. Slope 0
    # is also valid. Bound h below by its chord minus curvature loss.
    dt = np.diff(t)
    slope = np.zeros_like(g_hi[:, :-1])
    slope[:, 1:] = np.maximum(0., (g_lo[:, 1:-1]-g_hi[:, :-2])/dt[:-1])
    curvature = np.maximum(0., 2*K-t[:-1])/(t[:-1]-K)**2
    minor = (g_lo[:, :-1]+np.minimum(h[:-1], h[1:]+dt*slope)
             -curvature*dt**2/8)
    low = soft(np.min(g_hi+h, axis=1))
    high = soft(np.min(minor, axis=1))
    assert np.all(high+1e-12 >= low)
    # Single-trial control at t=3<K*2, with a known exact expectation.
    j = np.searchsorted(t, 3.)
    assert t[j] == 3.
    control_lo, control_hi = soft(g_hi[:, j]+h[j]), soft(g_lo[:, j]+h[j])
    return np.column_stack((low, high, control_lo, control_hi))


if __name__ == "__main__":
    rng = np.random.default_rng(SEED)
    edges = np.expm1(np.linspace(0, np.log1p(CUT), MARK_BINS+1))
    edges[-1] = CUT
    t = np.sort(np.append(K+np.geomspace(EPS, T-K, SCALE_BINS+1), 3.))
    t[-1] = T
    upper, lower = kernels(edges, t)
    samples = []
    for start in range(0, REPS, BATCH):
        weights = mark_weights(rng, edges, min(BATCH, REPS-start))
        samples.append(bounds(weights, t, upper, lower))
    low, high, c_lo, c_hi = np.concatenate(samples).T
    exact = (3/K-1)**3*np.exp(-3*np.euler_gamma)/6
    small, marks, large = truncation()

    def report(name, x):
        print(f"{name:<30} mean {x.mean():.9f}   MC SE {x.std(ddof=1)/np.sqrt(REPS):.9f}")

    print(f"Seed {SEED}, {REPS} independent point clouds, batch {BATCH}")
    print(f"Truncation errors (expectations): small {small:.3g}, marks {marks:.3g}, large {large:.3g}")
    print(f"Single-trial exact soft probability {exact:.9f}")
    report("Single trial midpoint", (c_hi+c_lo)/2)
    report("Hard, no control midpoint", 1-(low+high)/2)
    # Use twice the centered single-trial probability as a control variate.
    # The coefficient was fixed after a separate pilot with seed 20261213.
    # Omitting marks can only increase either soft probability. Small
    # and large scales affect the maximum only, not the t=3 control.
    lower = 1-2*exact-high+2*c_lo-small-large-2*marks
    upper = 1-2*exact-low+2*c_hi+marks
    report("Hard lower estimator", lower)
    report("Hard upper estimator", upper)
    report("Hard midpoint", (lower+upper)/2)
    report("Bracket width", upper-lower)
