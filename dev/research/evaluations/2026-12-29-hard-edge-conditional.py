"""Independent gap conditioning for #87, including Student trial bounds.

The Newton iterations propose trials only. A positive gain after the series
allowance supplies a lower bound on smooth selection. Missing a better
location or width can only reduce this bound. See the accompanying note.
"""
import sys

import numpy as np
from scipy.special import gammaln, log_ndtr, stdtr


def kernel(z, m):
    if not m:  # Gaussian
        p = log_ndtr(z)
        f = -.5*(z*z + np.log(2*np.pi))
        r = z
    else:  # Student cdf with m = truth df + 1
        p = np.log(stdtr(m, z))
        f = gammaln((m+1)/2) - gammaln(m/2) - .5*np.log(m*np.pi) - (m+1)/2*np.log1p(z*z/m)
        r = (m+1)*z/(m+z*z)
    w = np.exp(f-p)
    return p, w, w*(w+r)


def contact(v, m, start):
    """Solve B = B_d = B_a = 0 on a prefix. The origin precedes gap + v."""
    x = np.tile(np.array(start, dtype=float), (len(v), 1))
    for _ in range(12):
        g, d, a = x.T
        z = np.column_stack((-d/a, (v+(g-d)[:, None])/a[:, None]))
        p, w, h = kernel(z, m)
        q = z*h-w
        # Multiply each Jacobian row by a.
        def total(y):
            return y.sum(axis=1)
        f = np.array([d+total(p), a-total(w), -total(z*w)])
        jac = np.array([[total(w)-w[:, 0], f[1], f[2]],
                        [total(h)-h[:, 0], -total(h), a-total(z*h)],
                        [total(q)-q[:, 0], -total(q), -total(z*q)]]).transpose(2, 0, 1)
        det = np.linalg.det(jac)
        good = (abs(det) > 1e-12) & (np.max(abs(f), axis=0) > 1e-11)
        if not good.any():
            break
        dx = np.linalg.solve(jac[good], (f.T*a[:, None])[good, :, None])[:, :, 0]
        dx /= np.maximum(1., np.max(abs(dx)/[3, 3, 2], axis=1))[:, None]
        x[good] = np.clip(x[good]-dx, [-5, .69, .1], [30, 40, 40])
    return x


def verify(v, m, x, slope):
    """Re-evaluate with more marks. Increase the gap until a strict win."""
    g, d, a = x.T.copy()
    n = v.shape[1]
    g = np.maximum(g, 0.)
    # Remote marks V_j >= slope*j. Bound the loss uniformly for g >= 0.
    z = (slope*n-d)/a
    assert np.all(z >= 1)
    if m:
        log_c = gammaln((m+1)/2)-gammaln(m/2)-.5*np.log(m*np.pi)+(m-1)/2*np.log(m)
        tail = 2*np.exp(log_c-m*np.log(z))*(1+z*a/(slope*(m-1)))
    else:
        tail = 2*np.exp(-z*z/2)/np.sqrt(2*np.pi)/z/(-np.expm1(-slope*z/a))
    base = d + kernel(-d/a, m)[0]
    wins = np.zeros(len(v))
    todo = np.arange(len(v))
    for _ in range(6):
        if not len(todo):
            break
        t = todo
        p, w, _ = kernel((v[t]+(g[t]-d[t])[:, None])/a[t, None], m)
        deficit = tail[t] - base[t] - p.sum(axis=1)
        good = deficit < -1e-9
        wins[t[good]] = np.exp(-g[t[good]])
        step = 1.02*(np.maximum(0., deficit)+2e-9)*a[t]/np.maximum(1e-12, w.sum(axis=1))
        g[t] += step
        todo = t[~good]
    return wins


def run(m, size):
    rng = np.random.default_rng(2026122988)
    results = []
    n, slope = (2048, .86) if m else (256, .60)
    for i in range(0, size, 256):
        v = np.zeros((min(size-i, 256), n))
        v[:, 1:] = np.cumsum(rng.exponential(size=(len(v), n-1)), axis=1)
        starts = [[4, 4, 1.8] if m == 2 else [4, 2.6, 3], [5, 5, 6],
                  [1, 7, 8], [1, 12, 16], [0, 18, 25]]
        win = np.zeros(len(v))
        trace = []
        for start in starts:
            trial = contact(v[:, :96], m, start)
            # Verification only increases the proposed nonnegative gap.
            use = np.exp(-np.maximum(0., trial[:, 0])) > win
            win[use] = np.maximum(win[use], verify(v[use], m, trial[use], slope))
            assert np.all((0 <= win) & (win <= 1))
            trace.append(win.copy())
        results.append(np.column_stack(trace))
    paths = np.vstack(results)
    last = paths[:, -1]
    print(m, size, *(f"{1-w.mean():.9f}" for w in paths.T),
          f"{last.std(ddof=1)/np.sqrt(size):.9f}",
          np.count_nonzero(last == 0), np.count_nonzero(last == 1),
          f"{np.exp(-n*(slope-1-np.log(slope))):.3g}", sep=",")


if __name__ == "__main__":
    run(int(sys.argv[1]), int(sys.argv[2]))
