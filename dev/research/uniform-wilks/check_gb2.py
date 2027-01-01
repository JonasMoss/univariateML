"""Simulated size of Wilks sets for GB2 near the lognormal law (survey.md). About a minute on four cores.

Chart for y = log x: mode m, SD-like scale exp(t), skew s and height h >= s^2, where h = s^2 are the two gamma
edges and h = 0 the lognormal. With pi = p/(p+q), kappa^2 = h = 1/((p+q) pi (1-pi)) and s = (1-2 pi) kappa.
Data are multinomial counts on a grid of step 0.2. For these smooth densities grid sums equal integrals to rounding,
so the grid experiment stands in for the continuous one. Needs numpy.
"""
import multiprocessing
import sys

import numpy as np

Y = np.arange(-80, 81) * .2
CUTS = (3.8415, 4.2306)


def logp(m, t, s, W):
    """Log cell probabilities; W = h - s^2 >= 0. All arguments are vectors over replicates."""
    z = (Y - m[:, None]) * np.exp(-t)[:, None] * np.where(s < 0, -1, 1)[:, None]
    s = np.abs(s)
    h = s * s + W
    small = h < 1e-4
    k = np.sqrt(np.where(small, 1, h))
    with np.errstate(all='ignore'):
        pi = (np.where(small, 0, W) / (2 * k * (k + s)))[:, None]
        v = k[:, None] * z
        E = np.expm1(np.minimum(v, 600))
        x = pi * E
        g = -(E * np.where(x == 0, 1, np.log1p(x) / np.where(x == 0, 1, x)) - v) / (k * k)[:, None] / (1 - pi)
    if small.any():
        a, b, w, r = z[small], h[small, None], W[small, None] / 4, s[small, None]
        g[small] = -(a**2 / 2 + r * a**3 / 6 + (b - 6 * w) * a**4 / 24 + r * (b - 12 * w) * a**5 / 120
                     + (b * b - 30 * w * b + 120 * w * w) * a**6 / 720)
    g -= g.max(1)[:, None]
    return g - np.log(np.exp(g).sum(1))[:, None]


def full(th):
    return logp(*th.T)


def scale_null(delta):                          # log scale fixed at delta; coordinates m, t, h
    def f(th):
        m, t, h = th.T
        k = np.sqrt(h)
        s = k * np.tanh(k * (delta - m) * np.exp(-t) / 2)
        return logp(m, t, s, h - s * s)
    return f


def shape_null(q):                              # q fixed; coordinates m, t, s
    def f(th):
        m, t, s = th.T
        r = (s + np.sqrt(s * s + 8 / q)) / 2
        return logp(m, t, s, np.maximum(r * r - s * s, 0))
    return f


def fit(f, N, start, low):
    """Damped Fisher scoring with a lower bound on the last coordinate. Returns loglik and final Newton decrement."""
    th, n, K = start.copy(), N.sum(1), start.shape[1]
    th[:, -1] = np.maximum(th[:, -1], low)
    lp = f(th)
    L = (N * lp).sum(1)
    dec, todo = np.full(len(N), np.inf), np.arange(len(N))
    for _ in range(60):
        a, x, M = th[todo], lp[todo], N[todo]
        d = []
        for i in range(K):
            e = 1e-5 * np.eye(K)[i]
            d.append((f(a + e) - f(a - e)) / 2e-5 if i < K - 1 else (4 * f(a + e) - f(a + 2 * e) - 3 * x) / 2e-5)
        d = np.stack(d, 1)
        g = (d * M[:, None]).sum(2)
        I = n[todo, None, None] * np.einsum('bik,bjk,bk->bij', d, d, np.exp(x))
        fixed = (a[:, -1] <= low) & (g[:, -1] <= 0)
        for _ in range(2):                      # second pass: fix the bound if the free step leaves it
            G, J = g.copy(), I.copy()
            G[fixed, -1] = 0
            J[fixed, -1, :] = J[fixed, :, -1] = 0
            J[fixed, -1, -1] = 1
            st = np.linalg.solve(J, G[..., None])[..., 0]
            fixed = fixed | ((a[:, -1] <= low) & (st[:, -1] < 0))
        dec[todo] = (G * st).sum(1)
        go = dec[todo] > 1e-9
        todo, a, st = todo[go], a[go], st[go]
        if not len(todo):
            break
        st *= np.minimum(1, 1 / np.abs(st).max(1))[:, None]
        step, left = np.ones(len(todo)), np.arange(len(todo))
        for _ in range(25):
            b = a[left] + step[left, None] * st[left]
            b[:, -1] = np.maximum(b[:, -1], low)
            lb = f(b)
            Lb = (N[todo[left]] * lb).sum(1)
            ok = Lb > L[todo[left]]
            j = todo[left[ok]]
            th[j], lp[j], L[j] = b[ok], lb[ok], Lb[ok]
            left = left[~ok]
            step[left] /= 2
            if not len(left):
                break
        todo = np.delete(todo, left)            # no further increase possible in double precision
    return L, dec


def best(f, N, starts, low):
    r = [fit(f, N, s, low) for s in starts]
    L = np.array([a for a, _ in r])
    i = L.argmax(0)
    return L.max(0), np.array([b for _, b in r])[i, np.arange(len(N))], np.ptp(L, axis=0)


def limit(delta, d):
    """Limit size when the null is the ray s = h delta / 2 and the truth on it has sqrt(n) h = d.
    The efficient estimates of (s, h) have variances (6, 96) / n and are uncorrelated."""
    u = np.array([delta / 2 / np.sqrt(6), 1 / np.sqrt(96)])
    G = np.random.default_rng(5).standard_normal((2000000, 2)) + d * u
    u /= np.linalg.norm(u)
    D = ((G - np.maximum(G @ u, 0)[:, None] * u)**2).sum(1) - np.minimum(G[:, 1], 0)**2
    return [(D > c).mean() for c in CUTS]


def job(a):
    kind, par, n, B, seed = a
    rng = np.random.default_rng(seed)
    o = np.zeros(1)
    if kind == 'scale':                         # a proper GB2 member at height d / sqrt(n)
        h = par[1] / np.sqrt(n)
        null, low = scale_null(par[0]), 0.
        p = np.exp(null(np.array([[0, 0, h]])))[0]
    else:                                       # q = n / e^2 and p = 20 q
        q = n / par**2
        pi = 20 / 21
        k = np.sqrt(1 / (21 * q * pi * (1 - pi)))
        null, low = shape_null(q), -1 / np.sqrt(q)
        p = np.exp(logp(o, o, o + (1 - 2 * pi) * k, o + k * k * 4 * pi * (1 - pi)))[0]
    N = rng.multinomial(n, p / p.sum(), B).astype(float)
    m = N @ Y / n
    z = (Y - m[:, None]) / np.sqrt((N * (Y - m[:, None])**2).sum(1) / n)[:, None]
    t = np.log(np.sqrt((N * (Y - m[:, None])**2).sum(1) / n))
    s = -(N * z**3).sum(1) / n
    h = np.maximum(2 * ((N * z**4).sum(1) / n - 3), 0)
    s, h = np.clip(s, -1, 1), np.clip(h, 0, 1)
    st = lambda *c: np.stack([m, t, *(0 * m + x for x in c)], 1)
    Lf, df, gf = best(full, N, [st(s, np.maximum(h - s * s, 0)), st(s / 2, .2)], 0.)
    if kind == 'scale':
        Ln, dn, gn = best(null, N, [st(h), st(.2)], low)
    else:
        Ln, dn, gn = best(null, N, [st(np.maximum(s, 0)), st(.2)], low)
    return 2 * (Lf - Ln), np.maximum(df, dn), np.maximum(gf, gn)


if __name__ == '__main__':
    B, parts = int(sys.argv[1]) if len(sys.argv) > 1 else 8000, 8
    # Shape null: the edge beyond s = -1/sqrt(q). With p = 20 q the truth is e SDs past that end point.
    G = np.random.default_rng(6).standard_normal((2000000, 2))
    e = (1 - 19 / 21 * np.sqrt(21 / 20)) / np.sqrt(6)
    shape = np.maximum(G[:, 0], 0)**2 + np.minimum(G[:, 1] + e, 0)**2
    cells = [('scale', c, n) for c in ((1, .01), (3, .01), (3, .5)) for n in (10**3, 10**5, 10**7)]
    cells += [('shape', 1, n) for n in (10**3, 10**5, 10**7)]
    jobs = [(k, a, n, B // parts, 1000 * i + j) for i, (k, a, n) in enumerate(cells) for j in range(parts)]
    with multiprocessing.Pool(4) as pool:
        out = pool.map(job, jobs, chunksize=1)
    print('null  parameters          n   size of 3.84 (limit)   size of 4.23 (limit)   min D, worst decrement, starts differ')
    bad = 0
    for i, (k, a, n) in enumerate(cells):
        D, dec, gap = (np.concatenate(x) for x in zip(*out[i * parts:(i + 1) * parts]))
        lim = limit(*a) if k == 'scale' else [(shape > c).mean() for c in CUTS]
        size = [(D > c).mean() for c in CUTS]
        print(f"{k} {str(a):<10} {n:9d}   " + '   '.join(f"{x:.4f} ({y:.4f})     " for x, y in zip(size, lim))
              + f" {D.min():.1e}, {dec.max():.1e}, {(gap > 1e-4).mean():.4f}")
        bad += D.min() < -1e-4 or dec.max() > 1e-4
        if n == 10**7:
            bad += abs(size[0] - lim[0]) > 4 * np.sqrt(lim[0] / B)
    print('BAD' if bad else 'ok')
    sys.exit(int(bad > 0))
