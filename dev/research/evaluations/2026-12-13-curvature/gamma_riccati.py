"""Exploratory gamma curvature screen. No rigorous error bounds."""
import numpy as np
from scipy.special import digamma, polygamma, roots_legendre


def traces(a, y, order):
    """CDF derivatives divided by density of log Y, using the outward tail."""
    x, w = roots_legendre(order)
    z = np.log(y / a)
    b = np.where(z < 0, -1, 1)

    def energy(t):
        return a * (np.expm1(t) - t)

    # Split at the mode of log Y. Truncate after a drop of 60 log units.
    base = energy(z)
    lo = z.copy()
    hi = np.where(z < 0, -1 - (base + 60) / a, z + 1 + np.log1p(60 / a))
    for _ in range(60):
        t = (lo + hi) / 2
        ok = energy(t) - base < 60
        lo = np.where(ok, t, lo)
        hi = np.where(ok, hi, t)
    assert np.all(energy(hi) - base >= 60 - 1e-7)
    Z = z[:, None] + (hi - z)[:, None] * (x + 1) / 2
    # Above the mode, integral from zero is minus the upper-tail integral.
    W = -b[:, None] * np.abs((hi - z)[:, None] / 2) * w * np.exp(base[:, None] - energy(Z))

    def integral(f):
        return np.sum(W * f, axis=1)

    delta = np.log(a) - digamma(a)
    L, Y = Z + delta, a * np.expm1(Z)
    assert np.max(np.abs(integral(Y) + 1)) < 1e-7
    return (z + delta, y - a, integral(L), integral(Y),
            integral(L * L - polygamma(1, a)), integral(Y * Y - a),
            integral(L * Y - 1))


def margins(a, y, order):
    l, u, A, T, X, Y, Z = traces(a, y, order)
    v = A / T
    s = l - v * u
    mu = -(X - 2 * v * Z + v * v * Y) / T
    V = polygamma(1, a) - 2 * v + v * v * a
    lam = (V - s * s - mu * u) / s
    assert np.all(v > 0) and np.all(s > 0)
    # Rows index y, columns index pivot c.
    S = l[:, None] - v * u[:, None]
    G = V - lam * S - mu * u[:, None]
    A1 = A[:, None] - v * T[:, None]
    B = X[:, None] - 2 * v * Z[:, None] + v * v * Y[:, None] + lam * A1 + mu * T[:, None]
    np.fill_diagonal(A1, 1.)
    D = G - (S - B / A1)**2
    np.fill_diagonal(D, np.inf)
    return D


if __name__ == '__main__':
    for a in [.2, .5, 1, 2, 5, 10, 30, 100, 1000]:
        y = a * np.exp(np.linspace(-4., 4., 201))
        D = margins(a, y, 128)
        fine = margins(a, y, 256)
        assert np.all(D > 0) and np.all(fine > 0)
        off = ~np.eye(len(y), dtype=bool)
        rel = np.max(np.abs(D[off] / fine[off] - 1))
        print(f'{a:6g}  minimum {fine.min():.10g}  max relative change {rel:.5g}')
