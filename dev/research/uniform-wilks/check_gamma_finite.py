"""Evidence for gamma-finite.md. Nothing here is part of the proof.

Steps 6, 8 and 9 of the proof of Lemma 1, the lemma itself, and the exact tails by quadrature. Pool of 3.
"""
from multiprocessing import Pool

import mpmath as mp
import numpy as np
from scipy.special import digamma, gammainc, gammaincc, gammaln, lambertw, loggamma, polygamma

# ---------- special functions, with series where the direct formula cancels ----------


def k(a):
    a = np.asarray(a, float)
    b = np.maximum(a, 50.0)
    return np.where(a < 50, np.log(a) - digamma(a), 1/(2*b) + 1/(12*b**2) - 1/(120*b**4) + 1/(252*b**6))


def N(a):
    a = np.asarray(a, float)
    b, c = np.maximum(a, 50.0), np.minimum(a, 50.0)
    big = np.log(b)/2 - np.log(2*np.pi)/2 - .5 - 1/(6*b) + 1/(90*b**3) - 1/(210*b**5)
    return np.where(a < 50, c*digamma(c) - c - gammaln(c), big)


m = lambda a: a*a*polygamma(1, a) - a


# ---------- the steps of the proof of Lemma 1 ----------


def step6(n, a):
    """Right minus left side of (C'), and the same with the lower bound of Step 6, where alpha(w) = a."""
    c, w, M = n - 1, float(k(a)), float(m(a))
    qp = lambda t: np.where(t < .02, 1/12 - t*t/240, (4/np.maximum(t, .02)**2 - np.sinh(np.clip(t, .02, 600)/2)**-2.)/4)
    rho1 = lambda x: n*n*qp(n*x) - qp(x)
    x, g = np.polynomial.legendre.leggauss(1500)
    x, g = (x + 1)/2, g/2
    y = 40*x**2                                            # alpha(w - x) = a e^y
    b = a*np.exp(y)
    jac = np.exp(c*(N(a) - N(b)))*m(b)/a*80*x*g            # j(w-x)/j(w) dx, as dx = m(b)/b dy
    exact = np.sum(rho1(w - k(b))*jac)
    e = 60*x**2
    bound = np.sum(rho1(M/a*-np.expm1(-e/(c*M)))*np.exp(-e)*120*x*g)/(c*a)
    left = 1 - w*a/M + c*(w*a - .5)
    return exact - left, bound - left


def sign_pattern(n, b, t):
    """Step 8: B is positive, then negative."""
    r = (n - 1)/b - 1
    B = n*np.maximum(1 - b*t/n, 0)**r - np.maximum(1 - b*t, 0)**r - np.exp(-t)*(n - 1 + b*t)
    s = np.sign(B[np.abs(B) > 1e-9])
    return s[0] > 0 > s[-1] and np.sum(np.diff(s) != 0) == 1


def two_observations():
    """Step 9: the series for f' and the two numerical facts."""
    c = lambda i: 4**i*(6 - mp.mpf(2*i + 1)/2) + 6 - 6*(2*i + 1) - 2*i*(2*i + 1)
    assert [int(c(i)) for i in range(1, 6)] == [0, 12, 82, 264, 342] and all(c(i) < 0 for i in range(6, 200))
    f = lambda t: mp.log(mp.cosh(t)) - t*mp.tanh(t)/2 - (t*mp.tanh(t))**2/12
    for t in (.3, 1, 2, 3.5):
        series = sum(c(i)*mp.mpf(2*t)**(2*i + 1)/mp.factorial(2*i + 1) for i in range(1, 60))
        assert abs(48*mp.cosh(t)**4*mp.diff(f, t) - series) < 1e-6*abs(series)
    assert f(3.57) > .029 and mp.log(3.57) > mp.euler + mp.log(2)


def growth(n, a):
    """h(w) / ((n-1) alpha(w)) at alpha(w) = a, by inverting the Laplace transforms of kappa and K."""
    w = mp.log(a) - mp.psi(0, a)
    F = lambda s: mp.exp(s*mp.log(n) + n*mp.loggamma(s/n) - mp.loggamma(s))
    return float(mp.invertlaplace(F, w)/mp.invertlaplace(lambda s: F(s)/s, w)/((n - 1)*a))


# ---------- independent evidence: exact tails by quadrature ----------


def kappa(w, n, M=24):
    """log of the density factor kappa_n(w) up to a constant, by Talbot inversion of its Laplace transform."""
    w = w[:, None]
    r = 2*M/5/w
    th = (np.arange(1, M)*np.pi/M)[None]
    cot = 1/np.tan(th)
    s = np.concatenate([r + 0j, r*th*(cot + 1j)], 1)
    wt = np.concatenate([np.full_like(r, .5) + 0j, np.broadcast_to(1 + 1j*(th + (th*cot - 1)*cot), (len(w), M-1))], 1)
    lg = s*w + n*loggamma(s/n) - loggamma(s) + s*np.log(n)
    c = lg.real.max(1, keepdims=True)
    return np.log((np.exp(lg - c)*wt).real.sum(1)*r[:, 0]/M) + c[:, 0]


def bisect(f, lo, hi):
    for _ in range(60):
        mid = (lo + hi)/2
        up = f(mid) > 0
        lo, hi = np.where(up, mid, lo), np.where(up, hi, mid)
    return (lo + hi)/2


def exact(n, a, cs):
    """P(D > c) for mean and scale at shape a."""
    lam = n*a
    x, g = np.polynomial.legendre.leggauss(160)
    l0, l1 = -14 + np.log(k(a)), np.log(k(a)*n + 60/min(lam, 30*a*n))
    lw = (x + 1)/2*(l1 - l0) + l0
    w = np.exp(lw)
    d = kappa(w, n) - lam*w + lw
    d = np.exp(d - d.max())*g
    d /= d.sum()
    hat = np.exp(bisect(lambda y: k(np.exp(y)) - w, np.full_like(w, -40.), np.full_like(w, 45.)))
    out = []
    for c in cs:
        # mean: N(hat) - N(a1) = c/2n
        a1 = np.exp(bisect(lambda y: N(hat) - c/2/n - N(np.exp(y)), np.full_like(w, -700.), np.log(hat)))
        h = k(a1) - w
        L = np.minimum(h, 1e300)
        b0 = bisect(lambda y: L - np.expm1(y) + y, np.zeros_like(w), -L - 1)
        b1 = bisect(lambda y: L - np.expm1(y) + y, np.zeros_like(w), np.log1p(2*L) + 2)
        low = lambda y: np.where(y < -20, np.exp(np.maximum(lam*(y + np.log(lam)) - gammaln(lam + 1), -700)),
                                 gammainc(lam, lam*np.exp(np.maximum(y, -700))))
        mean = np.sum(d*(low(b0) + gammaincc(lam, lam*np.exp(b1))))
        # scale with theta_0 = 1: N(hat) - N(a1) + xbar - a1 = c/2n, psi(a1) = log xbar - w
        def G(y):
            z = y - w
            A = np.exp(bisect(lambda u: z - digamma(np.exp(u)), np.full_like(w, -700.), np.full_like(w, 60.)))
            return N(hat) - N(A) + np.exp(y) - A - c/2/n
        y0 = bisect(G, np.minimum(w - np.exp(c/2/n + 2)*(1 + 1/hat), np.log(hat) - 1), np.log(hat))
        y1 = bisect(lambda y: -G(y), np.log(hat), np.log(hat + 3*c/n + 20 + 5*np.sqrt(hat*(c/n + 1))))
        low2 = np.where(y0 < -20, np.exp(np.maximum(lam*(np.minimum(y0, 0) + np.log(n)) - gammaln(lam + 1), -700)),
                        gammainc(lam, n*np.exp(np.maximum(y0, -700))))
        scale = np.sum(d*(low2 + gammaincc(lam, n*np.exp(y1))))
        out.append((mean, scale))
    return np.array(out)


def table(n):
    cs = np.array([.5, 5.991465*n/(n - 1), 25.])
    shapes = np.array([1e-3, .01, .1, 1., 20.])
    return n, cs, shapes, np.array([exact(n, a, cs) for a in shapes])


def direct(n, a, reps=8000):
    """Separate code: maximize the two-parameter likelihood over the shape on a grid, scale = 1 and mean = a."""
    g = np.random.default_rng(7)
    lx = np.log(g.gamma(a + 1, size=(reps, n))) + np.log(g.random((reps, n)))/a
    S, L = np.exp(lx).sum(1)[:, None], lx.sum(1)[:, None]
    def peak(f):
        lo, hi = np.full((reps, 1), np.log(a) - 12), np.full((reps, 1), np.log(a) + 14)
        for _ in range(12):
            y = lo + (hi - lo)*np.linspace(0, 1, 21)
            v = f(np.exp(y))
            i = v.argmax(1)[:, None]
            c, h = np.take_along_axis(y, i, 1), (hi - lo)/20
            lo, hi = c - h, c + h
        return v.max(1)
    full = peak(lambda al: -n*gammaln(al) - n*al*np.log(S/n/al) + al*L - n*al)
    scale = peak(lambda al: -n*gammaln(al) + al*L - S)
    mean = peak(lambda al: -n*gammaln(al) - n*al*np.log(a/al) + al*L - S*al/a)
    return 2*(full - mean), 2*(full - scale)


# ---------- the exact cutoff for the mean, by conditioning ----------

g, wg = np.polynomial.legendre.leggauss(120)
th, wt = (g + 1)*np.pi/4, wg*np.pi/4


def log_kappa(w, n, M=20):
    """As `kappa`, with Stirling's formula where the gamma functions cancel. For n up to about 20."""
    w = w[:, None]
    r, t = 2*M/5/w, (np.arange(1, M)*np.pi/M)[None]
    cot = 1/np.tan(t)
    s = np.concatenate([r + 0j, r*t*(cot + 1j)], 1)
    q = np.concatenate([np.full_like(r, .5) + 0j, np.broadcast_to(1 + 1j*(t + (t*cot - 1)*cot), (len(w), M-1))], 1)
    big = np.abs(s)/n > 50
    z, y = np.where(big, s, 50.*n), np.where(big, 1., s)
    stirling = -n/2*np.log(z/n) + np.log(z)/2 + (n-1)/2*np.log(2*np.pi) + (n*n-1)/(12*z) - (n**4-1)/(360*z**3)
    lg = np.where(big, stirling, n*loggamma(y/n) - loggamma(y) + y*np.log(n)) + s*w
    c = lg.real.max(1, keepdims=True)
    return np.log(np.maximum((np.exp(lg - c)*q).real.sum(1)*r[:, 0]/M, 1e-300)) + c[:, 0]


def log_omega(x):
    """log{1/(1-a) + 1/(b-1)} with a < 1 < b the solutions of h = x."""
    y = -np.exp(-1 - np.minimum(x, 600))
    a, b = -lambertw(y, 0).real, -lambertw(y, -1).real
    b = np.where(x > 600, x + 1 + np.log(x + 1 + np.log(x + 1)), b)
    return np.where(x < 1e-6, np.log(2/np.sqrt(2*np.maximum(x, 1e-300))),
                    np.log(1/np.maximum(1 - a, 1e-300) + 1/np.maximum(b - 1, 1e-300)))


def conditional_tail(n, w, H):
    """P(W <= w | V = w + H)."""
    def part(lo, hi):
        u = lo + (hi - lo)*np.sin(th)**2
        f = log_kappa(u, n) + log_omega((hi - lo)*np.cos(th)**2 + w + H - hi) + np.log((hi - lo)*np.sin(2*th)*wt)
        return f.max() + np.log(np.exp(f - f.max()).sum())
    return 1/(1 + np.exp(part(w, w + H) - part(0, w)))


def exact_cutoff(n, shape, level=.05):
    """c_n(shape): the cutoff for D when the fitted shape is `shape`."""
    w = float(k(shape))
    lo, hi = np.log(1e-8*w + 1e-12), np.log(1e4*(w + 1)*n)
    for _ in range(50):
        mid = (lo + hi)/2
        lo, hi = (mid, hi) if conditional_tail(n, w, np.exp(mid)) > level else (lo, mid)
    null = np.exp(bisect(lambda y: k(np.exp(y)) - w - np.exp(hi), np.array([-60.]), np.array([40.])))[0]
    return 2*n*(float(N(shape)) - float(N(null)))


def conditional():
    lam = np.array([.001, .1, 1., 10., 100.])
    print("exact cutoffs for the mean, columns n * fitted shape =", lam)
    for n in (2, 3, 5, 10, 20):
        print(f"  n={n:<3d}", np.round([exact_cutoff(n, x/n) for x in lam], 2))
    rng, y = np.random.default_rng(1), np.linspace(np.log(1e-5), np.log(1e4), 70)
    fit = lambda w: np.exp(bisect(lambda u: k(np.exp(u)) - w, np.full_like(w, -25.), np.full_like(w, 25.)))
    for n in (2, 5, 20):
        cuts = np.array([exact_cutoff(n, np.exp(u)) for u in y])
        for a in (.01/n, .3/n, 1., 20.):
            lx = np.log(rng.gamma(a + 1, size=(20000, n))) + np.log(rng.random((20000, n)))/a
            top = lx.max(1)
            lm = top + np.log(np.exp(lx - top[:, None]).mean(1))
            W, t = lm - lx.mean(1), lm - np.log(a)
            full, null = fit(W), fit(W + np.expm1(np.maximum(t, -700)) - t)
            cover = np.mean(2*n*(N(full) - N(null)) <= np.interp(np.log(full), y, cuts))
            print(f"  n={n:<3d} shape={a:<7.3g} coverage {cover:.4f}")
            assert abs(cover - .95) < .007


def main():
    conditional()
    for n in (3, 4, 10, 100):
        v = np.array([step6(n, a) for a in (.05, .5, 2., 20.)])
        print(f"Step 6, n={n}: smallest slack {v[:, 0].min():.2e}, of the bound {v[:, 1].min():.2e}")
        assert v.min() > 0 and np.all(v[:, 0] >= v[:, 1]*(1 - 1e-4))
    t = np.concatenate([np.linspace(1e-3, 3, 30000), np.linspace(3, 60, 30000)])
    assert all(sign_pattern(n, b, t) for n in (3, 4, 5, 6, 8, 12, 20, 60, 1000) for b in np.linspace(1.001, 1.999, 40))
    two_observations()
    R = np.array([[growth(n, a) for a in map(mp.mpf, ("0.02", "0.2", "1", "5"))] for n in (2, 3, 5, 12)])
    print("h / ((n-1) alpha), rows n = 2, 3, 5, 12, columns alpha = .02, .2, 1, 5:")
    print(np.round(R, 4))
    assert R.min() > 1
    with Pool(3) as pool:
        print("exact P(D>c) / exp(-c(n-1)/2n); columns c = .5, 5.99n/(n-1), 25; mean then scale")
        for n, cs, shapes, P in pool.imap(table, (2, 5, 20)):
            R = P/np.exp(-cs*(n - 1)/2/n)[None, :, None]
            for a, r in zip(shapes, R):
                print(f"  n={n:<3d} shape={a:<6g}", np.round(r[:, 0], 4), np.round(r[:, 1], 4))
            assert R.max() < 1 + 1e-6
    n, a = 5, .1
    cs = np.array([3.841459, 5.991465*n/(n - 1)])
    print("n=5, shape .1, direct fits against quadrature (mean, scale; c = 3.84, 7.49):")
    print("  ", [np.round((x[:, None] > cs).mean(0), 4) for x in direct(n, a)], np.round(exact(n, a, cs).T, 4))


if __name__ == "__main__":
    main()
