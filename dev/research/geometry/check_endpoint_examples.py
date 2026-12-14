"""Independent checks and seeded stress tests. Run with Python 3, NumPy, SciPy."""
import os
for name in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[name] = "1"

from math import exp, log, sqrt
import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq
from scipy.special import betaincinv, gammainc
from scipy.stats import beta as beta_law
from endpoint_examples import BetaEndpointTable, extreme_cutoff, tukey_constants, tukey_location


def order_stats(rng, n, k, reps):
    """Joint uniform outer and inner order statistics via exponential spacings."""
    assert 2 <= k <= n//2
    pieces = rng.gamma([1, k-1, n-2*k+1, k-1, 1], size=(reps, 5))
    a, b, _, d, e = (pieces/pieces.sum(axis=1, keepdims=True)).T
    return a, a+b, e, e+d


def tukey_gap(u, lam):
    return (u**lam-np.expm1(lam*np.log1p(-u)))/lam


def check_tukey(rng, reps):
    g = brentq(lambda s: (1+s)*exp(-s)-.05, 0, 15)
    known = 2*gammainc(3, g)
    print(f"Known length threshold {g:.7f}, optimal expected length {known:.7f},"
          f" free-scale ratio {log(20)/known:.6f}")
    print("Tukey: n, k, lambda, coverage, normalized mean length, mean squared error")
    for n in (100, 1000, 10000):
        k, t = tukey_constants(n)
        a, u, b, v = order_stats(rng, n, k, reps)
        for lam in (1., 1+1/log(n), 1.5, 2., 3.):
            m = n/(1+n**(1-lam))
            lo, lo_k, hi, hi_k = [tukey_gap(y, lam) for y in (a, u, b, v)]
            length = t*(lo_k-lo+hi_k-hi)
            # Test the pointwise spacing implication including the exceptions.
            delta = max(2.**(1-k), .05/(2+log(n)))
            bnd = 1.
            good = (a <= v) & (b <= u)
            if lam > 2:
                eta = beta_law.isf(delta/2, k, n+1-k)
                good = np.maximum(u, v) <= eta
                eta = min(.5, eta)
                bnd = eta**2+(1-eta)**2
            assert np.all(abs(lo-hi)[good]*bnd*((u-a)+(v-b))[good]
                          <= abs(a-b)[good]*(lo_k-lo+hi_k-hi)[good]+1e-14)
            cover = np.mean(abs(lo-hi) <= length)
            mse = np.mean((m*(lo-hi)/2)**2)
            assert cover > .95-6*sqrt(.05*.95/reps)
            if lam in (1., 2.):
                exact = 1-(1+t)**(-2*(k-1))
                assert abs(cover-exact) < 6*sqrt(exact*(1-exact)/reps)
                assert abs(m*length.mean() - (2*m/lam)*2*(k-1)*t/(n+1)) < .03
            print(f"{n:5d} {k:3d} {lam:.5f} {cover:.5f} {m*length.mean():.5f} {mse:.5f}")

    for n in (2, 11, 100):
        x = rng.normal(size=n)
        l, h = tukey_location(x)
        assert np.allclose(tukey_location(7-3*x), (7-3*h, 7-3*l))


def check_beta(rng, reps):
    print("Beta: n, shapes, coverage, mean/max ratio of mean lengths to oracle,"
          " empty screen fraction")
    for n in (100, 1000, 10000):
        table = BetaEndpointTable(n)
        k = table.rank
        assert not table.fallback
        a, u, b, v = order_stats(rng, n, k, reps)
        assert abs(beta_law.cdf(table.c, 1, k-1)**2-(.95+table.screen_error)) < 1e-12
        c = extreme_cutoff(n, .05)
        # Cross-check by conditioning on the smallest uniform order statistic.
        fail = (1-c)**n + quad(lambda x: n*max(0., 1-c-x)**(n-1), 0, c)[0]
        assert abs(fail-.05) < 1e-10
        h = .5/log(n)
        for p, q in ((.5, .5), (.8, 1.2), (1-h, 1+h), (1., 1.), (1.5, .5), (1.5, 1.5)):
            lo, lo_k = betaincinv(p, q, a), betaincinv(p, q, u)
            hi, hi_k = betaincinv(q, p, b), betaincinv(q, p, v)
            r = 1-lo-hi
            A, B = table.gaps((lo_k-lo)/r, (hi_k-hi)/r)
            cover = np.mean((lo <= A*r) & (hi <= B*r))
            assert cover > .95-6*sqrt(.05*.95/reps)
            # The true cell has to succeed on every draw with both pivots good.
            e = table.screen_error
            low = beta_law.ppf(e/4, k, n+1-k)
            high = beta_law.ppf(1-e/4, k, n+1-k)
            good = ((np.maximum(a/u, b/v) <= table.c) & (np.minimum(u, v) >= low)
                    & (np.maximum(u, v) <= high))
            assert np.all((lo[good] <= A[good]*r[good]) & (hi[good] <= B[good]*r[good]))
            dl, dr = betaincinv(p, q, c), betaincinv(q, p, c)
            ratio = np.array([(A*r).mean()/dl, (B*r).mean()/dr])*(1-dl-dr)/r.mean()
            print(f"{n:5d} {p:.4f} {q:.4f} {cover:.5f} {ratio.mean():.3f}"
                  f" {ratio.max():.3f} {np.mean(A == 0):.5f}")
        x = rng.beta(.75, 1.25, n)
        assert np.allclose(table.interval(2+3*x), 2+3*np.asarray(table.interval(x)))

    for n in (2, 3):
        table = BetaEndpointTable(n)
        assert table.fallback
        assert np.isfinite(table.interval(np.arange(n))).all()
    for n in (4, 6, 17, 100, 1200):
        x = np.arange(n)
        table = BetaEndpointTable(n)
        assert not table.fallback
        assert np.isfinite(table.interval(x)).all()
    # Direct sample regression for a uniform law and for beta symmetry.
    y = rng.uniform(size=(2000, 100))
    k, t = tukey_constants(100)
    y.sort(axis=1)
    length = t*(y[:, k-1]-y[:, 0]+y[:, -1]-y[:, -k])
    assert np.allclose([np.diff(tukey_location(row))[0] for row in y[:10]], length[:10])
    table = BetaEndpointTable(100, box=((.65, 1.2), (.8, 1.4)))
    reverse = BetaEndpointTable(100, box=table.box[::-1])
    for row in y[:10]:
        assert np.allclose(reverse.interval(-row), -np.asarray(table.interval(row))[::-1, ::-1])


def check_example():
    x = np.linspace(0, 1, 1001)[1:]
    assert np.allclose(tukey_location(x), (.498762235, .502237765), atol=1e-8, rtol=0)
    assert np.allclose(BetaEndpointTable(len(x)).interval(x),
                       ((-.007290281, .001), (1., 1.008290281)), atol=1e-8, rtol=0)


if __name__ == "__main__":
    rng = np.random.default_rng(20261214)
    check_tukey(rng, 100000)
    check_beta(rng, 10000)
    check_example()
