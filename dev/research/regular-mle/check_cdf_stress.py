"""Cross-check strict witnesses using the original CDF, away from contact."""
import numpy as np
from cdf_stress import spike_bounds


def ks(cdf):
    n = cdf.shape[1]
    steps = np.arange(1, n+1)/n
    return np.maximum((steps-cdf).max(axis=1), (cdf-steps+1/n).max(axis=1))


def check():
    rng = np.random.default_rng(818)
    count = 0
    for n in (10, 25, 50, 100, 200):
        tau = np.sqrt(np.log1p(n)/n)
        x = np.sort(rng.random((5000, n))**(1/3), axis=1)
        lo, hi = spike_bounds(x, tau)
        # Direct boundary CDF test on a shape grid, independent of log bounds.
        y = (x-x[:, :1])/(1-x[:, :1])
        for a in np.arange(1, 20)/20:
            assert np.array_equal(ks(y**a) < tau, (lo < a) & (a < hi))
        hits = lo < hi
        count += hits.sum()
        # Use endpoint m - (1-m)*gap. Work in rescaled coordinates to avoid
        # losing the gap when it is much smaller than machine epsilon.
        a = ((lo[hits]+hi[hits])/2)[:, None]
        z = y[hits]
        assert (ks(z**a) < tau).all()
        def trial(gap):
            log_z = np.log(z+gap)-np.log1p(gap)
            ll = (n*(np.log(a)-np.log1p(gap)-np.log1p(-x[hits, :1])) +
                  (a-1)*log_z.sum(axis=1, keepdims=True))
            return ks(np.exp(a*log_z)), ll
        k1, l1 = trial(1e-120)
        k2, l2 = trial(1e-240)
        assert (k1 < tau).all() and (k2 < tau).all() and (l2 > l1).all()
    print(f'Checked {count} strict witnesses and 475000 grid/sample pairs.')


if __name__ == '__main__':
    check()
