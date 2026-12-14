"""Research intervals in endpoint-examples.md. NumPy and SciPy, floating point.

The finite-sample proofs use exact arithmetic. These routines are for
experiments and are not certified special-function implementations.
"""
from math import ceil, exp, expm1, log, log1p, sqrt

import numpy as np
from scipy.optimize import brentq
from scipy.special import betaincinv, betainccinv, betaln, betainc


def _ordered(x):
    x = np.sort(np.asarray(x, dtype=float))
    if x.ndim != 1 or len(x) < 2 or not np.isfinite(x).all() or x[-1] <= x[0]:
        raise ValueError("Need at least two finite observations with positive range")
    return x


def tukey_constants(n, upper=3., alpha=.05):
    """Return k and t for midpoint +/- t times summed outer spacings / 2.

    k=0 indicates the small-sample range fallback. A deterministic search
    compares the bounds in expected uniform-spacing units before seeing data.
    """
    if not 0 < alpha < 1 or n < 2 or not 1 <= upper < np.inf:
        raise ValueError("Need 0 < alpha < 1, n >= 2 and finite upper >= 1")
    d = n-1
    t = 2.**max(1., upper-2)*expm1(-log(alpha)/d)
    best = (d*t, 0, t)
    for k in range(2, min(n//2, ceil(log(n+1)**2))+1):
        delta = max(2.**(1-k), alpha/(2+log(n)) if upper > 2 else 0.)
        if delta >= alpha:
            continue
        lower = 1.
        if upper > 2:
            eta = min(.5, betainccinv(k, n+1-k, delta/2))
            lower = (1-eta)**(upper-1) + eta**(upper-1)
        d = 2*(k-1)
        t = expm1(-log(alpha-delta)/d)/lower
        best = min(best, (d*t, k, t))
    return best[1:]


def tukey_location(x, upper=3., alpha=.05):
    """Location CI for arbitrary scale and 1 <= lambda <= upper."""
    x = _ordered(x)
    k, t = tukey_constants(len(x), upper, alpha)
    spacing = (x[k-1]-x[0])+(x[-1]-x[-k]) if k else x[-1]-x[0]
    mid = (x[0]+x[-1])/2
    return mid-t*spacing/2, mid+t*spacing/2


def extreme_cutoff(n, error):
    """P(max of the two outer uniform gaps > c) = error."""
    def residual(c):
        left = exp(n*log1p(-c)) if c < 1 else 0.
        both = exp(n*log1p(-2*c)) if c < .5 else 0.
        return 2*left - both - error
    return brentq(residual, 0., 1., xtol=1e-16/n)


class BetaEndpointTable:
    """Precompute a conservative two-endpoint rectangle for a beta shape box.

    Each cell is covered using its corner envelopes.
    Typical inputs use both shapes in [0.5, 1.5]. The computation uses only
    four order statistics. The same table can be reused on every such sample.
    """
    def __init__(self, n, box=((.5, 1.5), (.5, 1.5)), alpha=.05, resolution=1.):
        box = np.asarray(box, dtype=float)
        if (n < 2 or not 0 < alpha < 1 or not resolution > 0 or
                box.shape != (2, 2) or not np.isfinite(box).all() or
                np.any(box[:, 0] <= 0) or np.any(box[:, 1] < box[:, 0])):
            raise ValueError("Check sample size, shape bounds, level and mesh")
        self.n, self.box = n, box
        self.rank = max(2, min(n//2, max(10, ceil(.02*n))))
        self.screen_error = alpha/(2+log(n))
        # Both conditional uniform ratios are independent Beta(1,k-1).
        one_tail = -expm1(.5*log1p(self.screen_error-alpha))
        self.c = c = -expm1(log(one_tail)/(self.rank-1))
        a, b = box
        self.fallback = n < 4
        if self.fallback:
            # Hölder on intervals via f_ab <= y^(a0-1)(1-y)^(b0-1)/B(a1,b1).
            power = min(2., 1/(1-min(a[0], b[0], .5)/2))
            log_norm = (betaln(1+power*(a[0]-1), 1+power*(b[0]-1))/power
                        - betaln(a[1], b[1]))
            log_d = (log(alpha)-log_norm)/(1-1/power)-log(2)
            self.ratios = np.array([exp(-log_d)]*2)
            return

        def edges(l, u):
            count = max(1, ceil((u-l)*resolution*sqrt(n)))
            return np.linspace(l, u, count+1)

        a, b = edges(*a), edges(*b)
        al, bl = np.meshgrid(a[:-1], b[:-1], indexing="ij")
        ah, bh = np.meshgrid(a[1:], b[1:], indexing="ij")
        al, bl, ah, bh = [x.ravel() for x in (al, bl, ah, bh)]
        k = self.rank
        qlo = betaincinv(k, n+1-k, self.screen_error/4)
        qhi = betainccinv(k, n+1-k, self.screen_error/4)

        def side(al, ah, bl, bh):
            # Quantile of a beta law restricted to [0,y], in units of y.
            # The worst y changes ends at opposite shape one.
            lo = betaincinv(al, bh, qlo)
            hi = betaincinv(ah, bl, qhi)
            y = np.where(bl < 1, hi, lo)
            d = betaincinv(ah, bl, c*betainc(ah, bl, y))/y
            if not np.all((lo > 0) & (hi < 1) & (d > 0) & (d < 1)):
                raise ArithmeticError("Beta quantile outside floating-point resolution")
            return lo, hi, d

        ll, hl, dl = side(al, ah, bl, bh)
        lr, hr, dr = side(bl, bh, al, ah)
        self.ratios = np.stack((dl/(1-dl), dr/(1-dr)))
        self.low = np.stack((ll*(1-dl)/(1-ll*dl), lr*(1-dr)/(1-lr*dr)))
        self.high = np.stack((hl/(1-hr*dr), hr/(1-hl*dl)))

    def gaps(self, zleft, zright):
        """Bounds on endpoint gaps divided by observed range. Scalar or array."""
        zl, zr = np.broadcast_arrays(zleft, zright)
        if self.fallback:
            return self.ratios[0]*np.ones_like(zl), self.ratios[1]*np.ones_like(zr)
        out = np.empty((2, zl.size))
        step = max(1, 500000 // self.ratios.shape[1])
        for j in range(0, zl.size, step):
            sl = slice(j, j+step)
            x, y = zl.ravel()[sl, None], zr.ravel()[sl, None]
            ok = ((self.low[0] <= x) & (x <= self.high[0]) &
                  (self.low[1] <= y) & (y <= self.high[1]))
            for side in range(2):
                lengths = self.ratios[side]*(x if side == 0 else y)
                out[side, sl] = np.max(lengths, axis=1, where=ok, initial=0.)
        return tuple(t.reshape(zl.shape) for t in out)

    def interval(self, x):
        """Return ((lower bound, minimum), (maximum, upper bound))."""
        x = _ordered(x)
        if len(x) != self.n:
            raise ValueError("Sample length differs from calibration size")
        lo, hi, k = x[0], x[-1], self.rank
        r = hi-lo
        dl, dr = self.gaps((x[k-1]-lo)/r, (hi-x[-k])/r)
        return (lo-r*dl, lo), (hi, hi+r*dr)
