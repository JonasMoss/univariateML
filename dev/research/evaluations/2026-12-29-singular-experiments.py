"""Research examples for #151. Requires NumPy and SciPy. No package dependencies."""

import math

import numpy as np
from scipy.integrate import quad
from scipy.optimize import minimize_scalar


def signed_fit(x, k=7):
    """Midpoint of the shortest k-point interval and mean distance to it."""
    x = np.asarray(x, dtype=float)
    if (not isinstance(k, (int, np.integer)) or k < 3 or not x.ndim
            or x.shape[-1] < k or not np.isfinite(x).all()):
        raise ValueError("Need finite rows with at least k >= 3 observations.")
    z = np.sort(x, axis=-1)
    i = (z[..., k-1:] - z[..., :1-k]).argmin(axis=-1)[..., None]
    left = np.take_along_axis(z, i, axis=-1)
    right = np.take_along_axis(z, i+k-1, axis=-1)
    m = left/2+right/2
    s = np.mean(np.abs(x-m), axis=-1)
    if not np.all(np.isfinite(s) & (s > 0)):
        raise ValueError("A constant sample or lost numerical resolution gives no pivot.")
    return m[..., 0], s


def calibration(rng, n, k=7, alpha=.05, draws=999):
    """Finite Monte Carlo order statistic. Coverage includes calibration randomness."""
    if not 0 < alpha < 1 or draws < 1:
        raise ValueError("Require 0 < alpha < 1 and positive calibration size.")
    rank = math.ceil((1-alpha)*(draws+1))
    if rank > draws:
        raise ValueError("Increase the number of draws for this confidence level.")
    values = []
    for start in range(0, draws, 128):
        z = rng.normal(size=(min(draws-start, 128), n))
        m, s = signed_fit(z*np.abs(z), k)
        values.append(np.maximum(n*n*np.abs(m)/(k*k*s),
                                 math.sqrt(n/2)*np.abs(np.log(s))))
    return np.partition(np.concatenate(values), rank-1)[rank-1]


def signed_box(x, rng, k=7, alpha=.05, draws=999):
    """Return simultaneous intervals for location and scale, one observed sample."""
    x = np.asarray(x, dtype=float)
    if x.ndim != 1:
        raise ValueError("Pass a one-dimensional sample.")
    m, s = signed_fit(x, k)
    n = len(x)
    q = calibration(rng, n, k, alpha, draws)
    width = s*q*(k/n)**2
    factor = math.exp(q*math.sqrt(2/n))
    return (m-width, m+width), (s/factor, s*factor)


def signed_check(rng):
    # Verify positive affine equivariance with identical calibration streams.
    z = rng.normal(size=80)
    x = z*abs(z)
    base = signed_box(x, np.random.default_rng(1))
    moved = signed_box(3+2*x, np.random.default_rng(1))
    np.testing.assert_allclose(np.array(base)*2+np.array([[3], [0]]), moved)
    for n in (64, 256, 1024):
        results = []
        for _ in range(32):
            q = calibration(rng, n, draws=199)
            z = rng.normal(size=(128, n))
            m, s = signed_fit(z*abs(z))
            results.extend(zip(n*n*np.abs(m), np.sqrt(n)*np.abs(np.log(s)),
                               (n*n*np.abs(m) <= q*49*s) &
                               (np.sqrt(n/2)*np.abs(np.log(s)) <= q)))
        a, b, covered = np.array(results).T
        print(f"Signed square n={n:4}  scaled medians {np.median(a):.4f}, "
              f"{np.median(b):.4f}   joint coverage {covered.mean():.4f}")
        assert .91 < covered.mean() < .985
        assert .5 < np.median(a) < 150 and .65 < np.median(b) < 1.3


def sine_sample(rng, n, freq):
    # |V| is uniform on [0, 1/2] at every frequency. Sample its sign conditionally.
    a = rng.uniform(0, .5, size=n)
    positive = 2*rng.uniform(size=n) < 1+np.sin(2*np.pi*freq*a)
    return np.where(positive, a, -a)


def sine_estimate(v, upper, threshold=.15, radius=4.):
    """Grid pilot, quadratic refinement and one step for moderate finite bands.

    Uses the transformed observations V=exp(-X)-1/2. Returns the pilot,
    the refined fit, and the unprojected one-step estimate.
    """
    v = np.asarray(v, dtype=float)
    if v.ndim != 1 or not v.size or not np.all(np.abs(v) <= .5):
        raise ValueError("Expected a vector of transformed observations in [-1/2,1/2].")
    if not (math.isfinite(upper) and upper >= 1 and 0 < threshold < 1-math.log(2)
            and math.isfinite(radius) and radius > 0):
        raise ValueError("Check the declared band and pilot settings.")
    n = v.size
    phase = 2*np.pi*v
    steps = math.ceil(upper*n)
    first = 0.
    for pos in range(0, steps+1, 512):
        grid = np.arange(pos, min(pos+512, steps+1))*upper/steps
        # 1+sin(w)=2 sin^2(w/2+pi/4), stable near troughs.
        with np.errstate(divide="ignore"):
            logs = np.log(2.)+2*np.log(np.abs(np.sin(np.outer(grid, phase/2)+np.pi/4)))
        keep = np.flatnonzero(logs.mean(axis=1) > threshold)
        if keep.size:
            first = grid[keep[0]]
            break

    def contrast(t):
        return .5*(1-np.sinc(2*t))-2*np.mean(np.sin(t*phase))

    # Bracket locally using a second mesh. This is a numerical illustration,
    # not an exact global minimization certificate.
    a, b = max(0., first-2*radius), min(upper, first+2*radius)
    grid = np.linspace(a, b, math.ceil((b-a)*max(10, math.sqrt(n)))+1)
    idx = np.argmin([contrast(t) for t in grid])
    lo, hi = grid[max(0, idx-1)], grid[min(len(grid)-1, idx+1)]
    fit = minimize_scalar(contrast, bounds=(lo, hi), method="bounded")
    t = min((lo, fit.x, hi), key=contrast)
    eps = n**(-.1)
    sample = phase*np.cos(t*phase)/(1+np.sin(t*phase)+eps)

    def center(z):
        g = 1+math.sin(2*math.pi*t*z)
        return 2*math.pi*z*math.cos(2*math.pi*t*z)*g/(g+eps)

    correction = sample.mean()-quad(center, -.5, .5, limit=200)[0]
    return first, t, t+3*correction/np.pi**2


def sine_check(rng):
    def root(t, x):
        return abs(math.sin(math.pi*t*x)+math.cos(math.pi*t*x))

    for t in (0., .5, 2.25, 25.):
        h = 1.e-4
        knots = []
        for freq in (t, t+h):
            if freq:
                knots.extend(v for j in range(-30, 31)
                             if -.5 < (v := (j-.25)/freq) < .5)
        val = quad(lambda x: .5*((root(t+h, x)-root(t, x))/h)**2,
                   -.5, .5, points=knots, limit=250)[0]
        print(f"Sine H^2 / h^2   t={t:5}  value={val:.7f}")
        assert abs(val-np.pi**2/24) < .001

    # Integer frequency alternatives are orthogonal after centering.
    nodes, weights = np.polynomial.legendre.leggauss(128)
    densities = 1+np.sin(np.pi*np.outer(np.arange(1, 17), nodes))
    products = (densities*weights/2) @ densities.T
    np.testing.assert_allclose(products, 1+np.eye(16)/2, atol=1e-12, rtol=0)
    divergence = quad(lambda x: 0 if not (g := 1+math.sin(2*math.pi*x))
                      else g*math.log(g), -.5, .5, points=[-.25])[0]
    print(f"Integer KL from uniform   {divergence:.9f}")
    assert abs(divergence-(1-math.log(2))) < 1e-10

    for truth in (0., 2.5, 7.25):
        n = 128
        fits = np.asarray([sine_estimate(sine_sample(rng, n, truth), 8.)
                           for _ in range(24)])
        errors = (fits[:, -1]-truth)*math.sqrt(n*np.pi**2/3)
        print(f"Band [0,8]  t={truth:4}   median absolute standardized error "
              f"{np.median(abs(errors)):.3f}")
        assert np.median(abs(errors)) < 2.5


if __name__ == "__main__":
    signed_check(np.random.default_rng(151))
    sine_check(np.random.default_rng(150))
