"""Numerical checks of the beta edge calculations. Requires NumPy and SciPy."""
import numpy as np
from scipy.optimize import brentq, root
from scipy.special import digamma, polygamma

rho = np.pi**2 / 6 - 1
info = np.array([[1., -rho], [-rho, 1.]])
cov = np.linalg.inv(info)


def patterns(z):
    """List limiting clearance patterns, with entries x on S and w off S."""
    for mask in range(4):
        slow = (np.array([1, 2]) & mask) != 0  # logarithmic scale
        mat = np.where(slow[None, :], cov, np.eye(2))
        a = np.linalg.solve(mat, z)
        if np.all(a > 0):
            yield slow, a


def uniform_equations(d, span, u, hessian=False):
    # Eliminate the two shapes by the exact endpoint equations.
    n = d.shape[1] + 1
    t = np.exp(u)
    width = span + t.sum()
    r = t[:, None] / (d + t[:, None])
    b = 1 + r.sum(axis=1)
    k = n * t / (width * b)
    delta = k / (1 - k.sum())
    shape = 1 + delta
    sums = u + np.log(d + t[:, None]).sum(axis=1)
    scores = sums - n * (np.log(width) + digamma(shape) - digamma(shape.sum()))
    if not hessian:
        return scores / np.sqrt(n)
    # Schur complement after profiling the two shapes.
    hh = n * (polygamma(1, shape.sum()) - np.diag(polygamma(1, shape)))
    hu = np.diag(b) - n * np.outer(np.ones(2), t) / width
    a = n * (1 + delta.sum()) / width
    uu = np.diag(delta * (r * (1-r)).sum(axis=1) - a*t) + a*np.outer(t, t)/width
    return np.linalg.eigvalsh(uu - hu.T @ np.linalg.solve(hh, hu))


def samples(n, count):
    rng = np.random.default_rng(20261213)
    found = {}
    for i in range(count):
        y = rng.random(n)
        z = cov @ ((np.array([np.log(y).sum(), np.log1p(-y).sum()]) + n) / np.sqrt(n))
        branches = list(patterns(z))
        assert len(branches) in (0, 2, 4)
        assert bool(branches) == bool(np.all(z > 0))
        if not branches or len(branches) in found or min(a.min() for _, a in branches) < .45:
            continue
        d = np.vstack((y[y > y.min()] - y.min(), y.max() - y[y < y.max()]))
        rows = []
        for slow, a in branches:
            start = np.where(slow, -np.sqrt(n)*a, np.log(a)-1.5*np.log(n))
            eq = lambda u: uniform_equations(d, np.ptp(y), u)
            fit = root(eq, start, tol=1e-10)
            assert np.linalg.norm(eq(fit.x)) < 1e-8
            eig = uniform_equations(d, np.ptp(y), fit.x, hessian=True)
            assert (eig > 0).sum() == slow.sum() and np.min(abs(eig)) > 1e-10
            rows.append(fit.x)
        assert all(np.linalg.norm(a-b) > 1 for j, a in enumerate(rows) for b in rows[:j])
        found[len(rows)] = i+1
        print(f"sample {i+1}, Z = {z}, log clearances in mask order")
        print(np.array(rows))
        if len(found) == 2:
            return
    raise AssertionError("Missing example")


def monte_carlo():
    # Count Gaussian sign regions, independently of finite-sample root solving.
    rng = np.random.default_rng(20261213)
    z = rng.multivariate_normal(np.zeros(2), cov, 500000)
    counts = (z > 0).all(axis=1).astype(int)
    counts += ((z[:, 0] > 0) & (z[:, 1] > rho*z[:, 0]))
    counts += ((z[:, 1] > 0) & (z[:, 0] > rho*z[:, 1]))
    counts += (z @ info > 0).all(axis=1)
    assert not (counts % 2).any()
    freq = np.bincount(counts)[::2] / len(z)
    r = np.arcsin(rho) / np.pi
    exact = np.array([.75-r/2, r, .25-r/2])
    print("0, 2, 4 points: Gaussian simulation", freq, "formula", exact)
    assert np.max(abs(freq-exact)) < .004


def mixed_check():
    """One fractional and one critical endpoint. Both shapes held."""
    rng = np.random.default_rng(136)
    p = np.array([1.5, 2.])
    for n in (1024, 16384):
        rates = np.array([n**(1/p[0]), np.sqrt(n*np.log(n))])
        errors = []
        for _ in range(96):
            x = rng.beta(*p, size=n)
            y = np.vstack((x, 1-x))
            m = y.min(axis=1)

            def equations(log_gaps, coupled):
                h = np.exp(log_gaps)-m
                width = 1 + (h.sum() if coupled else h)
                return ((p-1)*(1/(y+h[:, None])).sum(axis=1)
                        - n*(p.sum()-1)/width) / rates

            separate = root(equations, np.log(m), args=(False,), tol=1e-10)
            joint = root(equations, separate.x, args=(True,), tol=1e-10)
            for fit, mode in ((separate, False), (joint, True)):
                assert np.max(abs(equations(fit.x, mode))) < 1e-7
            errors.append(rates*abs(np.exp(joint.x)-np.exp(separate.x)))
        print("mixed median scaled coupling error", n, np.median(errors, axis=0))


def generalized_check():
    """Check a free upper shape and endpoint in log data at p=1, a=2."""
    n = 8192
    rng = np.random.default_rng(512)
    for i in range(100):
        y = rng.exponential(.5, size=n)
        d = y[y > y.min()] - y.min()
        # At p=1 the exact fixed-gap upper shape fit is -n/sum(log(1-exp(-a*y))).
        z = (n+np.log(-np.expm1(-2*y)).sum()) / np.sqrt(n)
        if not 1.1 < z < 2:
            continue

        def score(u):
            t = np.exp(u)
            gap = 2*(d+t)
            logs = np.log(-np.expm1(-gap)).sum() + np.log(-np.expm1(-2*t))
            return np.sqrt(n)*((-n/logs-1)*(2*t/np.expm1(2*t)
                              + 2*t*(1/np.expm1(gap)).sum()) - 2*n*t)

        mid = -2.5*np.log(n)
        assert score(-5*np.sqrt(n)) < 0 < score(mid) and score(-np.log(n)) < 0
        saddle = brentq(score, -5*np.sqrt(n), mid)
        peak = brentq(score, mid, -np.log(n))
        assert score(saddle-.01) < 0 < score(saddle+.01)
        assert score(peak-.01) > 0 > score(peak+.01)
        print("generalized beta sample, Z, log gaps", i+1, z, saddle, peak)
        return
    raise AssertionError("Missing generalized beta example")


def plot_regions(path):
    """Show the limiting Gaussian decisions in marginal standard deviation units."""
    import matplotlib.pyplot as plt
    from matplotlib.patches import Polygon

    rng = np.random.default_rng(20261213)
    z = rng.multivariate_normal(np.zeros(2), cov, 2200) / np.sqrt(cov[0, 0])
    ink, gray, gold, teal = "#172f4b", "#536e89", "#a24a14", "#006b5f"
    fig, ax = plt.subplots(figsize=(9, 5.4), facecolor="white")
    ax.set_position([.085, .14, .46, .73])
    fig.text(.048, .92, "When both beta endpoints move", color=ink, fontsize=17, weight="bold")
    lim = 3.15
    ax.set(xlim=(-lim, lim), ylim=(-lim, lim), aspect="equal")
    ax.set_facecolor("#edf2f7")
    ax.add_patch(Polygon([(0, 0), (lim, 0), (lim, lim), (0, lim)], color="#ffe4cb"))
    ax.add_patch(Polygon([(0, 0), (lim, rho*lim), (lim, lim), (rho*lim, lim)], color="#b3e8dc"))
    plus = (z > 0).all(axis=1)
    both = (z @ info > 0).all(axis=1)
    ax.scatter(*z.T, c=np.where(both, teal, np.where(plus, gold, gray)), s=3, lw=0, alpha=.5)
    for x, y in [(lim, rho*lim), (rho*lim, lim)]:
        ax.plot([0, x], [0, y], lw=1.15, color=teal)
    ax.axvline(0, color=ink, lw=1)
    ax.axhline(0, color=ink, lw=1)
    ax.spines[:].set_visible(False)
    ax.tick_params(length=0, colors=gray, labelsize=9)
    ax.set_xlabel("Left shape fluctuation (SD)", color=ink)
    ax.set_ylabel("Right shape fluctuation (SD)", color=ink)
    fig.text(.58, .805, "Uniform truth, all parameters free", fontsize=12, color=ink, weight="bold")
    fig.text(.58, .717, "Each dot is a draw from the limiting\nGaussian law for the two shapes.", fontsize=10, color=gray)
    for y, col, pct, desc in [(.58, gray, "63.84%", "No stationary point"),
                              (.426, gold, "22.31%", "A maximum and one saddle"),
                              (.272, teal, "13.84%", "A maximum and three saddles")]:
        fig.text(.58, y, pct, fontsize=17, weight="bold", color=col)
        fig.text(.58, y-.048, desc, fontsize=10.5, color=ink)
    fig.text(.58, .093, "The peak exists only in the upper right,\nwhere both fluctuations are positive.", fontsize=10, color=gray)
    fig.savefig(path, dpi=145)
    plt.close(fig)


if __name__ == "__main__":
    monte_carlo()
    samples(65536, 500)
    mixed_check()
    generalized_check()
