"""Beta shape drift on [0,1]. Score predictors only, no stationary point search."""
import os
from math import asin, exp, pi, sqrt

for variable in ("OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS", "OMP_NUM_THREADS"):
    os.environ[variable] = "1"

import numpy as np
from scipy.integrate import quad
from scipy.special import ndtr

RHO = pi**2 / 6 - 1
SEED = 20261213
REPS = 20000


def phi2(a, b, r):
    """Integrate the conditional normal probability."""
    scale = sqrt(1 - r*r)
    value, error = quad(lambda x: exp(-x*x/2) * ndtr((b-r*x)/scale),
                        -np.inf, a, epsabs=1e-12, epsrel=1e-12)
    assert error < 1e-10
    return value / sqrt(2*pi)


def limits(h1, h2):
    scale = sqrt(1 - RHO**2)
    return (phi2(scale*h1, scale*h2, RHO),
            phi2(h1-RHO*h2, h2-RHO*h1, -RHO))


def predictors(rng, n, h1, h2):
    # Drift h is in the shapes. Evaluate the scores at the uniform reference.
    peak = four = 0
    for start in range(0, REPS, 256):
        x = rng.beta(1+h1/sqrt(n), 1+h2/sqrt(n), (min(256, REPS-start), n))
        assert np.all((0 < x) & (x < 1))
        s1 = (n + np.log(x).sum(axis=1)) / sqrt(n)
        s2 = (n + np.log1p(-x).sum(axis=1)) / sqrt(n)
        # Peak requires I^{-1} S > 0. All four branches require S > 0.
        peak += np.count_nonzero((s1+RHO*s2 > 0) & (s2+RHO*s1 > 0))
        four += np.count_nonzero((s1 > 0) & (s2 > 0))
    assert four <= peak
    return peak, four


if __name__ == "__main__":
    shift = asin(RHO)/(2*pi)
    np.testing.assert_allclose(limits(0, 0), (0.25+shift, 0.25-shift),
                               rtol=0, atol=1e-12)
    rng = np.random.default_rng(SEED)
    print(f"Score predictors only, seed {SEED}, {REPS} replicates per row")
    print("h1 h2    n   peak    freq   limit   four    freq   limit")
    for h in [(0, 0), (1, 1), (-1, -1), (1, 0), (1, -1)]:
        p, q = limits(*h)
        for n in (64, 1024):
            a, b = predictors(rng, n, *h)
            print(f"{h[0]:2} {h[1]:2} {n:4} {a:6} {a/REPS:.5f} {p:.5f}"
                  f" {b:6} {b/REPS:.5f} {q:.5f}")


def plot_drift(path):
    """Draw the probability curves for equal drifts without rerunning the samples."""
    import matplotlib.pyplot as plt
    from matplotlib.ticker import PercentFormatter

    h = np.linspace(-3, 3, 241)
    peak, four = np.array([limits(x, x) for x in h]).T
    navy, teal, orange = "#172E48", "#087864", "#B35423"
    fig, ax = plt.subplots(figsize=(8.6, 4.15))
    fig.subplots_adjust(left=.096, right=.965, bottom=.19, top=.76)
    fig.text(.045, .89, "How often does a local beta maximum exist?",
             weight="bold", fontsize=16, color=navy)
    fig.text(.045, .81, r"Both true shapes are $1+h/\sqrt{n}$. Both shapes and endpoints are fitted.",
             fontsize=11, color=navy)
    ax.set_xlim(-3, 3)
    ax.set_ylim(0, 1)
    ax.axvline(0, color="#8D99A4", lw=1, ls="--")
    ax.grid(axis="y", color="#DFE5EA", lw=.8)
    ax.yaxis.set_major_formatter(PercentFormatter(1))
    for line, label, color in [(peak, "A nearby maximum", teal),
                               (four, "A maximum with three saddles", orange)]:
        ax.plot(h, line, lw=2.6, color=color, label=label)
        for x in (-1, 0, 1):
            p = line[h == x][0]
            ax.scatter(x, p, c=color, edgecolor="white", s=56, zorder=3)
            if color == teal or x == 0:
                ax.annotate(f"{p:.1%}", (x, p), xytext=(-8, 8), ha="right",
                            textcoords="offset points", color=color, weight="bold")
    ax.spines[:].set_visible(False)
    ax.tick_params(length=0, pad=5, colors=navy)
    ax.set_xlabel("Common shape drift  h", color=navy, labelpad=5)
    ax.legend(loc="upper left", frameon=False, labelcolor=navy, fontsize=9.5)
    fig.savefig(path, dpi=150)
    plt.close(fig)
