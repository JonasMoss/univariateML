"""Seeded check of the two unit-edge stationary points. Requires NumPy and SciPy."""
import numpy as np
from scipy.optimize import brentq
from scipy.special import expit

# Feller-Pareto with scale and upper beta shape one, gamma held, lower
# beta shape p free, truth gamma*p=1.  CDF (1+x**(-gamma))**(-p).
# Use log clearance even when exp(u) would underflow or min-exp(u) would
# round to min.  d contains the positive spacings above the minimum.
def profile(d, g, u):
    t = np.exp(u)
    y = d + t
    w = expit(g * u)
    v = 1 / (1 + y**g)
    total = np.logaddexp(0, -g*u) + np.log1p(y**(-g)).sum()
    a = g * (d.size + 1) / total  # gamma*p at the exact fixed-t fit
    r = t / y
    b = 1 + r.sum()
    c = w + (r * (1-v)).sum()
    score = (a-1)*b - (a+g)*c
    da = a * g * (b-c) / total
    db = (r*(1-r)).sum()
    dc = g*w*(1-w) + (r*(1-v)*(1-r+g*r*v)).sum()
    curvature = da*(b-c) + (a-1)*db - (a+g)*dc
    return score, curvature, a


def height(d, g, u):
    # At fixed t the fitted p times the log sum equals n.
    t = np.exp(u)
    y = d + t
    a = profile(d, g, u)[2]
    return ((d.size+1)*(np.log(a)-1) - u - np.log(y).sum()
            - np.logaddexp(0, g*u) - np.log1p(y**g).sum())


def check(g, n, reps, rng):
    power = max(1.5, 0.5/g)
    pairs, positive, mismatch = [], 0, 0
    for _ in range(reps):
        e = rng.exponential(size=n)
        x = np.expm1(g*e)**(-1/g)
        z = (n-e.sum()) / np.sqrt(n)  # Gaussian oracle at true threshold
        m = x.min()
        d = x[x > m] - m
        positive += int(z > 0)
        # A fixed trial between the predicted saddle and maximum. A miss
        # here is inconclusive. This is a bracket test, not an exhaustive scan.
        mid = -(power+1)*np.log(n)
        def score(u):
            return profile(d, g, u)[0]
        witnessed = score(mid) > 0 and score(-10*np.sqrt(n)) < 0 and score(0) < 0
        mismatch += int(witnessed != (z > 0))
        if not witnessed:
            continue
        saddle = brentq(score, -10*np.sqrt(n), mid)
        peak = brentq(score, mid, 0)
        for u, sign in [(saddle, 1), (peak, -1)]:
            residual, curvature, a = profile(d, g, u)
            assert abs(residual) < 1e-8 and curvature*sign > 0
            # At the saddle the exponent excess can be below one ulp.
            assert a > 1 if sign < 0 else a >= 1-1e-12
        w = np.exp(peak + power*np.log(n))
        predicted_z = (w if g >= 1/3 else 0) + ((1+g)*w**g if g <= 1/3 else 0)
        gap = 2*(height(d, g, peak)-height(d, g, saddle))
        assert gap > 0
        pairs.append([abs(predicted_z-z), abs(-saddle/np.sqrt(n)-z), abs(gap-z*z)])
    assert pairs
    print(f"{g:.4f} {n:6d} {reps:4d} {positive:4d} {len(pairs):4d} {mismatch:4d}",
          " ".join(f"{v:.5f}" for v in np.median(pairs, axis=0)))


def plot_example(path):
    """Plot the eleventh sample of the first simulation batch."""
    import matplotlib.pyplot as plt

    e = np.random.default_rng(20261213).exponential(size=(11, 1024))[-1]
    x = 1 / np.expm1(e)
    d = x[x > x.min()] - x.min()
    def score(u):
        return profile(d, 1, u)[0]
    saddle = brentq(score, -300, -17)
    peak = brentq(score, -17, 0)
    base = height(d, 1, saddle)
    navy, teal, orange = "#183451", "#007769", "#B24D1B"
    fig, ax = plt.subplots(figsize=(9.4, 4.6))
    fig.subplots_adjust(left=.105, bottom=.2, right=.957, top=.79)
    fig.text(.055, .898, "A local maximum and a saddle near the sample minimum",
             fontsize=16, weight="bold", color=navy)
    fig.text(.055, .835, "Feller–Pareto   /   1,024 observations   /   Free threshold and lower shape",
             color="#475C72", fontsize=11)
    u = np.linspace(-120, -6.15, 750)
    ax.plot(u, [height(d, 1, a)-base for a in u], color=navy, lw=2.5)
    for a, label, color, offset in ((saddle, "Saddle", orange, (-12, 37)),
                                    (peak, "Local maximum", teal, (-120, 35))):
        point = (a, height(d, 1, a)-base)
        ax.scatter(*point, s=68, color=color, edgecolor="white", zorder=3)
        ax.annotate(f"{label}\nGap = {np.exp(a):.2g}", point, xytext=offset,
                    textcoords="offset points", color=color, weight="bold",
                    arrowprops=dict(arrowstyle="-", color=color, shrinkB=7))
    ax.set_xlim(-121, -3)
    ax.set_ylim(-.25, 1.95)
    ax.set_xticks([-120, -100, -80, -60, -40, -20, -10])
    ax.set_xlabel("Log gap between sample minimum and fitted threshold", labelpad=9)
    ax.set_ylabel("Log likelihood above saddle", labelpad=8)
    ax.grid(axis="y", color="#DBE3EA")
    ax.set_axisbelow(True)
    ax.spines[:].set_visible(False)
    ax.tick_params(length=0, pad=5, colors=navy)
    fig.text(.055, .033, "Moving left brings the threshold closer to the minimum. The likelihood rises without bound.",
             color="#475C72", fontsize=10)
    fig.savefig(path, dpi=150)
    plt.close(fig)


if __name__ == "__main__":
    rng = np.random.default_rng(20261213)
    print("gamma n reps Zpositive pairs mismatch median_peak_error median_saddle_error median_gap_error")
    for g in (1, 1/3, 1/5):
        for n, reps in ((1024, 512), (16384, 256), (131072, 64)):
            check(g, n, reps, rng)
