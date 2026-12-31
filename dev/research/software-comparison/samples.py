"""Write the samples (hexadecimal floats, so R and Python read the same data)."""
import csv
import sys

import numpy as np

from settings import SEED

rng = np.random.default_rng(SEED)
cases = []


def add(family, stratum, x):
    k = sum(1 for c in cases if c[0] == family) + 1
    cases.append((family, stratum, f"{family}-{k:02d}", np.asarray(x, dtype=float)))


# Ordinary interior samples.
for _ in range(10):
    add("gamma", "control", rng.gamma(2, 1.5, 50))
    add("weibull", "control", 2 * rng.weibull(1.5, 50))
    add("lnorm", "control", np.exp(rng.normal(0.5, 0.8, 50)))
    add("logis", "control", rng.logistic(1, 2, 50))
    add("beta", "control", rng.beta(2, 3, 50))
    add("cauchy", "control", 1 + 2 * rng.standard_cauchy(50))
    add("t", "control", 1 + 2 * rng.standard_t(5, 100))
    add("nbinom", "control", rng.negative_binomial(2, 2 / 7, 50))
    add("lomax", "control", rng.pareto(2, 100))

# Near-constant and constant data.
for fam, centre in [("gamma", 1), ("weibull", 1), ("lnorm", 1), ("logis", 1), ("beta", 0.3)]:
    for e in (2, 4, 6, 8):
        for _ in range(5):
            add(fam, f"near-constant 1e-{e}", centre * (1 + 10.0**-e * rng.normal(size=20)))
for fam in ("gamma", "weibull", "lnorm", "logis", "cauchy", "t", "lomax"):
    for v in (1.0, 2.7, 1000.0):
        add(fam, "constant", np.full(10, v))
for v in (0.5, 0.3, 0.9):
    add("beta", "constant", np.full(10, v))
for v in (1.0, 3.0, 40.0):
    add("nbinom", "constant", np.full(10, v))

# Atoms.
for k, n, name in [(5, 11, "atom below half"), (5, 10, "atom at half"), (6, 11, "atom above half")]:
    for _ in range(10):
        add("cauchy", name, np.r_[np.zeros(k), rng.normal(size=n - k)])
add("cauchy", "two balanced values", [0.0] * 5 + [1.0] * 5)
for _ in range(10):
    add("t", "atom above half", np.r_[np.zeros(6), rng.normal(size=5)])

# Faces with a finite supremum: normal, Poisson and exponential.
for _ in range(10):
    add("t", "normal data", rng.normal(size=100))
    add("t", "uniform data", rng.uniform(-1, 1, 50))
    add("nbinom", "Poisson data", rng.poisson(5, 50))
    add("nbinom", "binomial data", rng.binomial(10, 0.5, 50))
    add("lomax", "exponential data", rng.exponential(1, 50))
    add("lomax", "gamma data", rng.gamma(3, 1, 50))
add("nbinom", "variance equals mean", [0, 2] * 5)
add("nbinom", "variance equals mean", [2, 2, 2, 6] * 3)
add("nbinom", "variance equals mean", [6, 12] * 5)

# Several local suprema. The t samples have negative excess kurtosis, so
# the normal limit is a local supremum, and a second peak at df between 1 and 3;
# the design used truth.py only. The Lomax triples have two peaks.
base = np.array([1, 2, 3, 4, 18.4, 18.8])
add("t", "two clusters", np.r_[-base, base])
for _ in range(9):
    y = base * (1 + 0.02 * rng.normal(size=6))
    add("t", "two clusters", np.r_[-y, y])
for a in (3, 4, 5, 7, 8, 9):
    add("lomax", "two peaks", [a, 500, 1910])
for b in (20, 28, 30, 100):
    add("lomax", "two observations", [1, b])

with open(sys.argv[1], "w", newline="") as f:
    w = csv.writer(f)
    w.writerow(["case", "family", "stratum", "x"])
    for fam, stratum, case, x in cases:
        w.writerow([case, fam, stratum, " ".join(float(v).hex() for v in x)])
