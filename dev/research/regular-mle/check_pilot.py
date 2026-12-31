"""Check row coverage and the two continuous pilot counterexamples in restricted-fits.md."""
from collections import Counter
import csv
from pathlib import Path

import mpmath as mp


def rows():
    with Path(__file__).with_name("coverage.csv").open() as stream:
        data = [r for r in csv.DictReader(stream) if r["comparison"] == "Local only"]
    counts = Counter(r["family"] for r in data)
    assert counts == dict(fpareto=13, pareto3=2, pareto4=5, nsbeta=7, genbeta=4, fatigue=1)
    assert len({(r["family"], r["held"]) for r in data}) == 32
    for r in data:
        assert r["global_verdict"] == "unbounded"
        assert set(r["free"].split("+")) <= {
            "min", "max", "mu", "scale", "shape", "shape1", "shape2", "shape3",
            "alpha", "beta"}
    print("Local-only masks:", counts)


def ks(values):
    n = len(values)
    return max(max(mp.mpf(i+1)/n-f, f-mp.mpf(i)/n) for i, f in enumerate(values))


def power():
    n = 1000
    x = [mp.root(mp.mpf(i)/n, 3) for i in range(1, n+1)]
    x[0], x[-1] = -11, mp.root(1-mp.mpf(1)/(2*n), 3)
    k = ks([max(0, v)**3 for v in x])
    assert abs(k-mp.mpf(1)/n) < 1e-35
    ratio = (1-x[124])/((1-x[511])*(1-(1-x[124])/11))
    assert ratio < 2.62 and mp.mpf(".510")**mp.mpf("2.62") > .17
    print("nsbeta KS", float(k), "log ratio upper bound", float(ratio))


def genbeta():
    n = 20
    x = [mp.mpf(2*i-1)/(2*n-1) for i in range(1, n+1)]
    prev = mp.inf
    for p in map(mp.mpf, [1000, 100000, 10000000]):
        a, c = 1/p, (2*n-1)/p
        s = mp.exp(1/p**2)
        y = [(v/s)**p for v in x]
        f = [mp.betainc(a, c, 0, t, regularized=True) for t in y]
        gap = ks(f)-mp.mpf(1)/(2*n)
        log_l = n*mp.log(p/(s*mp.beta(a, c))) + (c-1)*sum(mp.log1p(-t) for t in y)
        assert 0 <= gap < prev
        prev = gap
        print(f"p={int(p)} KS excess={float(gap):.7g} log L={float(log_l):.6f}")
    assert gap < 2e-6 and log_l > 15


if __name__ == "__main__":
    with mp.workdps(45):
        rows()
        power()
        genbeta()
