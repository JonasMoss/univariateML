"""Check the spacing note's row partition and generalized beta path."""
import csv
from collections import Counter
from pathlib import Path

import numpy as np
from scipy.special import betainc, betaln, hyp2f1


def audit():
    with Path(__file__).with_name("coverage.csv").open() as stream:
        rows = [r for r in csv.DictReader(stream) if r["comparison"] == "Local only"]
    assert all(r["global_verdict"] == "unbounded" for r in rows)
    assert Counter(r["family"] for r in rows) == dict(
        fpareto=13, pareto3=2, pareto4=5, nsbeta=7, genbeta=4, fatigue=1)
    assert sorted(r["held"] for r in rows if r["family"] == "genbeta") == [
        "all free", "shape1", "shape1+shape3", "shape3"]
    print("32 local-only rows, 31 covered by the end-floor argument")


def check_path(n=20):
    i = np.arange(1, n+1)
    tau = np.sqrt(np.log1p(n)/n)
    assert 2/n + tau < .5
    print("power      KS       min D      max |D-1/(n+1)|   density at max    log L")
    for p in 10.**np.arange(2, 8):
        a, b = 1/p, n/p
        log_y = p*np.log(i/n) - 1/p
        # Keep y**a even when y itself underflows. Use the complementary tail at x_n.
        f = np.empty(n)
        f[:-1] = np.exp(a*log_y[:-1]-np.log(a)-betaln(a,b)) * hyp2f1(
            a, 1-b, a+1, np.exp(log_y[:-1]))
        f[-1] = 1-betainc(b, a, -np.expm1(log_y[-1]))
        ks = max(np.max(i/n-f), np.max(f-(i-1)/n))
        d = np.diff(np.r_[0., f, 1.])
        err = np.max(abs(d-1/(n+1)))
        log_q = np.log(p)-1/p**2-betaln(a, b)+(b-1)*np.log(-np.expm1(log_y))
        print(f"{p:5.0e}   {ks:.6f}   {min(d):.6f}      {err:.3e}          "
              f"{np.exp(log_q[-1]):12.3f}   {sum(log_q):8.3f}")
        if p >= 1e3:
            assert ks < tau and min(d) > n**-2
    assert err < 2e-6 and abs(np.exp(log_q[-1])/p-n/(n+1)) < 1e-4


if __name__ == "__main__":
    audit()
    check_path()
