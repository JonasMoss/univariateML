"""Report #87 from the retained rows and independently check a near-contact.

Pass a directory containing direct.csv and conditional.csv to check a rerun.
"""
import csv
import math
from pathlib import Path
import sys

import mpmath as mp
from scipy.stats import beta


def contact():
    """Unit spacings after the first gap. Solve B, B_b and a B_a at b=d/a."""
    with mp.workdps(50):
        def equations(gap, a, b):
            z = [-b]+[(gap+i)/a-b for i in range(48)]
            p = [mp.ncdf(x) for x in z]
            w = [mp.npdf(x)/y for x, y in zip(z, p)]
            return (a*b+mp.fsum(map(mp.log, p)), a-mp.fsum(w),
                    a*b-mp.fsum((x+b)*y for x, y in zip(z, w)))
        g, a, b = mp.findroot(equations, (3.88, 2.88, .9))
        assert max(map(abs, equations(g, a, b))) < mp.mpf("1e-40")
        z = (g+48)/a-b
        assert 2*mp.npdf(z)/z/(1-mp.exp(-z/a)) < mp.mpf("1e-60")
        assert abs(g-mp.mpf("3.880706218124289")) < mp.mpf("1e-14")
        print("gap, width, location/width", *(mp.nstr(x, 17) for x in (g, a, b)))


def direct(file):
    with file.open() as stream:
        rows = [{k: int(v) for k, v in r.items()} for r in csv.DictReader(stream)]
    assert len(rows) == 12
    for j, r in enumerate(rows):
        assert r["seed"] == 87122900+j and r["edges"] == 1+(j >= 8)
        assert r["n"] == 2**(20-(j >= 8))
        assert r["hard"]+r["smooth"]+r["unresolved"] == r["n"]
        assert 0 <= r["smooth192"] <= r["smooth"]
    for e in (1, 2):
        sums = {k: sum(r[k] for r in rows if r["edges"] == e) for k in rows[0]}
        n, h, s = (sums[k] for k in ("n", "hard", "smooth"))
        # Each endpoint uses one binomial lower limit. Unresolved paths
        # contribute to neither count. Large and small arrival errors enter
        # opposite sides of the probability interval.
        lo = beta.ppf(.025, h, n-h+1) - e*math.exp(-.35*51.2)
        hi = 1-beta.ppf(.025, s, n-s+1) + e*math.exp(-384*(.65-1-math.log(.65)))
        print("edges", e, "hard/smooth/unresolved", h, s, n-h-s)
        print("empirical range", h/n, 1-s/n, "95% interval", lo, hi)
        print("smooth192/tiny/levels", *(sums[k] for k in
              ("smooth192", "tiny", "level4", "level8", "level12")))
        if not n-h-s:
            p = h/n
            print("standard error", math.sqrt(p*(1-p)/n))
            if e == 1:
                print("ordinary skew-t probability", (1-p)/2, ((1-hi)/2, (1-lo)/2))


def conditional(file):
    with file.open() as stream:
        rows = list(csv.DictReader(stream))
    assert [int(r["kernel_df"]) for r in rows] == [0, 2, 4, 11]
    for r in rows:
        n = int(r["n"])
        path = [float(r[f"start{j}"]) for j in range(1, 6)]
        assert 1 >= path[0] and all(x >= y for x, y in zip(path, path[1:])) and path[-1] >= 0
        # Maurer & Pontil (2009), Theorem 4, on the bounded smooth weight.
        # Allow for the CSV rounding in all inputs.
        u = math.log(2/.05)
        margin = math.sqrt(2*u)*(float(r["mcse"])+1e-9)+7*u/(3*(n-1))
        upper = path[-1]+1e-9+margin+float(r["tail_error"])*1.01
        print("kernel df", r["kernel_df"], "hard upper estimate", path[-1],
              "one-sided 95% upper limit", upper)


if __name__ == "__main__":
    contact()
    if len(sys.argv) == 1:
        root = Path(__file__)
        direct(root.with_suffix(".csv"))
        conditional(root.with_name(root.stem+"-conditional.csv"))
    else:
        direct(Path(sys.argv[1])/"direct.csv")
        conditional(Path(sys.argv[1])/"conditional.csv")
