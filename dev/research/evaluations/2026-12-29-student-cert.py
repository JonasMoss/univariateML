"""Replay #163. See the accompanying note for the two probe builds."""
from collections import Counter
from pathlib import Path
import runpy
import sys

import mpmath as mp
import numpy as np
from scipy.special import gammaln


HERE = Path(__file__).resolve().parent
mp.mp.dps = 50


def samples():
    study = runpy.run_path(str(HERE / "2026-12-29-student-existence.py"))
    pilot = runpy.run_path(str(study["BASELINE"].with_name("pilot.py")))
    replay = runpy.run_path(str(HERE / "2026-12-29-student-existence-compare.py"))
    return study["classify"], replay["pilot_samples"](study, pilot)


def grid(x):
    """Independent starts from median and MAD. Profile 401 fixed shapes in parallel."""
    v = np.geomspace(1, 1000, 401)
    m = np.full_like(v, np.median(x))
    s = np.full_like(v, np.median(np.abs(x - m[0])))
    for _ in range(1000):
        z = (x - m[:, None])/s[:, None]
        w = (v[:, None]+1)/(v[:, None]+z*z)
        a = (x*w).sum(axis=1)/w.sum(axis=1)
        b = np.sqrt((w*(x-a[:, None])**2).mean(axis=1))
        if np.max((abs(a-m)+abs(b-s))/s) < 1e-12:
            break
        m, s = a, b
    else:
        raise AssertionError("grid did not converge")
    c = gammaln((v+1)/2)-gammaln(v/2)-np.log(np.pi*v)/2-np.log(s)
    ll = len(x)*c - (v+1)/2*np.log1p(z*z/v[:, None]).sum(axis=1)
    k = ll.argmax()
    return (m[k], s[k], v[k]), (m[0], s[0]), ll[k]


def check_root(row, fit):
    start, edge, best_grid = grid(np.asarray(row))
    x = list(map(mp.mpf, row))
    n = len(x)

    def score(m, s, v):
        z = [(y-m)/s for y in x]
        r = mp.fsum(t*t/(v+t*t) for t in z)
        c = mp.digamma((v+1)/2)-mp.digamma(v/2)-1/v
        return ((v+1)*mp.fsum(t/(v+t*t) for t in z)/s,
                ((v+1)*r-n)/s,
                (n*c+(v+1)*r/v-mp.fsum(mp.log1p(t*t/v) for t in z))/2)

    def loglik(m, s, v):
        c = mp.loggamma((v+1)/2)-mp.loggamma(v/2)-mp.log(mp.pi*v)/2-mp.log(s)
        return n*c - (v+1)/2*mp.fsum(mp.log1p(((y-m)/s)**2/v) for y in x)

    root = mp.findroot(score, start)
    m, s, v = root
    assert s > 0 and v > 1 and max(map(abs, score(*root))) < mp.mpf("1e-35")
    mp.cholesky(-mp.jacobian(score, root))  # positive definite observed information
    cauchy = mp.findroot(lambda a, b: score(a, b, mp.mpf(1))[:2], edge)
    mean = mp.fsum(x)/n
    normal = -n*(mp.log(2*mp.pi*mp.fsum((y-mean)**2 for y in x)/n)+1)/2
    ll = loglik(*root)
    gain = ll-loglik(*cauchy, mp.mpf(1))
    assert cauchy[1] > 0 and gain > 0 and ll > normal and ll >= best_grid-1e-9
    err = max(abs(a-b)/u for a, b, u in zip(root, fit, (max(abs(m), s), s, v)))
    assert err < 1e-10 and abs(ll-fit[3]) < 1e-9
    return float(err), float(abs(ll-fit[3])), float(gain), float(ll-normal)


def compare(classify, rows, old, new):
    def read(file):
        fields = [line.split() for line in Path(file).read_text().splitlines()]
        assert len(fields) == len(rows) == 1800 and all(len(f) == 6 for f in fields)
        return [(f[0], *map(float, f[1:])) for f in fields]

    before, after = read(old), read(new)
    groups, checks = Counter(), []
    for i, (x, a, b) in enumerate(zip(rows, before, after)):
        label = classify(x)
        groups[label, a[0], b[0]] += 1
        assert label == "gap" or label == b[0], i
        if a[0] == "unchecked":
            assert b[0] == "finite", i
            checks.append(check_root(x, b[1:5]))
            if i in (65, 296):
                print(i, b[1:5], checks[-1])
        else:
            assert a[:5] == b[:5], i
    assert groups == {
        ("finite", "finite", "finite"): 1197,
        ("finite", "unchecked", "finite"): 92,
        ("normal", "normal", "normal"): 313,
        ("gap", "normal", "normal"): 181,
        ("gap", "finite", "finite"): 17,
    }, groups
    print(groups)
    print("CPU seconds", sum(a[-1] for a in before), sum(b[-1] for b in after))
    changed = [i for i, a in enumerate(before) if a[0] == "unchecked"]
    print("CPU seconds on the 92", *(sum(run[i][-1] for i in changed) for run in (before, after)))
    print("max coefficient and log likelihood errors", np.max(checks, axis=0)[:2])
    print("min gains over Cauchy and normal", np.min(checks, axis=0)[2:])


if __name__ == "__main__":
    classify, rows = samples()
    if sys.argv[1:] == ["--input"]:
        for x in rows:
            print(len(x), *x)
    else:
        compare(classify, rows, *sys.argv[1:])
