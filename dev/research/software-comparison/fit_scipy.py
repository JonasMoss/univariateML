"""SciPy fits. Usage: fit_scipy.py samples.csv out.csv"""
import csv
import sys
import warnings

import numpy as np
from scipy import stats

F0 = dict(floc=0)
# family: distribution, keywords matching the model, map (shapes, loc, scale) -> coefficients
SPEC = {
    "gamma": (stats.gamma, F0, lambda r: (r[0], r[2])),
    "weibull": (stats.weibull_min, F0, lambda r: (r[0], r[2])),
    "lnorm": (stats.lognorm, F0, lambda r: (float(np.log(r[2])), r[0])),
    "logis": (stats.logistic, {}, lambda r: r),
    "cauchy": (stats.cauchy, {}, lambda r: r),
    "t": (stats.t, {}, lambda r: r),
    "beta": (stats.beta, dict(floc=0, fscale=1), lambda r: r[:2]),
    "lomax": (stats.lomax, F0, lambda r: (r[0], r[2])),
}


def run(dist, x, kw):
    with warnings.catch_warnings(record=True) as w:
        warnings.simplefilter("always")
        try:
            res, err = tuple(float(v) for v in dist.fit(x, **kw)), ""
        except Exception as e:  # any failure is a study outcome
            res, err = None, f"{type(e).__name__}: {e}"
    seen = {f"{v.category.__name__}: {v.message}" for v in w
            if not issubclass(v.category, (DeprecationWarning, PendingDeprecationWarning))}
    return res, " | ".join(sorted(seen)), err


with open(sys.argv[1]) as f, open(sys.argv[2], "w", newline="") as g:
    out = csv.writer(g)
    out.writerow(["case", "tool", "par", "warning", "error"])
    for row in csv.DictReader(f):
        if row["family"] not in SPEC:
            continue
        x = np.array([float.fromhex(v) for v in row["x"].split()])
        dist, kw, conv = SPEC[row["family"]]
        res, w, e = run(dist, x, kw)
        out.writerow([row["case"], "scipy", " ".join(float(v).hex() for v in conv(res)) if res else "", w, e])
        if kw:  # the documented default also estimates loc (and scale for beta)
            res, w, e = run(dist, x, {})
            out.writerow([row["case"], "scipy-default", " ".join(v.hex() for v in res) if res else "", w, e])
