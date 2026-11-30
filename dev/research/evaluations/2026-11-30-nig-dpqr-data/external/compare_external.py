"""Compare scipy.stats.norminvgauss and fBasics::dnig/pnig with the NIG mpmath truth table.

Run from the repository root: python3 dev/research/evaluations/2026-11-30-nig-dpqr-data/external/compare_external.py
Writes rows.csv next to this script; the R half is compare_fbasics.R (needs fBasics, not a package dependency).
Rows whose truth log density or log probability is below -600 are excluded (the packages work on the natural scale).
Errors: |estimate - truth| / max(1, |truth|) for the log density and for the log of the smaller tail.
"""
import csv, json, math, pathlib, warnings
from scipy import stats
warnings.filterwarnings("ignore")
here = pathlib.Path(__file__).resolve().parent
truth = json.load(open("univariateML-cpp/include/cppunivariate/distributions/nig/truth.json"))
P = truth["parameters"]
num = lambda v: float(v.replace("Inf", "inf")) if isinstance(v, str) else float(v)
rows = []
for pt, x, ld, lp, lq in truth["values"]:
    x, ld, lp, lq = map(num, (x, ld, lp, lq))
    if math.isfinite(x) and min(ld, lp, lq) > -600:
        rows.append((pt, *P[pt], x, ld, lp, lq))
with open(here / "rows.csv", "w", newline="") as fh:
    w = csv.writer(fh); w.writerow("pt alpha beta delta mu x ld lp lq".split()); w.writerows(rows)
ok, bad = 0, []
for pt, a, b, d, m, x, ld, lp, lq in rows:
    try:
        D = stats.norminvgauss(a * d, b * d, loc=m, scale=d)
        e1 = abs(D.logpdf(x) - ld) / max(1, abs(ld))
        small = D.logcdf(x) if lp < lq else D.logsf(x)
        e2 = abs(small - min(lp, lq)) / max(1, abs(min(lp, lq)))
    except Exception:
        e1 = e2 = float("nan")
    if e1 < 1e-8 and e2 < 1e-8: ok += 1
    else: bad.append((pt, x, e1, e2))
import scipy; print(f"scipy {scipy.__version__}: rows within 1e-8: {ok}, outside or failed: {len(bad)}")
for pt, x, e1, e2 in bad: print(f"  set {pt} {P[pt]} x={x:.6g} logd {e1:.1e} logtail {e2:.1e}")
