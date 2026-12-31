"""Classify the fits. Usage: classify.py samples.csv r.csv scipy.csv [reference.csv] outdir"""
import csv
import re
import sys
from collections import Counter, defaultdict

import numpy as np

from settings import COEF_GRID, EXPLICIT, MODE_REL, TOL, TOL_GRID
from truth import loglik, mp, truth, witness

TOOLS = ["fitdistrplus", "MASS", "scipy"]
CATS = ["correct", "silent", "flagged", "error"]
LOCATIONS = {"logis": (0, 1), "cauchy": (0, 1), "lnorm": (0, 1), "t": (1, 2)}
sig = lambda v, d=6: "" if v is None else mp.nstr(mp.mpf(v), d)


def rows(path):
    with open(path) as f:
        return list(csv.DictReader(f))


def numbers(s):
    return [float.fromhex(v) if v[-1] in "0123456789" or "0x" in v else float(v) for v in s.split()]


def distance(family, p, q):
    """Largest relative coefficient error; a location is measured in units of the scale."""
    loc = LOCATIONS.get(family)
    d = [abs(a - b) / (abs(q[loc[1]]) if loc and i == loc[0] else abs(b)) for i, (a, b) in enumerate(zip(p, q))]
    return float(max(d))


def judge(r, tol=TOL, coef=None):
    """Category and cause of one fit; r holds the measured quantities."""
    if r["error"]:
        return ("correct", "explicit report") if not r["exists"] and re.search(EXPLICIT, r["error"], re.I) \
            else ("error", "no estimate" if r["exists"] else "error, no MLE")
    good = r["exists"] and r["def"] is not None and (r["def"] <= tol if coef is None else r["dist"] <= coef)
    if good:
        return "correct", "warning on a right estimate" if r["warning"] else ""
    cat = "flagged" if r["warning"] else "silent"
    if not r["exists"]:
        return cat, "no MLE exists"
    if r["def"] is None:
        return cat, "outside the parameter space"
    return cat, "non-global mode" if r["mode"] else "inaccurate"


samples = rows(sys.argv[1])
fits = defaultdict(dict)
for path in sys.argv[2:-1]:
    for r in rows(path):
        fits[r["case"]][r["tool"]] = r
outdir = sys.argv[-1]

results, default, reference = [], [], []
for s in samples:
    fam, x = s["family"], np.array(numbers(s["x"]))
    t = truth(fam, x)
    best = t["modes"][0][1] if t["exists"] else None
    base = dict(case=s["case"], family=fam, stratum=s["stratum"], n=len(x), exists=t["exists"], limit=t["limit"],
                sup=t["sup"], best=best)
    for tool, f in fits[s["case"]].items():
        r = dict(base, tool=tool, warning=f["warning"], error=f["error"], hidden=f.get("hidden", ""), se=f.get("se", ""), par=numbers(f["par"]))
        if f["par"] == "" and f["error"] == "":
            raise RuntimeError(f"empty result: {s['case']} {tool}")
        r.update({"def": None, "dist": None, "mode": False, "ll": None})
        if tool == "scipy-default":
            default.append(dict(r, witness=witness(fam, x)))
            continue
        if not f["error"]:
            ll = loglik(fam, r["par"], x)
            if mp.isfinite(ll):
                r["ll"] = ll
                gap = t["sup"] - ll
                r["def"] = gap
                if gap < -mp.mpf(10) ** -20 and not (fam == "t" and r["par"][0] < 1):
                    raise RuntimeError(f"{tool} beats the reference on {s['case']}: {mp.nstr(gap, 5)}")
                if t["exists"]:
                    r["dist"] = distance(fam, r["par"], best)
                    r["mode"] = any(abs(ll - m) <= TOL and distance(fam, r["par"], q) <= MODE_REL
                                    for m, q in t["modes"][1:])
                    if t["limit_sup"] is not None and abs(ll - t["limit_sup"]) <= TOL:
                        r["mode"] = True
        if fam == "t" and r["ll"] is not None and r["par"][0] < 1:
            # The study model has df >= 1. Below one the likelihood is unbounded.
            r.update({"def": mp.inf, "dist": float("inf")})
        (results if tool in TOOLS else reference).append(r)

with open(f"{outdir}/results.csv", "w", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow("case family stratum n mle_exists limit sup_loglik mle tool estimate loglik deficiency category cause std_errors signal".split())
    for r in results:
        r["cat"], r["cause"] = judge(r)
        signal = r["error"] or r["warning"]
        w.writerow([r["case"], r["family"], r["stratum"], r["n"], "yes" if r["exists"] else "no", r["limit"],
                    sig(r["sup"], 10), " ".join(sig(v) for v in r["best"] or ()), r["tool"],
                    " ".join(sig(v) for v in r["par"]), sig(r["ll"], 10), sig(r["def"], 3), r["cat"], r["cause"], r["se"],
                    signal if len(signal) <= 90 else signal[:87] + "..."])


def table(title, groups, rs, key):
    print(f"\n### {title}\n")
    print("| group | tool | fits | correct | silently wrong | flagged | error |\n|---|---|---:|---:|---:|---:|---:|")
    for g in groups:
        for tool in TOOLS:
            c = Counter(r["cat"] for r in rs if key(r) == g and r["tool"] == tool)
            if c:
                print(f"| {g} | {tool} | {sum(c.values())} | " + " | ".join(str(c[k]) for k in CATS) + " |")


group = lambda r: "control" if r["stratum"] == "control" else \
    "MLE exists, delicate" if r["exists"] else "no MLE"
table("By existence", ["control", "MLE exists, delicate", "no MLE"], results, group)
table("By family, controls excluded", list(dict.fromkeys(s["family"] for s in samples)),
      [r for r in results if r["stratum"] != "control"], lambda r: r["family"])
table("By stratum", list(dict.fromkeys((s["family"], s["stratum"]) for s in samples)), results,
      lambda r: (r["family"], r["stratum"]))

print("\n### Causes\n")
for tool in TOOLS:
    print(tool, dict(Counter((r["cat"], r["cause"]) for r in results if r["tool"] == tool)))
print("\n### Warnings and missing standard errors among returned fits\n")
print("| tool | result | fits | visible warning | hidden warning | missing standard error |\n|---|---|---:|---:|---:|---:|")
for tool in TOOLS:
    for name, f in (("control, right", lambda r: r["stratum"] == "control" and r["cat"] == "correct"),
                    ("other, right", lambda r: r["stratum"] != "control" and r["cat"] == "correct"),
                    ("wrong", lambda r: r["cat"] != "correct")):
        rs = [r for r in results if r["tool"] == tool and not r["error"] and f(r)]
        print(f"| {tool} | {name} | {len(rs)} | {sum(bool(r['warning']) for r in rs)} | "
              f"{sum(bool(r['hidden']) for r in rs)} | {sum(r['se'] == 'missing' for r in rs)} |")
print("\n### Position of silent returns without an MLE, by limit\n")
for (tool, lim, pos), c in sorted(Counter(
        (r["tool"], r["limit"], "invalid" if r["ll"] is None else "unbounded" if not mp.isfinite(r["sup"]) else
         "within TOL of the supremum" if r["def"] <= TOL else "below the supremum by more than TOL")
        for r in results if r["cat"] == "silent" and not r["exists"]).items()):
    print(f"| {tool} | {lim} | {pos} | {c} |")

print("\n### Deficiency of silently wrong returns where the MLE exists\n")
for tool in TOOLS:
    d = sorted(float(r["def"]) for r in results if r["tool"] == tool and r["cat"] == "silent" and r["exists"] and r["def"] is not None)
    print(tool, [float(f"{v:.3g}") for v in d])

print("\n### Sensitivity\n\n| criterion | " + " | ".join(f"{t} correct / silent" for t in TOOLS) + " |")
for kind, grid in (("deficiency", TOL_GRID), ("coefficients", COEF_GRID)):
    for v in grid:
        cells = []
        for tool in TOOLS:
            c = Counter(judge(r, tol=v, coef=v if kind == "coefficients" else None)[0]
                        for r in results if r["tool"] == tool)
            cells.append(f"{c['correct']} / {c['silent']}")
        print(f"| {kind} <= {v:g} | " + " | ".join(cells) + " |")

print("\n### SciPy defaults (loc free; for beta also scale)\n")
print("| family | fits | ordinary return | with warning | error | returned loglik below witness |\n|---|---:|---:|---:|---:|---:|")
with open(f"{outdir}/scipy-default.csv", "w", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow("case family stratum estimate_shapes_loc_scale signal".split())
    for r in default:
        w.writerow([r["case"], r["family"], r["stratum"], " ".join(f"{v:.6g}" for v in r["par"]),
                    (r["error"] or r["warning"])[:90]])


def shifted(r):
    """Log likelihood of a location-shifted fit."""
    *shape, loc, scale = [mp.mpf(v) for v in r["par"]]
    if not all(mp.isfinite(v) for v in (*shape, loc, scale)) or scale <= 0:
        return -mp.inf
    x = [mp.mpf(float(v)) - loc for v in np.array(numbers(raw[r["case"]]))]
    if min(x) < 0 or (r["family"] == "beta" and max(x) > scale):
        return -mp.inf
    if r["family"] != "lomax" and (min(x) == 0 or (r["family"] == "beta" and max(x) == scale)):
        return mp.nan  # zero or infinite density at an endpoint
    if min(shape) <= 0:
        return -mp.inf
    if r["family"] == "beta":
        a, b = shape
        y = [v / scale for v in x]
        return sum((a - 1) * mp.log(v) + (b - 1) * mp.log1p(-v) for v in y) - len(y) * (mp.log(scale) + mp.log(mp.beta(a, b)))
    if r["family"] == "lnorm":
        m, s = mp.log(scale), shape[0]
        return sum(-mp.log(v) - (mp.log(v) - m) ** 2 / (2 * s * s) - mp.log(s) - mp.log(2 * mp.pi) / 2 for v in x)
    k = shape[0]
    if r["family"] == "gamma":
        return sum((k - 1) * mp.log(v) - v / scale - mp.loggamma(k) - k * mp.log(scale) for v in x)
    if r["family"] == "weibull":
        return sum(mp.log(k / scale) + (k - 1) * mp.log(v / scale) - (v / scale) ** k for v in x)
    return sum(mp.log(k / scale) - (k + 1) * mp.log1p(v / scale) for v in x)


raw = {s["case"]: s["x"] for s in samples}
for fam in dict.fromkeys(r["family"] for r in default):
    rs = [r for r in default if r["family"] == fam]
    ok = [r for r in rs if not r["error"]]
    low = sum(1 for r in ok if (lambda v: not mp.isnan(v) and v < r["witness"])(shifted(r)))
    print(f"| {fam} | {len(rs)} | {sum(not r['warning'] for r in ok)} | {sum(bool(r['warning']) for r in ok)} | "
          f"{len(rs) - len(ok)} | {low} of {len(ok)} |")

print("\n### Messages\n")
clean = lambda s: re.sub(r"-?\d[\d.e+-]*", "#", s)[:150]
for (tool, kind, msg), c in sorted(Counter((r["tool"], k, clean(r[k])) for r in results + default
                                           for k in ("error", "warning", "hidden") if r[k]).items()):
    print(f"{c:4d} {tool} {kind}: {msg}")

if reference:
    print("\n### univariateML against the reference\n")
    with open(f"{outdir}/univariateML-check.csv", "w", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow("case family stratum mle_exists limit estimate deficiency max_relative_error warning message".split())
        for r in reference:
            w.writerow([r["case"], r["family"], r["stratum"], "yes" if r["exists"] else "no", r["limit"],
                        " ".join(sig(v) for v in r["par"]), sig(r["def"], 3),
                        "" if r["dist"] is None else f"{r['dist']:.1e}", r["warning"][:120], r["error"][:160]])
    for (fam, st, ex, res), c in Counter(
            (r["family"], r["stratum"], r["exists"], ("estimate, relative error <= 1e-8" if r["dist"] is not None and
              r["dist"] <= 1e-8 else "estimate, other") + (", warned" if r["warning"] else "") if not r["error"] else clean(r["error"])[:110])
            for r in reference).items():
        print(c, fam, "|", st, "| MLE" if ex else "| no MLE", "|", res)
