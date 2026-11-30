"""Independent double optimization and high-precision boundary spot checks."""
import argparse
import json
import math
from pathlib import Path
import warnings

import mpmath as mp
import numpy as np
from scipy.optimize import minimize, minimize_scalar
from scipy.special import kve

HERE = Path(__file__).resolve().parent
LOG2PI = math.log(2 * math.pi)


def logdensity(x, center, logscale, a, b):
    """Moment chart. b=0 gives the IG or normal, including exact support."""
    r = (x - center) * np.exp(-logscale)
    p = 1 + a * r
    if b == 0:
        if np.any(p <= 0):
            return np.full_like(x, -np.inf)
        return -logscale - LOG2PI / 2 - 1.5 * np.log(p) - r**2 / (2 * p)
    s = a*a + b
    d = np.hypot(p, np.sqrt(b)*r)
    z = d / b
    k = np.empty_like(z)
    large = z > 1e5
    inverse = 1 / z[large]
    k[large] = np.log1p(inverse*(3/8 - 15/128*inverse + 315/3072*inverse**2))
    k[~large] = np.log(kve(1, z[~large])) + (LOG2PI - 2*math.log(math.pi) + np.log(z[~large])) / 2
    e = np.empty_like(p)
    stable = p >= 0
    e[stable] = r[stable]**2 / (d[stable] + p[stable])
    e[~stable] = (d[~stable] - p[~stable]) / b
    return -logscale - LOG2PI/2 - 1.5*np.log(d) - e + k


def ig_profile(x):
    """Threshold distance search in each orientation. Values are feasible."""
    values = []
    for sign in (-1, 1):
        z = sign*x
        d = z-z.min()
        def at(log_gap, full=False):
            y = d + np.exp(log_gap)
            mean = y.mean()
            h = 1 / np.mean((y-mean)**2 / y) * mean**2
            a = sign*np.sqrt(mean/h)
            scale = np.sqrt(mean**3/h)
            val = np.mean(0.5*(np.log(h)-LOG2PI)-1.5*np.log(y)
                          -h*(y-mean)**2/(2*y*mean**2))
            return (val, [sign*z.mean(), np.log(scale), a, 0.]) if full else val
        grid = np.linspace(-22., 15., 65)
        grid_values = [at(gap) for gap in grid]
        values.extend(at(gap, True) for gap in (grid[0], grid[-1]))
        for i in range(1, len(grid)-1):
            if grid_values[i] >= max(grid_values[i-1], grid_values[i+1]):
                opt = minimize_scalar(lambda gap: -at(gap), bounds=(grid[i-1], grid[i+1]),
                                      method="bounded", options={"xatol": 1e-9})
                values.append(at(opt.x, True))
    return max(values)


def best(x):
    x = (x - x.mean()) / x.std()
    side, side_par = ig_profile(x)
    normal = -0.5*(1 + LOG2PI)
    skew = np.mean(x**3)
    kurt = np.mean(x**4)
    def obj(p):
        value = -np.mean(logdensity(x, *p))
        return value if np.isfinite(value) else 1e50
    starts = [[0, 0, skew/3, max(.0001, (kurt-3)/3 - 5*(skew/3)**2)],
              [0, 0, 0, .1], [0, 0, 0, 1], [0, 0, -.35, .3], [0, 0, .35, .3],
              [0, 0, 0, 3], side_par]
    results = [minimize(obj, p, method="L-BFGS-B",
                        bounds=[(-12, 12), (-5, 6), (-8, 8), (0, 60)],
                        options={"ftol": 2e-14, "gtol": 1e-8, "maxiter": 450})
               for p in starts]
    success = [r for r in results if r.success and np.isfinite(r.fun) and r.fun < 10
               and np.max(np.abs(r.jac[:3])) < 3e-5
               and (r.jac[3] >= -3e-5 if r.x[3] <= 1e-8 else abs(r.jac[3]) < 3e-5)]
    interior = [r for r in success if r.x[3] > 1e-7 and
                -r.fun > max(side, normal) + 1e-9 and r.x[3] < 59.99]
    # The side label requires a resolved inward derivative and a compatible
    # successful optimization. Neither it nor interior establishes globality.
    collar = None
    if abs(side_par[2]) > 1e-6:
        step = 1e-8
        collar = (np.mean(logdensity(x, *side_par[:3], step)) - side) / step
    interior_fit = max(interior, key=lambda r: -r.fun, default=None)
    if interior_fit is not None:
        label = "interior"
    elif (side > normal + 1e-9 and collar is not None and collar < -1e-5
          and any(r.x[3] <= 1e-7 and abs(-r.fun-side) < 1e-8 for r in success)
          and all(-r.fun < side + 1e-8 for r in results)):
        label = "shifted_ig"
    else:
        label = "unresolved"
    return dict(label=label, skew=float(skew), excess=float(kurt-3),
                side_gain=float(side-normal), inward=collar,
                best_gain=float(max(-r.fun for r in results)-normal),
                par=None if interior_fit is None else interior_fit.x.tolist(),
                side_par=np.asarray(side_par).tolist())


def boundary():
    mp.mp.dps = 65
    def lp(x, alpha, beta, delta, mu):
        q = mp.sqrt(delta**2+(x-mu)**2)
        return (mp.log(alpha*delta/(mp.pi*q)) + mp.log(mp.besselk(1, alpha*q))
                +delta*mp.sqrt((alpha-beta)*(alpha+beta))+beta*(x-mu))
    values = {}
    for m, sample in [(1, [0, 1, 2, 3]), (1, [0, 1, 2]), (2, [0, 0, 1, 2, 3])]:
        vals = []
        for h in [mp.mpf("0.001"), mp.mpf("0.00001")]:
            alpha = h**-3
            delta = h*h
            ll = sum(lp(x, alpha, alpha-h, delta, -h/3) for x in sample)
            vals.append(float(ll-(len(sample)-3*m)/2*mp.log(h)))
        assert abs(vals[0]-vals[1]) < .015
        values[str(sample)] = vals
    def g_peak(a):
        def f(z):
            q = math.hypot(1,z)
            return a*a*kve(1,a*q)*math.exp(-a/(q+z))/(math.pi*q)
        return -minimize_scalar(lambda z: -f(z), bounds=(0, max(2.,a)), method="bounded").fun
    peak = [(a, g_peak(a)) for a in [.01, .1, .3, 1, 3, 10, 100]]
    values["critical_a_peak"] = peak
    values["levy_peak"] = (3 / math.e)**1.5 / math.sqrt(2*math.pi)
    for x in [mp.mpf(".4"), mp.mpf("2")]:
        a, h, t = mp.mpf("0.000001"), mp.mpf("1.3"), mp.mpf("0.7")
        beta = 1/a
        nig = lp(x, mp.sqrt(beta**2+2*beta*t), beta, mp.sqrt(h/beta), 0)
        def ig(y):
            return mp.sqrt(h/(2*mp.pi))*y**(-mp.mpf("1.5")) * mp.exp(
                mp.sqrt(2*h*t)-h/(2*y)-t*y)
        score = mp.diff(lambda y: y*ig(y), x, 2)/(2*ig(x))
        check = (nig-mp.log(ig(x)))/a
        assert abs(check-score) < mp.mpf(".0001")
        values["ig_inward_"+str(x)] = [float(check),float(score)]
    return values


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--replicates", type=int, default=160)
    parser.add_argument("--output", type=Path, default=HERE / "results.json")
    args = parser.parse_args()
    rng = np.random.default_rng(6012)
    report = {"seed": 6012, "boundary": boundary(), "simulation": {}}
    samples = [[-4,-1,-.5,-.2,0,.2,.5,1,4], [-2,-1,-.5,0,.5,1,2],
               [-1,-.9,-.2,.1,.3,.7,1.9]]
    report["examples"] = [(s, best(np.array(s))) for s in samples]
    for n in [12, 30, 100, 300, 1000]:
        rows = [best(rng.normal(size=n)) for _ in range(args.replicates)]
        labels = ["interior", "shifted_ig", "unresolved"]
        counts = {label: [sum(row["label"] == label and row["excess"] <= 0 for row in rows),
                          sum(row["label"] == label and row["excess"] > 0 for row in rows)]
                  for label in labels}
        report["simulation"][n] = dict(counts_negative_positive_excess=counts,
                                       rows=rows)
        print(n, counts, flush=True)
    args.output.write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")


if __name__ == "__main__":
    with warnings.catch_warnings():
        warnings.filterwarnings("ignore", message="invalid value encountered in subtract")
        main()
