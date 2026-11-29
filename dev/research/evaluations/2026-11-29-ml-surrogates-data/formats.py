"""Rounding cells of binary float formats and what they mean for the resolution likelihood."""
import numpy as np
from scipy.stats import norm

# name, exponent bits, mantissa bits, bias, reserved top exponent (IEEE inf/NaN), OCP E4M3 NaN-only
FMTS = [("FP4 E2M1", 2, 1, 1, False, False),
        ("FP6 E3M2", 3, 2, 3, False, False),
        ("FP8 E5M2", 5, 2, 15, True, False),
        ("FP8 E4M3", 4, 3, 7, False, True),
        ("BF16",     8, 7, 127, True, False),
        ("FP16",     5, 10, 15, True, False),
        ("FP32",     8, 23, 127, True, False),
        ("FP64",    11, 52, 1023, True, False)]

def positive_values(E, M, bias, ieee, e4m3):
    if E + M > 16:        # too many to enumerate; return None, use analytic numbers
        return None
    vals = []
    for e in range(2**E):
        if ieee and e == 2**E - 1: continue
        for m in range(2**M):
            if e4m3 and e == 2**E - 1 and m == 2**M - 1: continue   # the NaN code
            v = (m / 2**M) * 2.0**(1 - bias) if e == 0 else (1 + m / 2**M) * 2.0**(e - bias)
            if v > 0: vals.append(v)
    return np.array(sorted(vals))

rng = np.random.default_rng(1)
x = rng.standard_normal(200)
print(f"{'format':<9} {'p':>3} {'finite values':>14} {'cell at 1':>10} {'cell/|x| range':>17} {'smallest cell':>13} {'max':>9} {'-log cell(1)':>12} {'spike gain @1':>13} {'cells hit (n=200)':>17}")
for name, E, M, bias, ieee, e4m3 in FMTS:
    p = M + 1
    emax_code = 2**E - (2 if ieee else 1)
    vmax = (2 - (2 if e4m3 else 1) * 2.0**-M) * 2.0**(emax_code - bias)
    vsub = 2.0**(1 - bias - M)
    nfin = 2 * ((2**E - (1 if ieee else 0)) * 2**M - (1 if e4m3 else 0) - 1) + 1
    ulp1 = 2.0**(1 - p)
    gain = -np.log(200) - 1 - np.log(norm.pdf(1) * ulp1)
    pv = positive_values(E, M, bias, ieee, e4m3)
    if pv is not None:
        grid = np.concatenate([-pv[::-1], [0.0], pv])
        idx = np.clip(np.searchsorted(grid, x), 1, len(grid) - 1)
        near = np.where(np.abs(grid[idx - 1] - x) <= np.abs(grid[idx] - x), idx - 1, idx)
        hit = len(np.unique(grid[near]))
    else:
        T = {"FP32": np.float32, "FP64": np.float64}[name]
        hit = len(np.unique(x.astype(T)))
    print(f"{name:<9} {p:3d} {nfin:14.4g} {ulp1:10.3g} {f'[{2.0**-p:.2g}, {2.0**(1-p):.2g}]':>17} {vsub:13.3g} {vmax:9.4g} {-np.log(ulp1):12.2f} {gain:13.2f} {hit:17d}")

pv = positive_values(2, 1, 1, False, False)
print("\nFP4 E2M1 positive values:", pv)
mids = (np.concatenate([[0], pv[:-1]]) + pv) / 2
print("FP4 cells (round to nearest, saturating):")
print("  0 : [-0.25, 0.25]")
for v, lo, hi in zip(pv, mids, list(mids[1:]) + [np.inf]):
    print(f"  {v:g} : [{lo:g}, {hi:g})  width {hi - lo:g}")
