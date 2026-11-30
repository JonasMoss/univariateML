# Upstream defect report draft for scipy.stats.norminvgauss (scipy 1.18.0)

Found 2026-11-30 while validating the package's NIG d/p/q (TASK-601.1). Truth: the
50-digit mpmath table `univariateML-cpp/include/cppunivariate/distributions/nig/truth.json`.
Reproduction of the whole comparison:
[compare_external.py](../evaluations/2026-11-30-nig-dpqr-data/external/compare_external.py).
scipy's parameters are `a = alpha*delta`, `b = beta*delta`, `loc = mu`, `scale = delta`.
Not filed; filing needs Jonas's go-ahead.

## Issue 1: CDF is 0 or 1 at the centre of a near-normal law

```python
from scipy import stats
D = stats.norminvgauss(1e10, 5e9, loc=0, scale=1)   # alpha=1e10, beta=5e9, delta=1
D.logcdf(0.5773502691896257), D.logsf(0.5773502691896257)
# ACTUAL:   (-inf, -0.0)
# EXPECTED: (-0.6931450371074983, -0.6931493240169867)   # the point is essentially the median
```

**Cause (likely):** generic quadrature of the density misses a peak whose width
($\sigma \approx 1.5\times10^{-5}$ here) is tiny relative to the integration range.

## Issue 2: heavy tails lost near the Cauchy and skew-Cauchy limits

```python
stats.norminvgauss(1e-8, 2e-9).logsf(1e8)            # near Cauchy
# ACTUAL: -31.05      EXPECTED: -20.5453702176036
stats.norminvgauss(1.0, 0.9999999999999999).logsf(1e8)   # skew-Cauchy corner, x^{-3/2} tail
# ACTUAL: -21.31      EXPECTED: -9.43631847483357
```

The densities are right (`logpdf` matches to 1e-16); the integrated tails are not.

## Issue 3: logcdf raises at extreme scale

```python
stats.norminvgauss(1.0, 0.0, loc=0, scale=1e300).logcdf(0.0)
# ACTUAL:   ValueError: The function value at x=-10.0 is NaN; solver cannot continue.
# EXPECTED: -0.6931471805599453   (symmetric law, median 0)
```

`_logcdf` calls `_ppf(0.5)` to choose a tail, and the root finder fails.

## Minor: ordinary tails about 5e-8 relative

`stats.norminvgauss(2, 0.5).logsf(30)` is -49.20262193 against -49.20262411.
Default quadrature tolerances; a contract like ours (1e-10) would need tighter control.

## Suggested fix direction

Integrate in the chart $h=\operatorname{asinh}((x-\mu)/\delta)$ split at the density's
saddle, integrate the smaller tail directly, and use the large-$E$ expansion of
Temme (arXiv:2509.05664) in deep tails; our `dpqr.hpp` documents a working version.
