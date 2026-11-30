# Upstream defect report draft for fBasics pnig/qnig (fBasics 4052.98)

Found 2026-11-30 while validating the package's NIG d/p/q (TASK-601.1). Truth: the
50-digit mpmath table `univariateML-cpp/include/cppunivariate/distributions/nig/truth.json`.
Reproduction: [compare_fbasics.R](../evaluations/2026-11-30-nig-dpqr-data/external/compare_fbasics.R).
`dnig` is accurate on ordinary parameters; `pnig` integrates it with `integrate()` from
`-Inf`. Not filed; filing needs Jonas's go-ahead.

## Issue 1: pnig is not monotone; far upper arguments return a CDF near zero

```r
fBasics::pnig(30,  alpha = 2, beta = 0.5, delta = 1, mu = 0)   # 0.99999999999932432
fBasics::pnig(130, alpha = 2, beta = 0.5, delta = 1, mu = 0)   # 7.2147986940883825e-35
# EXPECTED at 130: 1 - 2.9e-88 (upper log tail -201.35652957275983)
```

`integrate(dnig, -Inf, 130)` misses the mass near the centre and returns essentially
the left tail.

## Issue 2: no accurate upper tail

There is no `lower.tail`/`log.p`; `1 - pnig` is the only route, so the upper tail is lost
beyond about $10^{-16}$, and already at `x = 30` the value is wrong:
`log1p(-pnig(30, 2, 0.5, 1, 0))` is -28.02, truth -49.20262411239175.

## Issue 3: wrong at near-normal and near-Cauchy parameters

```r
fBasics::pnig(0.5773502691896257, 1e10, 5e9, 1, 0)        # 0, EXPECTED 0.5000 (log -0.6931450)
fBasics::pnig(1e8, 1, 0.9999999999999999, 1, 0)            # 1 - 5.57e-10, EXPECTED upper tail 7.98e-5
fBasics::pnig(1e8, 1e-8, 2e-9, 1, 0)                       # 1 - 3.27e-14, EXPECTED upper tail 1.19e-9
fBasics::pnig(0, 1e300, 0, 1e300, 0)                       # error: non-finite function value
```

## Suggested fix direction

As for scipy: integrate from the saddle outwards in the $\operatorname{asinh}$ chart,
offer `lower.tail` and `log.p` with the smaller tail computed directly, and switch to
Temme's expansion in deep tails.
