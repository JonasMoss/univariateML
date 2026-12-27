# Generalized error fits at fixed shape

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](ged64.hpp) · [Controls](check_ged64.py) ·
[Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/ged/README.md)

The pilot accepts finite binary64 data and a positive finite held shape
$p$. Fit the mean, the standard deviation or both. It uses FLINT Arb
enclosures. Selected results have independent Lean checks.

## Global optimum

Write $D(m)=n^{-1}\sum_i|x_i-m|^p$ and
$A=\sqrt{\Gamma(3/p)/\Gamma(1/p)}$. Up to constants the mean log
likelihood is $-\log s-D(m)(A/s)^p$ in the public standard deviation
$s$. At positive $D$, differentiation gives a unique maximizer
$s=A(pD)^{1/p}$. If $D=0$ is possible and scale is free, the
likelihood is unbounded. With fixed or profiled scale, location minimizes
$D$. The [held-scale analysis](../../../research/evaluations/2026-11-25-ged-math-report.md#held-standard-deviation)
also covers shapes below one.

* For $p>1$ the derivative increases strictly. Bisect on the observed
  range with certified signs and evaluate scale over the full resulting
  bracket. Exact reflection gives the center immediately, and $p=2$
  uses the arithmetic mean and root mean square residual directly.
* At $p=1$ retain both endpoints of the closed median interval if distinct.
* For $0<p<1$ the loss is strictly concave between adjacent observations
  and monotone on the exterior rays. Compare all distinct knots and
  discard only those above a proven upper bound on the minimum. Multiple
  survivors require exact equality or a reflection of the entire sample
  exchanging the knots. Otherwise defer.

All minimizing locations have identical loss, so one standard deviation
serves the full set. On success the result holds free coefficients only.
For multiple optima the locations vector gives all winning knots, or
the two interval endpoints if the interval flag is set. The shared
[rounding test](arb64.hpp) checks nearest-even cells. A standard deviation
rounded to zero sets the domain flag false. Overflow has a separate status.
A failed enclosure leaves the result unresolved. The pilot tries 160,
384, 1280 and 2560 bits and limits samples to 512 observations, or 64
for knot searches.

## Reproduction

From this directory with FLINT 3, GMP and Python mpmath installed, run

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_ged64.cpp -lflint -lgmp -o /tmp/check_ged64
python3 check_ged64.py /tmp/check_ged64
python3 check_ged64.py /tmp/check_ged64 --campaign
```

Optimized and UBSan builds matched 56 fixed cases and 168 seeded cases.
The latter gave 150 unique fits, ten median intervals and eight discrete
ties. Controls recompute minimizers at 256 bits and use log gamma for
scale. These are numerical regression checks. Fixed cases cover adjacent
observations, signed zero, scale underflow ties, overflow, scale collapse
and sample limits.


## Lean replay

With [Lean](../README.md) configured, build the rational proposal driver
and add `--lean` to the numerical checks.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off check_power_cut.cpp -lflint -lgmp -o /tmp/power90
python3 check_ged64.py /tmp/check_ged64 --lean /tmp/power90
python3 check_ged64.py /tmp/check_ged64 --lean /tmp/power90 --campaign
python3 check_ged64.py /tmp/check_ged64 --lean /tmp/power90 --scale-stress
python3 gamma_ratio.py /tmp/power90
```

* Shape one uses [median ranks](ged_median.py) and squared scale cuts,
  including overflow. Exact rational endpoints represent the entire
  maximizing interval. The adapter checks the interval flag.
* Shape two uses the [normal word models](ged_normal.py), including
  invalidity, collapse, overflow and nearest-even ties. The Lean
  likelihood identity includes the normalizing constant.
* For other shapes above one, [the location checker](power_cut.py)
  verifies scaled residual powers at both signed cuts or an exact
  reflection for zero. Strict signs exclude midpoint ties.
* Below one the [knot driver](ged_knots.py) compares all distinct
  observations. It covers a single winner or two winners exchanged by
  reflection. At shape ½ it also verifies scale with either a held or
  fitted location.
* For the other positive shapes [scale replay](ged_scale.py) verifies
  the shifted log gamma ratio and normalized loss. Above one the joint
  driver refines the location cell by 32 bisections and checks both
  score signs, or proves zero by symmetry. Below one it checks the
  winning knots and their common scale. The general scale path requires
  a finite positive word and strict separation from both cuts. The
  fixed shift of 128 and the bracket refinement can fail to separate
  very close cuts. Non-reflection ties remain outside the driver.

Lean accepted 43 of 56 fixed requests and all 168 seeded requests,
rejecting 291 mutations. The 13 omitted fixed requests are ten invalid
inputs and three sample-limit deferrals. The scale stress suite adds 12
accepted fits and 18 rejected mutations. It includes a reflected pair,
shapes immediately adjacent to two and units from 2⁻¹⁰⁰⁰ to 2⁹⁹⁰.
The separate [ratio tests](gamma_ratio.py) compare nine enclosures with
384-bit mpmath and reject 27 changed inputs, shifts or log bounds.

Input conversion for rational checks and execution of C++ are external.
See the [proof notes](../../../research/arb-exponential-replay.md#shifted-gamma-ratios-and-ged-scale).
