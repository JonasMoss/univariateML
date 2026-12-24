---
id: weibull
inference_numeric:
  - regime: interior
    available: true
    condition: "finite shape > 0 and scale > 0; either or both free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
  - regime: boundary or limit
    available: false
    condition: "one or more coefficients at an excluded boundary or nonfinite limit"
    reason: "this scope requires the stated finite interior parameters; boundary behavior is separate"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Weibull
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape
  symbol: 'k'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: '\lambda'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
r:
  density: core_dweibull
  sampler: stats::rweibull
  control:
    shape: Optional held shape; NULL estimates it.
    scale: Optional held scale; NULL estimates it.
    tol: "Requested relative coefficient accuracy (default 1e-10), propagated through the Gumbel scale and location brackets."
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations."
log_density: log(shape) - log(scale) + (shape - 1)*log(x/scale) - (x/scale)**shape
references:
- Johnson, N. L., Kotz, S. and Balakrishnan, N. (1994) Continuous Univariate Distributions, Volume 1, Chapter 21.
  Wiley, New York.
limits:
- kind: nonexistence
  firmness: proved
  name: unbounded likelihood
  when: '$\lambda$ equals the common observation and $k$ tends to infinity'
  detect: 'both coefficients are free and all observations are equal'
  status: Unbounded
  message: unbounded
  detect_firmness: proved
  proof: ["UnivariateML.Weibull.constant_unbounded"]
  detect_proof: ["UnivariateML.Weibull.constant_unbounded"]
- name: unbounded likelihood
  firmness: proved
  fixed: [scale]
  when: '$k$ tends to infinity with scale $\lambda$ held at the common observation value'
  detect: '$k$ is free and every observation equals the held scale $\lambda$'
  status: Unbounded
  message: unbounded
  detect_firmness: proved
  proof: ["UnivariateML.Weibull.heldScale_unbounded"]
  detect_proof: ["UnivariateML.Weibull.heldScale_unbounded"]
examples: |
  x <- datasets::precip
  mlweibull(x)

group: gamma and Weibull
construction:
- base
relations:
  special_case_of:
  - family: pgw
    at: {scale: scale, shape: shape, exponent: 1}
  - family: trgamma
    at:
      shape1: 1
      shape2: shape
      scale: scale
  transform_of:
  - family: exp
    at:
      rate: 1/scale**shape
    transform: power
    power: shape
  - family: gev
    at:
      mu: -scale
      sigma: scale/shape
      xi: -1/shape
    transform: negate
fit:
  method: delegation
  certified: 'yes'
  note: 'weibull/README.md, Details; weibull/mle.hpp (public fitter and held overloads); weibull/test.cpp: Gumbel
    location is profiled exactly and its scale equation has a unique root; held location has a strictly concave
    inverse-scale likelihood. Log/reciprocal transformations preserve this structure.'
areas:
- reliability and survival
- waiting times and queues
classification: classical
classification_reason: A standard model for reliability lifetimes with a power-shaped hazard.
summary: Weibull provides a model for reliability lifetimes with a power-shaped hazard.
aliases:
- "Rosin–Rammler"
key_references:
- 1
existence:
  uniqueness: proved
  statement: >-
    With both coefficients free, a unique finite MLE exists for every
    nonconstant positive sample. Constant data have unbounded likelihood.
    Holding shape gives a unique finite scale estimate even for constant data.
    Holding scale gives a unique finite shape estimate unless every observation
    equals that scale, when the likelihood is unbounded. Holding both leaves
    only likelihood evaluation.
  reason: >-
    Write $z_i=\log x_i$. After profiling scale, the shape score per
    observation is $1/k+\bar z-\sum_i z_i e^{kz_i}/\sum_i e^{kz_i}$.
    Its derivative is $-1/k^2$ minus a weighted variance. For nonconstant
    data it decreases from $+\infty$ to $\bar z-\max_i z_i<0$.
    With scale held, put $r_i=\log(x_i/\lambda)$. The score
    $n/k+\sum_i r_i(1-e^{kr_i})$ has derivative
    $-n/k^2-\sum_i r_i^2e^{kr_i}<0$ and crosses zero unless every $r_i=0$.
    With shape held, $\hat\lambda=(n^{-1}\sum_i x_i^k)^{1/k}$.
modifiers:
  censor:
    right: {status: certified, note: "censored.hpp; all hold sets"}

---

The Weibull distribution models lifetimes and reliability data. Its scale $\lambda$ sets the time unit. Its shape $k$ gives a decreasing hazard when $k<1$, a constant hazard when $k=1$, and an increasing hazard when $k>1$.

## d/p/q/r

### Probability evaluation at large shape

The power coordinate uses `shape * log1p((x-scale)/scale)` when the two positive inputs differ by at most a factor of two. Sterbenz subtraction preserves the exact binary64 displacement before multiplication by the shape; subtracting their logarithms loses that displacement at large shapes. The log density is grouped as `log(shape)-log(x)+log(h)-h`, so a shape near zero does not require cancellation between the scale term and `(shape-1)*log(x/scale)`.

Near unit hazard, small shape amplifies loss in log(-log(1-p)) or log(-log(p)). The inverse centers the original probability at 1-exp(-1), exp(-1), or log(1-exp(-1)), retaining each constant’s low part before applying log1p/expm1. The usual rounded complementary log tail can otherwise produce a relative quantile error of about 0.4 at shape 1e-16.

## Details

The [positive-family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-positive.md) gives the boundary arguments and their held-parameter conditions.

The joint fit transforms the observations to $-\log x$ and fits a Gumbel distribution. This reduces the problem to a unique scalar root after profiling location. Constant data instead allow the shape to grow without bound while scale remains at their common value, so no finite MLE exists.

Holding shape gives an explicit scale estimate, $\lambda^k=\overline{x^k}$. Holding scale leaves a strictly decreasing shape score, solved by bracketing. This fit is finite unless all observations equal the held scale. Holding both evaluates the likelihood. A log likelihood beyond binary64 at the returned or held coefficients (data near $2^{500}$ with shape near 3 give $-1.8\times10^{438}$) stops with `NumericalFailure`.

The free fit applies the Gumbel scale bracket to centered log ratios. Normal data ratios are formed before taking logs so extreme common scales preserve the transformed dispersion. The fit uses `tol` for coefficient accuracy and has no starting-shape control.

## Decision history

2026-10-31 (diagnostic contract): Empty or invalid input carries a non-success status. Degeneracy depends on the held coefficients, and failures from the Gumbel fit survive transformation. See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md) and the TASK-132 cases in `test.cpp` for the validation scope.

The Gumbel delegate bounds sigma relatively and mu absolutely before applying shape=1/sigma and scale=exp(-mu+s). Thus the transformed scale error is controlled in log scale as well as the reciprocal shape error.

Scale recovery multiplies the data anchor by the fitted log-ratio factor when representable. Reconstruction is checked before accepting a subnormal scale.

With scale held, the shape score uses relative logarithms computed before subtracting large common log scales. Its positive term and negative exponential terms are accumulated with compensation; strict monotonicity gives the final log-shape enclosure. With shape held, the power-mean scale is checked against its ideal log coordinate after reconstruction. A rounded subnormal scale can fail this check even though the mathematical conditional maximum is finite. For a held shape below about $4\times10^{-308}$ in a build without long double, the products $k\log x_i$ are subnormal and keep only absolute accuracy, so $k$ is divided out of $\log\lambda=\log(\overline{x^k})/k$ analytically; at the smallest subnormal shape, $(0.5,1,2,4)$ has scale $\sqrt2$.

For right censoring with scale fixed at s and no exact events, the shape score is `-sum(log(x/s) * (x/s)^k)` over positive censoring times. It is strictly decreasing unless every positive time equals s. A finite shape maximum exists when `sum(log(x/s)) < 0` and some time exceeds s; otherwise the supremum is at a shape boundary, except that equal times at s leave shape unidentified. Right censoring at a nonpositive bound contributes one for every proper Weibull law. The sample `(s/4, 2s)` has the exact shape maximum `k = 1/3`, used as an analytic regression check.

When every positive right-censoring time is strictly below a held scale, shape tending to infinity gives a point mass at that scale with log likelihood zero. A censoring time equal to the scale instead retains survival `exp(-1)` along that sequence; the limiting point mass has zero survival at its atom, so this boundary is reported as unattained without a point-law payload. Nearly cancelling first log moments use an exact binary-product comparison for two nonunit ratios. More general unresolved signs carry a conditioning failure if no interior search can start, or an uncertified checked estimate if it can; score sensitivity also controls the certificate.

The [conditional rounding experiment](../../../../../dev/validation/rounding/held.md)
checks binary64 rounding when only one coefficient is free.

For positive nonconstant uncensored data the [Lean checker](../../../../../dev/lean/UnivariateML/Family/WeibullCheck.lean)
verifies both proposed binary64 words against the same global maximizer.
The [replay](../../../../../dev/validation/rounding/profiles.md#lean-weibull-replay)
uses rational witnesses and tests the native pilot on four samples.

The [portable replay](../../../../../dev/validation/rounding/certificates/README.md)
checks the C++ rational witness against the original sample. Acceptance certifies both joint coefficients without a midpoint exclusion assumption.
The held variants check scale or shape at both public rounding cuts.
A [paired trial](../../../../../dev/validation/rounding/certificates/improvements.md)
checks centered exponentials for the joint fit on a second sample set.

The [joint audit](../../../../../dev/validation/rounding/certificates/joint-audit.md)
compares the native range extension with Arb and tracks Lean acceptance separately.
The [rescaling follow-up](../../../../../dev/validation/rounding/certificates/rescaling.md)
reduces logarithms at the observations and both public scale cuts.

The [conditional Lean proofs](../../../../../dev/lean/UnivariateML/Family/WeibullHeld.lean)
cover both single-free fits.
The [held replay](../../../../../dev/validation/rounding/held.md#lean-held-replay)
checks the free word at its public rounding cuts.
