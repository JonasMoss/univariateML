---
id: lgser
inference_numeric:
  - regime: interior
    available: true
    condition: "0 < theta < 1; theta free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
  - regime: boundary or limit
    available: false
    condition: "one or more coefficients at an excluded boundary or nonfinite limit"
    reason: "this scope requires the stated finite interior parameters; boundary behavior is separate"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Logarithmic series
support: {type: integer, lower: 1, upper: inf, closed: [true, false]}
params:
- name: theta
  symbol: '\theta'
  role: rate
  domain: (0, 1)
  simulate: 0.5
  kind: regular
r:
  density: dlgser
  sampler: rlgser
  control:
    theta: "Optional held theta; NULL estimates it."
log_density: "x*log(theta) - log(x) - log(-log(1 - theta))"
references:
- Fisher, R. A., Corbet, A. S., and Williams, C. B. (1943). The relation between the number of species and the number
  of individuals in a random sample of an animal population. The Journal of Animal Ecology, 12(1), 42-58.
- Johnson, N. L., Kemp, A. W. and Kotz, S. (2005). Univariate Discrete Distributions, third edition. Wiley. doi:10.1002/0471715816.
examples: |
  x <- corbet
  mllgser(x)

group: discrete heavy-tailed
construction:
- base
relations:
  special_case_of:
  - family: lgser
    at:
      p0: 0
      theta: theta
    configuration:
      kernel: zmlogarithmic
      zero: modified
    coefficient_map:
      prob: theta
      p0: 0
  - family: nbinom
    at:
      size: 0
      prob: 1-theta
    configuration:
      kernel: ztnbinom
      zero: truncated
    coefficient_map:
      size: 0
      prob: 1-theta
  - family: nbinom
    at:
      size: 0
      prob: 1-prob
      p0: p0
    source_configuration:
      kernel: zmlogarithmic
      zero: modified
      coefficient_map:
        theta: prob
        p0: p0
    configuration:
      kernel: zmnbinom
      zero: modified
    coefficient_map:
      size: 0
      prob: 1-prob
      p0: p0
  modification_of:
  - family: lgser
    at:
      theta: prob
    type: zero-modified
    mass: p0
    source_configuration:
      kernel: zmlogarithmic
      zero: modified
      coefficient_map:
        theta: prob
        p0: p0
fit:
  method: scalar-solve
  certified: 'yes'
  note: 'lgser/README.md, Details; lgser/mle.hpp (public fitter and held overloads); lgser/test.cpp: Strictly monotone
    one-parameter exponential-family or log-shape score gives a bracketed unique root or the documented boundary;
    finite Zipf endpoint and modified zero mass profile exactly.'
areas:
- rank-frequency
existence:
  uniqueness: proved
  statement: >-
    With $\theta$ free, a unique finite MLE exists exactly when $\bar x>1$.
    An all-one sample has an unattained supremum as $\theta\to0$.
    Holding $0<\theta<1$ specifies the law and requires no optimization.
  reason: >-
    In the natural parameter $\eta=\log\theta<0$, the second derivative
    of the log likelihood is minus the sample size times the positive variance.
    The model mean increases continuously from one to infinity, so mean
    matching has exactly one solution when the empirical mean exceeds one.
classification: specialist
classification_reason: Used to model species abundance and other highly skewed positive frequencies.
summary: Logarithmic series provides a model for species abundance and other highly skewed positive frequencies.
aliases:
- "logarithmic"
- "log-series"
key_references:
- 2
modifiers:
  zero_exception: true
  zero:
    modified:
      status: implemented
      certified: "yes"
      note: "Logarithmic positive law with theta = prob; attained theta = 0 hurdle extension."
      regularity:
        - regime: zero probability at zero or one
          when: "p0 == 1 || (free(p0) && p0 == 0)"
          reason: "the zero probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
        - regime: zero shape
          when: "free(theta) && theta == 0"
          reason: "the estimate lies on the edge of the parameter space, where its limit is not normal"
          source: "dev/research/evaluations/2026-12-16-zero-hurdles.md#logarithmic-series-with-free-shape"

---


The logarithmic series distribution models positive counts, with a history of use in species-abundance data. Increasing $\theta$ increases the mean and the relative weight of large counts.

## Details

The fit matches the model mean to the empirical mean. Writing
$u=-\log(1-\theta)>0$, its equation is $\operatorname{expm1}(u)/u=\bar x$.
The left side is strictly increasing from one to infinity. A bracketed
scalar solve therefore gives the unique maximum whenever $\bar x>1$.
When every observation is one, the likelihood increases toward the point
mass at one as $\theta\to0$. Fitting, including held fits, excludes this
boundary. A frozen model may specify $\theta=0$ to evaluate or sample the
point-mass limit.
Holding $\theta$ evaluates the specified law, including on all-one samples.

## R notes

Supplying `theta` evaluates the likelihood at that value. Held values outside
`(0, 1)` or incompatible with the positive integer observations stop.
An all-one sample with `theta` free stops with a non-existence error.

## Decision history

### Stable scalar solve

A Lambert-W expression lost precision near the all-one boundary and could
return values outside the parameter domain. The current solver brackets
and bisects the equation for $u$ on a logarithmic scale, using a series
for $(\operatorname{expm1}(u)-u)/u$ near zero.

### Diagnostic status contract (2026-10-31)

Empty or invalid input carries a non-success status. Degenerate samples depend
on which coefficients are free; delegate failures survive transformations.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp` for the validation scope.

The zero-modified model includes `theta = 0` and uses `p0` for the total
zero probability. If every positive count is one, the unique free shape
estimate is zero. Larger positive counts give the interior mean equation.
All-zero data leave a free shape unidentified. See the
[full maximizing sets](../../../../../dev/research/evaluations/2026-12-16-zero-hurdles.md#logarithmic-series-with-free-shape).

## d/p/q/r

The smaller tail is evaluated directly on the natural scale. A compensated finite prefix gives the lower tail for cuts below 199 where it is at most one half, even when theta is the largest binary64 value below one. For theta at most 0.95 the upper tail is $\theta^k$ times a compensated series closed by its geometric bound. For theta above 0.95, cuts below 199 add the intervening masses to the tail at 200. That tail and those of larger cuts come from the following expansion. Integrating the partial-fraction expansion of coth gives a Stieltjes expansion of the survival in terms of $e^xE_1(x)$, $x=-k\log\theta$. The first omitted Bernoulli term bounds the error for every positive x; the scaled exponential integral uses its own signed next-term bound when x is large. The implementation keeps terms through $B_6$ and requires the $B_8$ bound below $10^{-12}$ of the sum; otherwise the evaluator returns NaN. Logarithms are used only when the tail or $\theta^k$ leaves the normal range. Quantiles invert these bounded tails. The zero-modified law and the size-zero zero-truncated negative binomial use the same tails; the latter supplies $1-\theta$ itself, which stays exact when $\theta$ rounds to one.

The sampler subtracts masses from one uniform until it is used up. A draw beyond $10^6$ comes from inverting the distribution function at the same uniform instead. For $\theta>0.99999$ that is decided beforehand unless the uniform is within $10^{-9}$ of the cut.

When the fitted theta is near one, rounding it can materially change `-log(1-theta)` relative to the solved auxiliary coordinate. The likelihood refers to the rounded theta, including its normalizer; [high-precision evidence](../../../../../dev/research/evaluations/2026-11-14-core5b-d-data/reference.json) covers counts near the integer representation limit.

The logarithmic mean map has relative condition number asymptotic to `1/(1-theta)`. Near one, a rounded theta can fail a mean-residual replay even when the primary parameter fit is accurate.

The [binary64 verification experiment](../../../../../dev/validation/rounding/scores.md)
checks the free coefficient using exact integer counts and interval score signs.
The [native rounding pilot](../../../../../dev/validation/rounding/native/lgser64.md)
replays integer counts and logarithm enclosures in Lean, including cases
where an interior optimum rounds to one.
