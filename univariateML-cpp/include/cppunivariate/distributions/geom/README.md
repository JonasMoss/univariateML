---
id: geom
inference_numeric:
  - regime: interior
    available: true
    condition: "0 < prob < 1; prob free"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
  - regime: boundary or limit
    available: false
    condition: "prob = 0 or prob = 1"
    reason: "probability is on a boundary; the count distribution is improper or degenerate"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
regularity:
  - regime: boundary of the parameter space
    when: "free(prob) && prob == 1"
    reason: "the estimate lies on the edge of the parameter space, where its limit is not normal"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Geometric
support: {type: integer, lower: 0, upper: inf, closed: [true, false]}
params:
- name: prob
  symbol: 'p'
  role: probability
  domain: (0, 1]
  simulate: 0.5
  kind: regular
r:
  density: core_dgeom
  sampler: stats::rgeom
  control:
    prob: "Optional held prob; NULL estimates it."
log_density: "log(prob) + x*log(1 - prob)"
references:
- Johnson, N. L., Kemp, A. W. and Kotz, S. (2005). Univariate Discrete Distributions, third edition. Wiley. doi:10.1002/0471715816.
examples: |
  set.seed(1)
  x <- rml(200, mlgeom())
  mlgeom(x)

group: Poisson, binomial and negative binomial
construction:
- base
relations:
  special_case_of:
  - family: nbinom
    at:
      size: 1
      prob: prob
  - family: cmp
    at:
      lambda: 1-prob
      nu: 0
  - family: dgamma
    at:
      shape: 1
      rate: -log(1-prob)
    when: prob < 1
  - family: dweibull
    at:
      shape1: 1-prob
      shape2: 1
    when: prob < 1
  - family: geom
    at:
      prob: prob
      p0: prob
    configuration:
      kernel: zmgeom
      zero: modified
    coefficient_map:
      prob: prob
      p0: prob
  - family: nbinom
    at:
      size: 1
      prob: prob
      p0: p0
    source_configuration:
      kernel: zmgeom
      zero: modified
      coefficient_map:
        prob: prob
        p0: p0
    configuration:
      kernel: zmnbinom
      zero: modified
    coefficient_map:
      size: 1
      prob: prob
      p0: p0
  - family: nbinom
    at:
      size: 1
      prob: prob
    source_configuration:
      kernel: ztgeom
      zero: truncated
      coefficient_map:
        prob: prob
    configuration:
      kernel: ztnbinom
      zero: truncated
    coefficient_map:
      size: 1
      prob: prob
  - family: geom
    at:
      prob: prob
      p0: 0
    source_configuration:
      kernel: ztgeom
      zero: truncated
      coefficient_map:
        prob: prob
    configuration:
      kernel: zmgeom
      zero: modified
    coefficient_map:
      prob: prob
      p0: 0
  truncation_of:
  - family: dlaplace
    at:
      location: 0
      scale: 1-prob
    when: prob < 1
  - family: dlaplace
    at:
      location: 1
      scale: 1-prob
    when: prob < 1
    source_configuration:
      kernel: ztgeom
      zero: truncated
      coefficient_map:
        prob: prob
  modification_of:
  - family: geom
    at:
      prob: prob
    type: zero-modified
    mass: p0
    source_configuration:
      kernel: zmgeom
      zero: modified
      coefficient_map:
        prob: prob
        p0: p0
  - family: geom
    at:
      prob: prob
    type: zero-truncated
    source_configuration:
      kernel: ztgeom
      zero: truncated
      coefficient_map:
        prob: prob
  transform_of:
  - family: geom
    at:
      prob: prob
    transform: shift
    shift: 1
    source_configuration:
      kernel: ztgeom
      zero: truncated
      coefficient_map:
        prob: prob
fit:
  method: closed-form
  certified: 'yes'
  note: 'geom/README.md, Details; geom/mle.hpp (public fitter and held overloads); geom/test.cpp: Closed-form maximum
    for every supported free/held subset; degenerate or incompatible samples stop as documented.'
areas:
- counts and ecology
classification: classical
classification_reason: A standard model for failures before the first success in repeated independent trials.
summary: Geometric provides a model for failures before the first success in repeated independent trials.
aliases:
- "Furry"
key_references:
- 1
existence:
  uniqueness: proved
  statement: >-
    For every nonempty sample of nonnegative integer counts, the free-probability
    MLE exists and is unique. All-zero data give $\hat p=1$.
    A held probability $0<p<1$ gives positive likelihood for every such sample.
    Holding $p=1$ is compatible only with all-zero data.
  reason: >-
    For sample size $m$ and sum $S$, the log likelihood is
    $m\log p+S\log(1-p)$. If $S>0$, strict concavity gives the unique
    maximum $\hat p=m/(m+S)$. If $S=0$, the likelihood increases strictly
    up to the included endpoint $p=1$.

modifiers:
  zero:
    truncated:
      status: implemented
      regularity: []
      certified: 'yes'
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
    modified:
      status: implemented
      regularity:
        - regime: zero probability at zero or one
          when: "p0 == 1 || (free(p0) && p0 == 0)"
          reason: "the zero probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
      certified: 'yes'
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
    inflated:
      status: implemented
      regularity:
        - regime: inflation at zero or one
          when: "pi == 1 || (free(pi) && pi == 0)"
          reason: "the inflation probability lies on the edge of its range"
          source: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
      certified: 'yes'
      note: The inflated negative-binomial delegate holds size at one, which excludes its free-size Poisson faces.
  truncate:
    status: implemented
    certified: 'yes'
    domain_bounded: parent parameter domain
    note: Concave conditional exponential family.
    limits:
    - when: prob tends to zero on a finite retained window
      detect: sample mean is at or above the limiting conditional mean
      name: uniform on the retained integer window
      status: UpperLimit
      detect_firmness: proved
    - when: all observations equal the lowest retained integer above zero, outside the declared positive-truncation
        extension
      detect: sample is constant at the retained lower bound
      name: point mass at the lowest retained integer
      status: LowerLimit
      detect_firmness: proved
---

The geometric distribution models the number of failures before the first success in independent Bernoulli trials.

## Details

The success probability $p$ controls how quickly the first success occurs.
The count starts at zero. The estimate is $\hat p=1/(1+\bar x)$.
All-zero data give the included boundary estimate $\hat p=1$, a point mass at zero.

Holding the probability evaluates the likelihood at that value. Every held
$0<p<1$ is compatible with every nonnegative integer sample. Holding $p=1$
requires every observation to be zero. Values outside the parameter domain
or incompatible with the counts are rejected.

## R notes

The count of failures starting at zero follows the convention of `stats::dgeom`.

## Decision history

### Diagnostic status contract (2026-10-31)

Empty or invalid input carries a non-success status. Degenerate samples depend
on which coefficients are free; delegate failures survive transformations.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp` for the validation scope.

On a finite integer window `[a,b]`, the geometric conditional law approaches the discrete uniform law as prob tends to zero. Its conditional mean increases to `(a+b)/2`, so a sample mean at least this value selects that uniform supremum. Constant observations at the lower window endpoint select a point-mass supremum as prob tends to one, unless the parent endpoint already attains it. A finite numerical bracket endpoint alone proves neither statement.

For the geometric hurdle, all-zero data have likelihood p0^n independently of prob. Thus a free prob is unidentified, whereas with prob held the free p0 has its unique maximum at one.

The [exact binary64 experiment](../../../../../dev/validation/rounding/exact.md)
checks rounding of the free coefficients for each nonempty free subset.

The [native binary64 pilot](../../../../../dev/validation/rounding/native/exact64.md)
records supported holds and exact integer rounding checks for this family.

The [executable Lean model](../../../../../dev/lean/UnivariateML/Family/CountFit.lean)
covers the geometric success probability from exact integer counts. See the
[rounding proof scope and native replay](../../../../../dev/validation/rounding/native/exact64.md#ten-additional-configurations)
for domain flags, arithmetic assumptions and test cases.
