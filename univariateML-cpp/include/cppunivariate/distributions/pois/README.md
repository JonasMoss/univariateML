---
id: pois
inference_numeric:
  - regime: interior
    available: true
    condition: "finite lambda > 0; lambda free"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
  - regime: boundary or limit
    available: false
    condition: "lambda = 0 or lambda nonfinite"
    reason: "zero rate is an attained boundary and infinite rate is not an interior model"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
regularity:
  - regime: boundary of the parameter space
    when: "free(lambda) && lambda == 0"
    reason: "the estimate lies on the edge of the parameter space, where its limit is not normal"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Poisson
support: {type: integer, lower: 0, upper: inf, closed: [true, false]}
params:
- name: lambda
  symbol: '\lambda'
  role: rate
  domain: '[0, inf)'
  simulate: 1
  kind: regular
r:
  density: core_dpois
  sampler: stats::rpois
  control:
    lambda: "Optional held lambda; NULL estimates it."
log_density: "x*log(lambda) - lambda - loggamma(x + 1)"
references:
- Johnson, N. L., Kemp, A. W. and Kotz, S. (2005). Univariate Discrete Distributions, third edition. Wiley. doi:10.1002/0471715816.
examples: |
  x <- datasets::discoveries
  mlpois(x)

group: Poisson, binomial and negative binomial
construction:
- base
relations:
  special_case_of:
  - family: cmp
    at:
      lambda: lambda
      nu: 1
  - family: skellam
    at:
      mu1: lambda
      mu2: 0
  - family: pois
    at:
      lambda: lambda
      p0: 0
    source_configuration:
      kernel: ztpois
      zero: truncated
      coefficient_map:
        lambda: lambda
    configuration:
      kernel: zmpois
      zero: modified
    coefficient_map:
      lambda: lambda
      p0: 0
  transform_of:
  - family: skellam
    at:
      mu1: 0
      mu2: lambda
    transform: negate
  truncation_of:
  - family: pois
    at:
      lambda: lambda
    source_configuration:
      kernel: tpois
      truncate:
      - max(0, floor(a)+1)
      - floor(b)
      coefficient_map:
        lambda: lambda
  modification_of:
  - family: pois
    at:
      lambda: lambda
    type: zero-inflated
    mass: pi
    source_configuration:
      kernel: zip
      zero: inflated
      coefficient_map:
        lambda: lambda
        pi: pi
  - family: pois
    at:
      lambda: lambda
    type: zero-modified
    mass: p0
    source_configuration:
      kernel: zmpois
      zero: modified
      coefficient_map:
        lambda: lambda
        p0: p0
  - family: pois
    at:
      lambda: lambda
    type: zero-truncated
    source_configuration:
      kernel: ztpois
      zero: truncated
      coefficient_map:
        lambda: lambda
fit:
  method: closed-form
  certified: 'yes'
  note: 'pois/README.md, Details; pois/mle.hpp (public fitter and held overloads); pois/test.cpp: Closed-form maximum
    for every supported free/held subset; degenerate or incompatible samples stop as documented.'
areas:
- counts and ecology
classification: classical
classification_reason: A standard model for independent event counts at constant intensity.
summary: Poisson provides a model for independent event counts at constant intensity.
aliases: []
key_references:
- 1
existence:
  uniqueness: proved
  statement: >-
    For every nonempty sample of nonnegative integer counts, the free-rate
    MLE exists and is unique, including the boundary estimate $\hat\lambda=0$
    for all-zero data. A held positive rate gives positive likelihood for
    every such sample. A held zero rate is compatible only with all-zero data.
  reason: >-
    Writing $m$ for sample size and $S$ for the sum, the parameter-dependent
    log likelihood is $S\log\lambda-m\lambda$ for $\lambda>0$.
    If $S>0$, it is strictly concave and maximized at $S/m$.
    If $S=0$, it decreases strictly and is maximized at the included endpoint zero.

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
      note: Existing conditional/hurdle/mixture fitter; every hold is forwarded.
      limits:
      - model: pois
        firmness: proved
        when: The rate $\lambda$ tends to zero with inflation $\pi<1$ held.
        detect: All observations are zero, the rate is free and inflation is held below one.
        fixed:
        - pi
        status: ZeroLimit
        detect_firmness: proved
      - name: undefined zero-rate reference
        firmness: proved
        when: The rate $\lambda$ is held at zero, outside the declared domain.
        fixed:
        - lambda
        status: InvalidInput
        message: lambda positive
  truncate:
    status: implemented
    regularity: []
    certified: 'yes'
    domain_bounded: parent parameter domain
    note: Concave conditional exponential family.
    limits:
    - name: point mass at lowest support point
      firmness: proved
      when: The rate satisfies $\lambda\to0$ on a fixed nonsingleton window whose lowest retained count is positive.
      detect: The rate is free and every observation equals the strictly positive lowest count of a nonsingleton
        retained window.
      status: LowerPointMass
      fixed:
      - b
      detect_firmness: proved
    - name: point mass at highest support point
      firmness: proved
      when: The rate satisfies $\lambda\to\infty$ on a fixed nonsingleton window with a finite upper edge.
      detect: The rate is free and every observation equals the finite highest count of a nonsingleton retained
        window.
      status: UpperPointMass
      fixed:
      - a
      detect_firmness: proved
---

The Poisson distribution models counts of independent events over a fixed observation interval.

## d/p/q/r

### Centered count density

At large counts the log mass combines the Stirling remainder with the nonnegative Poisson deviance lambda-k-k*log(lambda/k). Sterbenz subtraction retains lambda-k near the mode. This avoids subtracting a factorial log from two terms of order k*log(k), whose errors can exceed the entire log-density tolerance at million-count fits.

### Distribution function

At ordinary counts Boost's incomplete gamma supplies the smaller tail. From a
count or rate of $10^6$ on, the tail comes from the contour sum described in the
[Skellam dossier](../skellam/README.md#dpqr) with one rate equal to zero. It
takes the offset from the rate in two words, so it also separates a count above
$2^{53}$ from the next integer, which is the same double.

### Truncated windows

`tpois` and `tbinom` sum masses relative to one cell of the window, so a window
far out in a tail loses nothing to a small normalizer. At distance $t$ from the
cell $x$ the log ratio is $t\log(\lambda/x)+\log\{x!\,x^t/(x+t)!\}$, plus
the matching term in $n-x$ for the binomial. Away from the mode its large terms
are all negative and do not cancel. Narrow laws and windows are summed cell by
cell. Above 8192 cells on a law at least 1000 cells wide, the sum is the
quadrature with Euler–Maclaurin ends of the
[table-law note](../../../../../dev/research/evaluations/2026-12-22-count-table-tails.md),
so the cost does not grow with the counts. The open lower end $a$ is kept as
such: above $2^{53}$ the first cell $a+1$ need not be a double.

## Details

The rate $\lambda$ describes the expected event count over that interval.
Its estimate is the sample mean. All-zero data give the included boundary
estimate $\hat\lambda=0$, a point mass at zero.

Holding the rate evaluates the likelihood at the supplied value. A positive
held rate is compatible with every nonnegative integer sample. A held zero
rate requires every observation to be zero. Values outside the parameter
domain or incompatible with the counts are rejected.

## Decision history

### Diagnostic status contract (2026-10-31)

Empty or invalid input carries a non-success status. Degenerate samples depend
on which coefficients are free; delegate failures survive transformations.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp` for the validation scope.

For positive conditioning, the normalizer is `1 - exp(-lambda)`. Its likelihood uses the stable parent Poisson mass at the returned lambda; subtracting the large factorial and power terms directly loses the finite likelihood at counts near the integer representation limit. Zero modification adds the Bernoulli hurdle contribution to this conditional likelihood.

In a Poisson hurdle, an empty positive part leaves a free lambda unidentified; holding lambda leaves the Bernoulli zero-mass problem. In the inflated law, an all-zero sample with both lambda and pi free has the continuum of maxima pi = 1, lambda > 0.

### Fixed zero inflation

For mixed samples with overall mean $a$ and positive mean $b$, hold inflation $\pi<1$. The [uniqueness criterion](../../../../../dev/research/evaluations/2026-12-16-inflated-counts.md) gives one fit for every such hold unless $b-a>4$. In that case exactly one inflation probability gives two global fits and every other one gives a unique fit.

The [exact binary64 experiment](../../../../../dev/validation/rounding/exact.md)
checks rounding of the free coefficients for each nonempty free subset.

The [native binary64 pilot](../../../../../dev/validation/rounding/native/exact64.md)
records supported holds and exact integer rounding checks for this family.

The [executable Lean model](../../../../../dev/lean/UnivariateML/Family/CountFit.lean)
covers the Poisson rate from exact integer counts. See the
[rounding proof scope and native replay](../../../../../dev/validation/rounding/native/exact64.md#ten-additional-configurations)
for domain flags, arithmetic assumptions and test cases.
