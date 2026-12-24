---
id: norm
inference_numeric:
  - regime: interior
    available: true
    condition: "finite mean and sd > 0; mean and/or sd free"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
  - regime: boundary or limit
    available: false
    condition: "sd = 0 or nonfinite coefficients"
    reason: "zero scale is outside the interior continuous model"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
regularity: []
name: Normal
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- name: mean
  symbol: '\mu'
  role: location
  domain: (-inf, inf)
  simulate: 0.0
  kind: regular
- name: sd
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1.0
  kind: regular
r:
  density: core_dnorm
  sampler: stats::rnorm
  control:
    sd: Optional held sd; NULL estimates it.
    mean: Optional held mean; NULL estimates it.
log_density: -log(sd) - log(2*pi)/2 - (x-mean)**2/(2*sd**2)
references:
  - "Johnson, N. L., Kotz, S. and Balakrishnan, N. (1994) Continuous Univariate Distributions, Volume 1, Chapter 13. Wiley, New York."
holds: []
limits:
  - name: scale collapse
    firmness: proved
    when: Scale tends to zero at the fitted or held location
    detect: sd is free and every observation equals the fitted or held location
    status: Unbounded
    message: "unbounded"
    detect_firmness: proved
    proof: ["UnivariateML.Normal.constant_unbounded", "UnivariateML.Normal.heldMean_unbounded"]
    detect_proof: ["UnivariateML.Normal.constant_unbounded", "UnivariateML.Normal.heldMean_unbounded"]
examples: |
  x <- datasets::trees$Height
  mlnorm(x)

summary: The normal distribution models symmetric continuous variation through a location and a standard deviation.
classification: classical
classification_reason: A standard model for additive measurement errors and approximately Gaussian fluctuations.
aliases:
- "Gaussian"
- "Gauss"
- "Laplace–Gauss"
- "law of error"
- "law of facility of errors"
- "Laplace's second law"
key_references:
- 1

group: normal and Student
construction:
- location-scale
relations:
  special_case_of:
  - family: sn
    at:
      xi: mean
      omega: sd
      alpha: 0
  - family: snorm
    at:
      mean: mean
      sd: sd
      xi: 1
  - family: ged
    at:
      mean: mean
      sd: sd
      nu: 2
  - family: bhatt
    at:
      mu: mean
      sigma: sd
      a: 0
  - family: norm
    at:
      mean: mean
      sd: sd
    configuration:
      kernel: tnorm
      truncate:
      - -Inf
      - Inf
    coefficient_map:
      mean: mean
      sd: sd
      a: -Inf
      b: Inf
  truncation_of:
  - family: norm
    at:
      mean: mean
      sd: sd
    source_configuration:
      kernel: tnorm
      truncate:
      - a
      - b
      coefficient_map:
        mean: mean
        sd: sd
fit:
  method: closed-form
  certified: 'yes'
  note: 'norm/README.md, Details; norm/mle.hpp (public fitter and held overloads); norm/test.cpp: Closed-form maximum
    for every supported free/held subset; degenerate or incompatible samples stop as documented.'
areas:
- measurement and errors
existence:
  uniqueness: proved
  statement: >-
    With $\mu$ and $\sigma$ free, the MLE exists if and only if the
    observations are not all equal; it is then unique, with $\hat\mu = \bar x$
    and $\hat\sigma^2 = n^{-1}\sum_i (x_i - \bar x)^2$. With $\sigma$ held,
    $\hat\mu = \bar x$ always. With $\mu$ held, the MLE exists unless every
    observation equals $\mu$.
  reason: >-
    The normal family is a regular exponential family with sufficient
    statistic $(x, x^2)$ and natural parameter
    $(\mu/\sigma^2, -1/(2\sigma^2))$. The log-likelihood is strictly concave
    in the natural parameter, so it has at most one maximizer, and one exists
    exactly when $(\bar x, \overline{x^2})$ lies inside the convex hull of the
    parabola $\{(x, x^2)\}$, that is when $\overline{x^2} > \bar x^2$; this
    fails only for constant samples.
modifiers:
  truncate:
    status: implemented
    regularity: []
    certified: 'yes'
    domain_bounded: parent parameter domain
    note: Concave conditional exponential family.
    limits:
    - name: scale collapse
      firmness: proved
      when: As $\sigma\to0$, mass concentrates at the projection of $\mu$ onto $[a,b]$.
      detect: Scale is free and the sample is constant; mean is free or every observation equals the projection
        of the held mean onto the nonempty profiled interval.
      status: DegenerateData
      message: unbounded
      kind: nonexistence
      detect_firmness: proved
    - name: endpoint location escape
      firmness: proved
      fixed:
      - sd
      when: With positive scale held, $\mu\to-\infty$ at a finite lower endpoint or $\mu\to\infty$ at a finite upper
        endpoint concentrates mass there.
      detect: Mean is free and every observation equals the same finite endpoint of the nonempty profiled interval.
      status: UnboundedLocation
      message: unbounded
      kind: nonexistence
      detect_firmness: proved
    - model: exp
      firmness: proved
      when: As $\sigma\to\infty$ and $\mu/\sigma^2\to-1/(\bar x-a)$ with $a$ finite and $b=\infty$, the distribution
        tends to $a+Y$, where $Y$ is exponential.
      detect: Both parent coefficients are free, only the lower bound $a$ is finite, and the empirical variance strictly exceeds $(\bar x-a)^2$ by the moment margin. An unseparated direct comparison carries a numerical grade.
      status: ExponentialBoundary
      detect_firmness: proved
      detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/norm/README.md#truncated-normal-face-comparisons"]
      proof: ["dev/research/evaluations/2026-11-21-tnorm-limit-report.md#coefficient-rule-and-comparison"]
    - model: exp
      firmness: proved
      when: As $\sigma\to\infty$ and $\mu/\sigma^2\to1/(b-\bar x)$ with $a=-\infty$ and $b$ finite, the distribution
        tends to $b-Y$, where $Y$ is exponential.
      detect: Both parent coefficients are free, only the upper bound $b$ is finite, and the empirical variance strictly exceeds $(b-\bar x)^2$ by the moment margin. An unseparated direct comparison carries a numerical grade.
      status: ReflectedExponentialBoundary
      detect_firmness: proved
      detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/norm/README.md#truncated-normal-face-comparisons"]
      proof: ["dev/research/evaluations/2026-11-21-tnorm-limit-report.md#coefficient-rule-and-comparison"]
    - name: truncated exponential
      firmness: proved
      when: As $\sigma\to\infty$ and $\mu/\sigma^2\to r$ with both bounds finite, the distribution tends to the
        law with density proportional to $e^{rx}$ on $[a,b]$. It is uniform when $r=0$.
      detect: Both parent coefficients are free, both bounds are finite, and the empirical variance strictly exceeds the matched tilt variance throughout its checked bracket. An unseparated direct comparison carries a numerical grade.
      status: TruncatedExponentialBoundary
      detect_firmness: proved
      detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/norm/README.md#truncated-normal-face-comparisons"]
      proof: ["dev/research/evaluations/2026-11-21-tnorm-limit-report.md#coefficient-rule-and-comparison"]
    - name: uniform
      firmness: proved
      fixed:
      - mean
      when: With $\mu$ held and both bounds finite, $\sigma\to\infty$ gives the uniform distribution on $[a,b]$.
      detect: The parent mean $\mu$ is held, scale is free, both bounds are finite, and the empirical squared distance from $\mu$ strictly exceeds $((b-\mu)^3-(a-\mu)^3)/(3(b-a))$ by the moment margin. An unseparated direct comparison carries a numerical grade.
      status: UniformBoundary
      detect_firmness: proved
      detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/norm/README.md#truncated-normal-face-comparisons"]
---

The normal (Gaussian) distribution is a symmetric distribution on the real line, used to model continuous measurements and errors.

## Details

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-locscale.md) derives these boundary conditions, including the relevant held parameters.

The estimated `sd` uses the variance with divisor $n$, rather than the unbiased divisor $n-1$. It is the residual root mean square about the exact sample mean, which near ties can differ from the returned, rounded mean by a large fraction of the spread: on $(1,1,1+2^{-52})$ the mean rounds to 1, residuals about 1 give $2^{-52}/\sqrt3$, and the MLE is $2^{-52}\sqrt2/3$. The reported log likelihood is the value at the returned coefficients, so on that sample it lies $n\delta^2/(2\,\mathrm{sd}^2) = 3/4$ below the supremum, $\delta = -2^{-52}/3$ being the rounding of the mean (accuracy contract, "Log likelihood").


With mean held, scale is the root mean square residual about that value. Scale collapses only when every observation equals the held mean. Holding sd removes collapse, including for constant samples.

### Diagnostic status contract (2026-10-31)

Empty or invalid input carries a non-success status. Degenerate samples depend
on which coefficients are free; delegate failures survive transformations.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp` for the validation scope.

For residuals $r_i=x_i-\mu$, the scale profile is $b\sqrt{\sum_i(r_i/b)^2/n}$, where $b=\max_i|r_i|$. Likelihood evaluation uses residual-to-scale ratios rather than squared physical scales. A nonzero residual whose fitted scale cannot be represented is a numerical failure, not collapse.

For truncated fits, a constant sample with at least one endpoint estimated and the other endpoint estimated or held at that sample value has unbounded likelihood. This escape persists with either or both parent coefficients held: continuity and positivity of the normal density give conditional density asymptotic to the reciprocal window width. Equal endpoints supplied as a fixed design remain invalid input.

On a one-sided window, the exponential face rate is the reciprocal of the mean
distance from the finite endpoint. On a finite window, the signed rate is
enclosed using the monotone score in endpoint-relative, width-scaled
coordinates, with the likelihood evaluated in the same coordinates.


### Truncated normal face comparisons

The log likelihood is concave in its natural linear and quadratic
coefficients. With both parent coefficients free, the matched exponential
tilt sets the linear score to zero. If its variance is strictly below the
empirical variance, the supporting plane strictly excludes every negative
quadratic coefficient. At held mean the linear coefficient relative to
that mean is zero, and the same argument compares the empirical squared
distance with the uniform second moment.

When the window is tiny relative to its distance from the held mean, both
squared distances can round to the same number. For width $w=b-a$ and
$u=(x-a)/w$, their difference divided by $w$ is
$2(a-\mu)(\bar u-1/2)+w(\overline{u^2}-1/3)$. The common constant
$(a-\mu)^2$ cancels. A positive sign separated from the rounding margin
certifies the uniform limit even when the separately computed moments agree.

On a finite window, an enclosed tilt within $\delta$ of the evaluation
tilt in unit-window coordinates changes the normalized density ratio by at
most $e^\delta$. This bounds the variance by $e^\delta$ times its evaluated
value. For a positive tilt bracket separated from zero, the variance is
also at most the reciprocal square of the lower tilt, from the truncated
exponential variance formula. The moment comparison includes a 128-epsilon
binary64 margin and a sample-summation allowance. The inward score determines which side of the face contains the maximum.
Near a face, two-component arithmetic evaluates the sample moments and
integrated score series in rescaled window coordinates. A lower information
bound encloses the root and checks its distance from zero quadratic tilt. With scale held, the model mean increases from the lower endpoint to the
upper endpoint as the linear tilt varies, so an interior sample mean gives
a finite fit.

The [exact binary64 experiment](../../../../../dev/validation/rounding/exact.md)
checks rounding of the free coefficients for each nonempty free subset.

The [portable replay](../../../../../dev/validation/rounding/certificates/README.md)
recomputes the joint outcome in Lean from the original sample words, including the domain flag for rounded sd.

The [native binary64 pilot](../../../../../dev/validation/rounding/native/exact64.md)
records supported holds and exact integer rounding checks for this family.

For the joint fit, the [Lean certificate](../../../../../dev/lean/UnivariateML/Family/NormalRounding.lean)
constructs cells from finite binary64 words. `Normal.joint_binary64` proves
that candidates passing both integer tests (with a clear sd sign bit)
round the unique real MLE to nearest, ties to even. The [proof scope](../../../../../dev/validation/rounding/native/exact64.md#lean-coverage)
details which C++ operations still need verification.

[NormalCapacity](../../../../../dev/lean/UnivariateML/Family/NormalCapacity.lean)
bounds both joint comparisons in 72 words and proves the variance
subtraction is nonnegative. The [search theorem](../../../../../dev/lean/UnivariateML/Generic/Binary64Search.lean)
assumes an exact comparison at each cut. [WordFit.fit_correct](../../../../../dev/lean/UnivariateML/Family/NormalFit.lean)
supplies the comparisons and proves the joint outcome from the input
words. [Replay against the native fitter](../../../../../dev/validation/rounding/native/exact64.md#joint-normal-replay)
checks selected inputs. The compiled code remains outside the theorem.

The [executable Lean model](../../../../../dev/lean/UnivariateML/Family/NormalHeldFit.lean)
covers both one-free-parameter normal fits. See the
[rounding proof scope and native replay](../../../../../dev/validation/rounding/native/exact64.md#ten-additional-configurations)
for domain flags, arithmetic assumptions and test cases.
