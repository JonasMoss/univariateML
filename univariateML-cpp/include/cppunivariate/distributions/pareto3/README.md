---
id: pareto3
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape > 0, scale > 0 and min; min held; shape and/or scale free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity:
  - regime: min at a positive-density edge
    when: "free(min) && shape == 1"
    affects: [min]
    reason: "refits never pass the observed extreme, so the percentile interval excludes the true endpoint almost surely"
    source: "dev/research/asymptotics-coverage/coverage.csv"
  - regime: min with edge exponent at most two
    when: "free(min) && shape <= 2 && shape != 1"
    affects: [min]
    reason: "the density does not vanish fast enough at the free endpoint for a root-n normal estimate"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Pareto type III
support: {type: real, lower: "min", upper: "inf", closed: [true, false], endpoint_log_density: {lower: "if (shape < 1) Inf else if (shape > 1) -Inf else -log(scale)"}}
params:
- name: shape
  symbol: '\gamma'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: min
  symbol: '\mu'
  role: lower endpoint
  domain: (-inf, inf)
  simulate: 0
  advice: 'The fully free likelihood is unbounded. Omitting min is not supported. Supply a finite threshold to hold it or NULL to estimate it.'
  kind: threshold
r:
  density: dpareto3
  sampler: rpareto3
  control:
    min: Known finite lower endpoint.
    tol: "Relative accuracy of every free coefficient (default 1e-10)."
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations."
    shape: Known positive finite coefficient; NULL estimates it.
    scale: Known positive finite coefficient; NULL estimates it.
limits:
  - name: unbounded likelihood
    firmness: proved
    when: The shape $\gamma$ tends to infinity while $\sigma$ equals the common excess above $\mu$.
    detect: The threshold is held, shape is free, and the sample is constant. Scale must be free or held at that common excess.
    status: Unbounded
    message: unbounded
    detect_firmness: proved
    proof: ["univariateML-cpp/include/cppunivariate/distributions/pareto3/README.md#details"]
    detect_proof: ["UnivariateML.ParetoIII.joint_unbounded", "UnivariateML.ParetoIII.heldScale_unbounded", "univariateML-cpp/include/cppunivariate/distributions/pareto3/README.md#details"]
    fixed: [min]
  - name: critical scale collapse
    status: Unattained
    message: 'finite unattained supremum'
    fixed: [shape]
    when: 'The scale decreases to zero and the threshold gap stays at its density-maximizing ratio to scale.'
    detect: 'With a free threshold and scale, the lower power is at least one and the collapse exponent is exactly zero.'
    firmness: proved
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale"]
    detect_proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale"]
  - kind: nonexistence
    name: unbounded free-threshold likelihood
    status: Unbounded
    message: unbounded
    when: 'A free-endpoint spike or an allowed scale collapse increases the likelihood without bound.'
    detect: 'The held mask permits a lower power below one, simultaneous free scale and upper shape, negative collapse exponent, or a constant sample with free upper shape.'
    firmness: proved
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale", "dev/research/evaluations/2026-11-25-thresh-math-report.md#structural-spikes", "dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-scale-and-free-upper-tail-shape"]
    detect_proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale", "dev/research/evaluations/2026-11-25-thresh-math-report.md#structural-spikes", "dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-scale-and-free-upper-tail-shape"]
log_density: log(shape) + log((1/scale)) + (shape - 1)*log((1/scale)*(x-min)) - 2*log(1 + ((1/scale)*(x-min))**shape)
holds:
- held: []
  status: no-mle
  reason: 'With these holds, a free endpoint permits likelihood divergence.'
- held:
  - scale
  status: no-mle
  reason: 'With these holds, a free endpoint permits likelihood divergence.'
fit_args:
  min: 0
examples: |
  set.seed(1)
  x <- rml(200, mlpareto3())
  mlpareto3(x, min = 0L)

group: Pareto and Lomax
construction:
- base
- generalisation
relations:
  special_case_of:
  - family: pareto4
    at:
      shape1: 1
      shape2: shape
      scale: scale
      min: min
  transform_of:
  - family: llogis
    transform: shift
    at:
      shape: shape
      scale: scale
    shift: min
fit:
  method: delegation
  certified: partial
  note: 'pareto3/README.md, Details; pareto3/mle.hpp (public fitter and held overloads); pareto3/test.cpp: Every supported subset with min held delegates to log-logistic on x-min, preserving its represented-likelihood certification flag, including held shape and held scale.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model thresholded sizes with a log-logistic excess distribution.
summary: Pareto type III provides a model for thresholded sizes with a log-logistic excess distribution.
aliases: []
references:
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
key_references:
- 1
existence:
  uniqueness: proved
  statement: >-
    With all coefficients free, every nonempty sample has unbounded likelihood.
    With $\mu$ held, a unique finite MLE exists for nonconstant observations
    strictly above $\mu$ with shape and scale free. Constant excesses then give unbounded likelihood.
    Holding shape gives a unique scale estimate even for constant data.
    Holding scale gives a unique shape estimate unless every excess equals
    that scale, when the likelihood is unbounded. With threshold free and shape held, attainment follows the endpoint multiplicity and scale conditions below.
    Holding all coefficients leaves likelihood evaluation.
  reason: >-
    For $0<\gamma<1$ the density near $\mu$ is proportional to
    $(x-\mu)^{\gamma-1}$, so moving $\mu$ up to the sample minimum makes
    the unrestricted likelihood unbounded. With $\mu$ held, put
    $z_i=\log(x_i-\mu)$, $b=\gamma$ and $a=\gamma\log\sigma$.
    Apart from a data-only term the likelihood is
    $n\log b-2\sum_i\log\{2\cosh((bz_i-a)/2)\}$.
    Its Hessian is negative definite. For nonconstant data its profiled
    maximum tends to $-\infty$ as $b$ tends to zero or infinity.
    Holding shape fixes $b$; holding scale restricts $a=b\log\sigma$.
    Coercivity on the eligible logistic slices gives attainment, and strict concavity gives uniqueness.
---

Pareto type III models sizes above a threshold $\mu$ with log-logistic excesses. The scale $\sigma$ is the median excess. The shape $\gamma$ controls the spread of log excesses and the polynomial tail.

## d/p/q/r

### Concentrating shifted probabilities

When min=-scale, rounding an unshifted quantile and then adding min loses its leading displacement. The inverse uses two-word centered log odds and transports expm1(log-odds/shape) directly. Forward evaluation preserves the addition residual of min+scale before multiplying the log ratio by the shape.

## Correct rounding research

[Fixed threshold](../../../../../dev/validation/rounding/native/pareto364.md) · C++ pilot using FLINT.

## Details

Fitting requires finite observations strictly above a held threshold. On $\log(x_i-\mu)$ the problem is a logistic location-scale fit, so existence and uniqueness transfer from [log-logistic](../llogis/README.md). The log-logistic shape and scale are unchanged; in rate coordinates the rate is $1/\sigma$.

For constant observations at $x_0>\mu$, taking $\sigma=x_0-\mu$ and $\gamma\to\infty$ gives density $\gamma/[4(x_0-\mu)]$ at every observation. Holding shape removes this concentration path and gives one log-scale score root. Holding scale leaves unbounded likelihood only when all excesses equal it; otherwise there is a unique finite shape maximum. With scale free, the final score uses log excesses relative to the sample median and restores its log offset in the scale coefficient. The centered ratio carries the residuals of the anchor and raw spacing subtractions. This retains the spread when the observations are nearly equal. If the
rounded excesses collapse, the fitter starts the same refinement from a
logistic fit to centered, rescaled logs formed from the original observations.

With a free threshold and $\gamma<1$, each of the $k$ observations at the sample minimum contributes an endpoint factor proportional to $\varepsilon^{\gamma-1}$ as the threshold approaches from below. The other factors tend to positive constants, so the product diverges. This is a proof for the fully free likelihood, not for every held-shape submodel. For example, with shape equal to one and scale held the threshold has a finite maximum at the sample minimum. For held shape at least one, the maximum with scale held is unique. With scale free it exists exactly when the collapse exponent is positive.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md) describes the limiting paths and boundary comparisons.

For an uncertified log-logistic parent, the local correction uses centered
log ratios of the original excesses. A rounded likelihood comparison cannot
undo that correction: adjacent scales can have indistinguishable likelihoods
while the shape error remains resolvable through the information matrix.

## R notes

With `min = 0`, the joint fit agrees with `mlllogis(x)`. Failed conditional searches stop rather than return an unresolved estimate.

The logarithm of the distance from the held minimum converts scale into a
logistic location. Coefficient accuracy must therefore account for the coupled
shape/location errors and the exponential map back to the public scale.

At a held scale, the constant-sample shape spike requires the exact equality
$x-\mathrm{min}=\mathrm{scale}$, where the density is
$\mathrm{shape}/(4\,\mathrm{scale})$. A rounded threshold difference equal
to the held scale does not suffice. Joint free shape and scale have the
constant-sample spike independently of the chosen scale representative.
