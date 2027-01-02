---
id: sas
name: Sinh-arcsinh normal
summary: A transformation of a standard normal variable with separate skewness and tail parameters.
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
- {name: sigma, symbol: '\sigma', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: epsilon, symbol: '\epsilon', role: skewness, domain: '(-inf, inf)', simulate: 0.35, kind: regular}
- {name: delta, symbol: '\delta', role: shape, domain: '(0, inf)', simulate: 0.8, kind: regular}
r:
  density: dsas
  sampler: rsas
  control:
    mu: Optional held location.
    sigma: Optional held positive scale.
    epsilon: Optional held asymmetry parameter. Positive values give right skew.
    delta: Optional held positive tail parameter. Holding this parameter prevents the unrestricted density spike.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum steps per solve, capped at 100000.
fit_args: {delta: 0.8}
log_density: 'log(delta)-log(2*pi)/2-log(sigma**2+(x-mu)**2)/2+log(cosh(delta*asinh((x-mu)/sigma)-epsilon))-sinh(delta*asinh((x-mu)/sigma)-epsilon)**2/2'
inference_numeric:
- regime: finite interior
  condition: 'Finite location and asymmetry with positive scale and tail parameter.'
  available: false
  reason: 'Conditional covariance has not been validated. The unrestricted likelihood is unbounded.'
  classification: 'dev/research/evaluations/2026-12-29-sas.md#shape-parameters'
regularity: []
classification: specialist
classification_reason: The two shape parameters allow separate modelling of skewness and tail weight in continuous measurements.
group: skewed and robust location-scale
construction: [transformation, location-scale]
areas: [robust modelling]
relations: {}
holds:
- {held: [], status: no-mle, reason: 'The sinh-arcsinh likelihood is unbounded.'}
- {held: [epsilon], status: no-mle, reason: 'The sinh-arcsinh likelihood is unbounded.'}
fit:
  method: multistart
  certified: partial
  note: >-
    Fixed location and scale give a strictly concave shape problem.
    The normal subfamily uses its exact fit. With both shapes held
    and zero asymmetry, the scale-only fit is unique, as are location
    and joint fits for tail weight at least one, whenever attained.
    At a held location there
    are direct tests for two kinds of finite unattained limits.
    Other conditional solutions
    are checked for local accuracy without a global certificate.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: Scale and tail weight can jointly concentrate density at an observation, or the sample is constant and permits collapse.
  detect: >-
    Free sigma and delta suffice with free mu or with mu equal to any observation.
    Fixing epsilon alone does not prevent divergence. Constant samples have
    additional scale and tail concentration paths.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-29-sas.md#the-spike']
  detect_proof: ['dev/research/evaluations/2026-12-29-sas.md#the-spike']
- name: location-scale transform of an inverse hyperbolic sine of a normal
  status: AsinhLimit
  message: asinh-normal limit
  when: Scale and tail weight diverge together.
  detect: >-
    Location is held and scale and tail weight are free. All distances
    are equal and positive with asymmetry held, or asymmetry is free and
    the two sample levels straddle the location with radius ratio at
    most three halves.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-29-sas-geometry.md#two-level-comparisons']
  detect_proof: ['dev/research/evaluations/2026-12-29-sas-geometry.md#two-level-comparisons']
- name: translated or reflected exponential of an asinh-normal variable
  status: LogAsinhLimit
  message: one-sided log-distance limit
  when: Scale vanishes with location held strictly outside the sample and asymmetry free.
  detect: >-
    At fixed tail weight the log distances have sufficiently small range,
    including zero. With tail weight free there are two levels and the
    nearer level occurs at least as often.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-29-sas-geometry.md#two-level-comparisons', 'dev/research/evaluations/2026-12-29-sas-geometry.md#small-log-range']
  detect_proof: ['dev/research/evaluations/2026-12-29-sas-geometry.md#two-level-comparisons', 'dev/research/evaluations/2026-12-29-sas-geometry.md#small-log-range']
existence:
  uniqueness: unknown
  statement: >-
    The unrestricted likelihood is unbounded for every nonempty finite sample.
    With location and scale held, nonconstant data give a unique shape fit.
    For constant data a free tail parameter gives unbounded likelihood if
    asymmetry is free or the common value equals the held location.
    Otherwise the shape fit is unique. With j free parameters and more
    than 2j observations almost every sample has at most one finite
    maximizer. For other conditional fits on
    nonconstant samples, compare finite likelihoods with the compatible
    asinh-normal and one-sided log-distance limits after excluding spikes.
  reason: >-
    At an observation, shrinking the scale exponentially while reducing
    the tail parameter reciprocally makes the likelihood diverge. At fixed
    location and scale the two shapes enter a strictly concave objective.
  equivariance:
    group: affine
    map: {mu: 'A+B*mu', sigma: 'B*sigma'}
    evidence: Positive affine transformations preserve the standardized observations.
references:
- 'Jones, M. C. and Pewsey, A. (2009). Sinh-arcsinh distributions. Biometrika, 96, 761–780.'
key_references: [1]
examples: |
  x <- c(-3, -1, 0, 0.25, 1, 2, 6)
  mlsas(x, mu = 0, sigma = 1)
  mlsas(x, epsilon = 0, delta = 1)
---

The sinh-arcsinh normal distribution transforms a standard normal
variable. Positive asymmetry gives right skew. A tail parameter below
one gives heavier tails than the normal law, and a value above one
gives lighter tails. Location and scale need not equal the mean and
standard deviation.

## Details

The unrestricted likelihood is unbounded, even for distinct observations.
Holding only the skewness parameter leaves the same problem. Fixing location
and scale allows a unique shape fit for nonconstant data. At zero skewness
and unit tail parameter the model is normal. Other conditional fits can
give estimates without global certification or an unresolved outcome.

Some conditional samples have a finite supremum with no finite maximizer.
With location held at zero, the sample minus one and one gives an
asinh-normal limit when scale and both shapes are free. For standard
normal Z, this law is location plus scale times asinh(Z). In the
one-sided limit the log distance from the held location has this form
with coefficients log_median and log_scale. The orientation specifies
the side of the location. The fitter reports the limiting coefficients
and log likelihood for the cases covered by its direct tests.

With only the tail parameter held, a free location can settle strictly
outside the data while the scale shrinks to zero. The fitter finds the
best such log-distance limit on each side and compares it with its finite
fits. It searches again beside a limit that is ahead, and reports one that
stays ahead without a certificate.

## Probability calculations

For standard normal $Z$, use
$X=\mu+\sigma\sinh((\operatorname{asinh}(Z)+\epsilon)/\delta)$.
The distribution function is the standard normal probability at
$\sinh(\delta\operatorname{asinh}((x-\mu)/\sigma)-\epsilon)$.
Reflection changes the signs of both location and asymmetry.
