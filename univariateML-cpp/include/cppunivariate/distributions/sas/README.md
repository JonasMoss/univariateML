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
    The normal subfamily uses its exact fit. Other conditional solutions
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
existence:
  uniqueness: unknown
  statement: >-
    The unrestricted likelihood is unbounded for every nonempty finite sample.
    With location and scale held, nonconstant data give a unique shape fit.
    For constant data a free tail parameter gives unbounded likelihood if
    asymmetry is free or the common value equals the held location.
    Otherwise the shape fit is unique. General conditional boundary
    comparisons remain open.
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

## Probability calculations

For standard normal $Z$, use
$X=\mu+\sigma\sinh((\operatorname{asinh}(Z)+\epsilon)/\delta)$.
The distribution function is the standard normal probability at
$\sinh(\delta\operatorname{asinh}((x-\mu)/\sigma)-\epsilon)$.
Reflection changes the signs of both location and asymmetry.
