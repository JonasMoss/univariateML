---
id: pearson4
name: Pearson type IV
summary: An asymmetric location-scale family containing the Student t at zero skew.
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: location, symbol: '\lambda', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
- {name: scale, symbol: '\alpha', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- name: m
  symbol: 'm'
  role: shape
  domain: '(0.5, inf)'
  simulate: 2.5
  kind: regular
  fit_domain:
    lower: 1
    restriction:
      mechanism: collapse
      exempt_when_held: [[location], [scale]]
      reason: A free location and scale allow collapse at a sample atom for small m. The fit requires m at least one when both are free.
- {name: nu, symbol: '\nu', role: skewness, domain: '(-inf, inf)', simulate: 1.25, kind: regular}
r:
  density: dpearson4
  sampler: rpearson4
  control:
    location: Optional held location. This is the centre of the defining quadratic.
    scale: Optional held positive scale.
    m: Optional held exponent strictly above one half.
    nu: Optional held skew coefficient. Positive values put more mass on the left.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum Newton steps per starting point, capped at 100000.
log_density: '2*re(loggamma(m+I*nu/2))+(2*m-2)*log(2)-log(pi)-loggamma(2*m-1)-log(scale)-m*log(1+((x-location)/scale)**2)-nu*atan((x-location)/scale)'
inference_numeric:
- regime: finite interior
  condition: 'Finite location and skew, positive scale and m strictly above one half away from the fitting restriction.'
  available: false
  reason: 'The numerical covariance and the limit comparisons have no general validation.'
  classification: 'dev/research/evaluations/2026-11-08-pearson4-theory-report.md#fitter-and-inference'
regularity: []
classification: specialist
classification_reason: The Pearson system describes skewed measurements with power tails.
group: skewed and robust location-scale
construction: [location-scale]
areas: [robust modelling]
relations: {}
fit:
  method: multistart
  certified: partial
  note: >-
    Both shape scores are analytic. At fixed location and scale strict
    concavity gives a unique finite solution whenever attained. Other
    numerical searches use several starts and compare feasible limit
    witnesses. A local solution alone has unknown global status.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: Scale collapses at an observation or the shape concentrates all mass there.
  detect: A negative collapse exponent or constant data with a concentration path.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-11-08-pearson4-theory-data/subsets.md#all-16-free-subsets-of-pearson-iv']
  detect_proof: ['dev/research/evaluations/2026-11-08-pearson4-theory-data/subsets.md#all-16-free-subsets-of-pearson-iv']
- kind: nonexistence
  name: finite collapse supremum
  status: Unattained
  message: unattained supremum
  when: Scale vanishes with zero collapse exponent.
  detect: The fixed-location one-sided comparison or an extreme half tie with the specified skew at m equal to one.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-11-08-pearson4-theory-data/subsets.md#all-16-free-subsets-of-pearson-iv']
  detect_proof: ['dev/research/evaluations/2026-11-08-pearson4-theory-data/subsets.md#all-16-free-subsets-of-pearson-iv']
existence:
  uniqueness: unknown
  statement: >-
    Holding location and scale makes the two shape log likelihood strictly
    concave. A constant sample can concentrate at infinite shape.
    With free scale the multiplicity of a sample value controls collapse.
    Proper unattained limits include normal and translated or reflected
    inverse gamma laws. An attained fit is unique for almost every sample with
    at least four distinct values. Ties remain possible for exceptional samples.
  reason: >-
    The shape statistics are the angle and the logarithm of the quadratic.
    They are linearly independent. A nonzero skew can produce several
    stationary scales.
  equivariance:
    group: affine
    map: {location: 'A+B*location', scale: 'B*scale'}
    evidence: Positive affine transformations preserve the standardized observations.
  collapse:
    at: any
    exponent: "(2*m - 1)*(n - k) - k"
    infimum: "n - 2*k"
    attained: true
    evidence: >-
      Row 15 of the free-subset table (2026-11-08-pearson4-theory-data/subsets.md):
      at fixed $m$ and $\nu$ the density has tails of order $|x|^{-2m}$, so
      collapse at a value of multiplicity $k$ has likelihood of order
      $\alpha^{(2m-1)(n-k)-k}$. The fit domain $m \ge 1$ puts the infimum at
      the attained member $m = 1$.
  min_n:
    value: 3
    reason: >-
      Attainment of the fully free fit for two distinct observations is settled
      only with the shape held at one. Numerically the supremum is approached
      as the scale collapses at one point while the skew diverges.
  strict_exceptions:
  - class: two
    outcome: failure(unsupported)
    argument: >-
      The distinct pair falls below the fully free fitter's minimum sample
      size. Its zero collapse exponent describes the limit along that path
      and leaves the global attainment question open.
examples: |
  x <- c(-3, -1, 0, 0.25, 1, 2, 6)
  mlpearson4(x, location = 0, scale = 1)
  mlpearson4(x, m = 1, nu = 0)
---

Pearson type IV has a power exponent and a skew coefficient. Positive
skew coefficients move the mode to the left of the location. Scale
measures the width of the defining quadratic.

## Details

At zero skew the distribution is a Student t with degrees of freedom
twice m minus one and t scale equal to scale divided by the square root
of the degrees of freedom. Holding both shape coefficients at one and
zero respectively selects the Cauchy family.

When location and scale are free, a free m is restricted to at least
one. A sample atom containing more than half the data still gives an
unbounded likelihood. Fixing location or scale removes the restriction.
With fixed location, a data point at that location gives unbounded
likelihood when scale and m are free. The fully free fit needs at least
three observations unless the data are constant.

## Probability calculations

In the coordinate $t=\operatorname{asinh}((x-\lambda)/\alpha)$ the
log density has one maximum. Positive quadrature proceeds outwards
from the greater endpoint density on each side, with a reciprocal power
series in the far tails. Quantile inversion brackets the smaller log tail.
The sampler uses the mode-centred rejection envelope in the
[numerical design](../../../../../dev/research/evaluations/2026-11-08-pearson4-theory-data/numerics.md).
It returns a numerical failure if 10,000 proposals are exhausted.

## Fitting evidence

The [hold inventory](../../../../../dev/research/evaluations/2026-11-08-pearson4-theory-data/subsets.md)
lists the accessible limits. The fitter compares the normal limit when
available and tests inverse gamma witnesses in both orientations. These
finite comparisons can rule out a candidate. They cannot prove a global
maximum over every threshold. Unresolved comparisons stop. A numerical
fit outside the certified cases requires positive local information
and two small Newton corrections, and reports unknown uniqueness.
