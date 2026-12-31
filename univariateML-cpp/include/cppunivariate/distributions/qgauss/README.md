---
id: qgauss
name: Symmetric q-Gaussian
summary: One shape parameter connects bounded symmetric errors, the normal distribution and heavy-tailed Student errors.
classification: specialist
classification_reason: A symmetric error model for comparing lighter and heavier tails with the same location and scale coordinates.
group: normal and Student
construction: [generalisation, location-scale]
areas: [measurement and errors, robust modelling]
relations:
  special_case_of:
  - family: lst
    when: "eta > 0"
    at: {mu: mu, sigma: sigma, df: "1/eta"}
support:
  type: real
  lower: "if (eta < 0) mu - sigma/sqrt(-eta) else -Inf"
  upper: "if (eta < 0) mu + sigma/sqrt(-eta) else Inf"
  closed: [true, true]
  endpoint_log_density:
    lower: "if (eta == -1) -log(2)-log(sigma) else if (eta < -1) Inf else -Inf"
    upper: "if (eta == -1) -log(2)-log(sigma) else if (eta < -1) Inf else -Inf"
params:
- name: mu
  symbol: '\mu'
  role: location
  domain: (-inf, inf)
  simulate: 0
  kind: regular
- name: sigma
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: eta
  symbol: '\eta'
  role: shape
  domain: (-inf, inf)
  simulate: 0.2
  kind: regular
  fit_domain:
  - lower: -1
    restriction:
      mechanism: endpoint
      exempt_when_held: []
      reason: 'Below the uniform shape the density diverges at both endpoints. Moving an endpoint towards an observation can make the likelihood unbounded.'
  - upper: 1
    restriction:
      mechanism: collapse
      exempt_when_held: [[mu], [sigma]]
      reason: 'When location and scale are both free, the Cauchy upper bound prevents scale collapse if no value accounts for half the sample or more. Holding either coefficient removes this bound.'
holds: []
r:
  density: dqgauss
  sampler: rqgauss
  control:
    mu: Location to hold fixed, or NULL to estimate.
    sigma: Positive scale to hold fixed, or NULL to estimate.
    eta: Signed inverse degrees of freedom to hold fixed, or NULL to estimate.
    tol: Requested relative coefficient accuracy with a scale floor for location and a unit floor for shape.
    iterlim: Work limit of min(iterlim, 100000) iterations per solve and 128 times this many evaluations per certificate.
log_density: >-
  -log(sigma) + Piecewise(
  (-(log(2*pi)+((x-mu)/sigma)**2)/2, Eq(eta,0)),
  (-log(2), Eq(eta,-1)),
  (log(eta/pi)/2+loggamma((1+1/eta)/2)-loggamma(1/(2*eta))-(1+eta)*log(1+eta*((x-mu)/sigma)**2)/(2*eta), eta>0),
  (log(-eta/pi)/2+loggamma(1-1/(2*eta))-loggamma((1-1/eta)/2)-(1+eta)*log(1+eta*((x-mu)/sigma)**2)/(2*eta), True))
limits:
- name: scale collapse
  kind: nonexistence
  status: Unbounded
  message: "scale collapse"
  when: 'The scale approaches zero at an observed value'
  detect: 'With all coefficients free, some value occurs more than half the time. With only location held, a single observation at that location suffices'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#student-scale-collapse"]
  detect_proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#student-scale-collapse"]
- name: fixed shape scale collapse
  kind: nonexistence
  fixed: [eta]
  status: Unbounded
  message: "scale collapse"
  when: 'The free scale approaches zero at a feasible location'
  detect: 'All observations equal that location, or $\eta>0$ and the multiplicity $k$ there satisfies $k\eta>n-k$'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#student-scale-collapse"]
  detect_proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#every-hold-subset"]
- name: critical scale collapse
  status: ScaleBoundary
  message: "scale-zero"
  when: 'The scale approaches zero at a location of multiplicity $k$ with $k\eta=n-k$ and $\eta>0$'
  detect: 'For fixed positive shape and fixed location, equality gives an unattained supremum. With location free and fixed $0<\eta\le 1$, the same holds at a largest atom except for equally frequent observations at two values with $\eta=1$. Other cases require comparison with all finite fits'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#all-free-attainment"]
  detect_proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#fixed-shape-nuisance-likelihood", "dev/research/evaluations/2026-11-12-qgauss-theory-report.md#all-free-attainment"]
- name: endpoint spike
  kind: nonexistence
  fixed: [eta]
  status: Unbounded
  message: "endpoint"
  when: 'With $\eta<-1$, a support endpoint approaches an extreme observation from outside the sample'
  detect: 'Scale is free, or location is free and the held support width exceeds the sample range'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#endpoint-spikes"]
  detect_proof: ["dev/research/evaluations/2026-11-12-qgauss-theory-report.md#every-hold-subset"]
fit:
  method: profile-search
  certified: "partial"
  note: >-
    qgauss/fixed.hpp and qgauss/mle.hpp implement conditional fits and shape comparisons.
    With scale free, profile bounds compare the uniform, bounded, normal and Student fits.
    With scale held, a joint search covers shape and any free location.
    Accurate estimates without a completed global comparison carry a false certification flag.
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, a finite maximum exists if no value occurs in half the sample or more.
    A strict majority makes the likelihood unbounded. At exactly half, a finite fit must at least
    match the scale-zero likelihood to establish attainment. Two values with equal counts give
    the unique uniform fit. For any fixed holds and almost every sample of at
    least four observations, an attained finite maximum with positive
    likelihood is unique except for a uniform location interval at held scale.
    Holding scale ensures attainment when shape is free. Holding only location ensures
    attainment exactly when no observation equals that location.
  reason: >-
    For $\eta>0$, the likelihood at a location of multiplicity $k$ scales as
    $\sigma^{(n-k)/\eta-k}$ near zero scale. The smallest exponent in the all-free fit
    occurs at $\eta=1$. The bounded branch includes the closed uniform endpoint, and
    normality joins the two branches. See the q-Gaussian theory report on attainment.
  equivariance:
    group: affine
    map: {mu: "A+B*mu", sigma: "B*sigma"}
    evidence: 'The standardized residual is unchanged and the density gains the factor $1/B$ for $B>0$ on every shape branch.'
  collapse:
    at: any
    exponent: "(n-k)/eta-k"
    infimum: "n-2*k"
    attained: true
    evidence: 'Only positive shapes have power-law tails. The Student collapse calculation in dev/research/evaluations/2026-11-12-qgauss-theory-report.md gives this exponent and its minimum at the Cauchy member.'
  two_point:
    outcome: estimate
    unique: true
    evidence: 'See the exact uniform solutions in dev/research/evaluations/2026-11-12-qgauss-theory-report.md. For equal counts at two values the uniform member strictly beats every nonuniform shape.'
inference_numeric:
- regime: regular interior
  available: false
  condition: "eta > -1/3 away from an active shape bound, with any nonempty free subset"
  reason: The local model has finite positive information, but numerical covariance and derivative checks are unavailable.
  classification: "dev/research/evaluations/2026-11-12-qgauss-theory-report.md#inference-regimes"
- regime: critical endpoint
  available: false
  condition: "eta = -1/3 with any nonempty free subset"
  reason: The moving endpoint gives logarithmically divergent information.
  classification: "dev/research/evaluations/2026-11-12-qgauss-theory-report.md#inference-regimes"
- regime: moving endpoints
  available: false
  condition: "eta < -1/3 with any nonempty free subset, including the uniform and held spiking shapes"
  reason: The endpoint experiments have non-Gaussian limits or a likelihood pole. An ordinary inverse information covariance is unavailable.
  classification: "dev/research/evaluations/2026-12-29-qgauss-geometry.md#two-moving-endpoints"
- regime: active upper shape bound
  available: false
  condition: "eta = 1 with all three coefficients free"
  reason: A binding inequality constrains the local shape direction.
  classification: "dev/research/evaluations/2026-11-12-qgauss-theory-report.md#inference-regimes"
regularity:
- regime: moving endpoints
  when: "eta <= -1/3"
  reason: Endpoint movement prevents differentiability in quadratic mean.
  source: "dev/research/evaluations/2026-11-12-qgauss-theory-report.md#inference-regimes"
references:
- "Papastathopoulos, I. and Tawn, J. A. (2013). A generalised Student's t-distribution. Statistics & Probability Letters 83, 70-77. doi:10.1016/j.spl.2012.09.002."
- "de Lima, W. S. and de Santa Helena, E. L. (2017). qGaussian: Tools to Explore Applications of Tsallis Statistics. arXiv:1703.06172."
key_references: [1, 2]
examples: |
  set.seed(12)
  x <- rml(100, mlqgauss(eta = 0.2))
  mlqgauss(x)
  mlqgauss(x, eta = 0)
---

The symmetric q-Gaussian models errors with bounded, normal or heavy tails.
The fit maximizes the ordinary likelihood of independent observations.

## Details

The location is $\mu$ and the scale is $\sigma$. At $\eta=0$ the model is
normal with standard deviation $\sigma$. For $\eta>0$ it is a Student t with
$1/\eta$ degrees of freedom and scale $\sigma$. The variance is
$\sigma^2/(1-2\eta)$ when $\eta<1/2$.

Negative shapes give a bounded interval of half-width $h=\sigma/\sqrt{-\eta}$
centred on $\mu$. Rescaling the interval to $[0,1]$ gives a symmetric beta
distribution with both shape parameters equal to $(1-1/\eta)/2$. The density
vanishes at the endpoints for $-1<\eta<0$, is uniform at $\eta=-1$ and
diverges at the endpoints for $\eta<-1$.

The usual Tsallis coordinates are $q=(1+3\eta)/(1+\eta)$ and
$\beta=(1+\eta)/(2\sigma^2)$ for $\eta>-1$. The uniform member is the
limit as $q$ tends to minus infinity. The continuation below $\eta=-1$
lies outside the positive-$\beta$ convention.

With all coefficients free, the fitted shape lies in $[-1,1]$. Holding
location or scale removes the upper bound. A fixed shape can be any
finite real number, subject to the support and likelihood checks.

The fit compares the conditional likelihoods across shape. At a fixed
shape between uniform and normal the log likelihood is strictly concave
in $1/h$ and $-\mu/h$. The normal and uniform fits have closed forms.
Positive shapes use the Student likelihood. Neither the sign of excess
kurtosis nor the presence of a local shape maximum decides the global
comparison. The certification flag records whether the fit establishes
global optimality. The search bounds the likelihood between fitted
shapes when scale is free. With scale held it searches over shape and
any free location together, since a Student location likelihood can
have several peaks. An uncertified estimate can occur when the work
limit is reached or competing peaks cannot be separated numerically.

When scale is held and the sample fits inside a uniform interval,
the uniform shape is optimal. Every location between
$\max_i x_i-\sigma$ and $\min_i x_i+\sigma$ then maximizes the likelihood
if location is free. Holding the Cauchy shape on two equally frequent
values $a<b$ gives the semicircle
$(\mu-(a+b)/2)^2+\sigma^2=(b-a)^2/4$ with positive scale.
A representative accompanies each set of maximizers.

The two ends of a maximizing interval can round to the same number.
The fitter compares their subtraction and addition residuals before
reporting a single location. With positive shape and two equally
frequent values, the two location modes merge when
$\eta(b-a)^2=4\sigma^2$. The sign of the difference determines whether
one or two modes remain. If two distinct modes cannot be represented
separately, the solver reports a numerical failure.

## See also

[mlnorm()], [mllst()], [mlunif()]

## d/p/q/r

For negative shapes the endpoints are included. Probabilities outside
the interval are zero in the nearer tail. Shape zero is the normal
member, approached from both the bounded and Student branches.

## Decision history

The [model and fitting contract](../../../../../dev/research/evaluations/2026-11-12-qgauss-theory-report.md)
establishes the restrictions, conditional likelihood geometry, attainment
and inference regimes. The [search bounds](../../../../../dev/research/evaluations/2026-12-27-qgauss-fit.md)
give the numerical checks for [#131](https://github.com/JonasMoss/univariateML/issues/131).
The [sampling study](../../../../../dev/research/evaluations/2026-12-29-qgauss-geometry.md)
gives generic uniqueness, the endpoint laws under holds and the
logarithmic transition at shape minus one third.
