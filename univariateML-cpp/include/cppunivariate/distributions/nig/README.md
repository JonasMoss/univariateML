---
id: nig
name: Normal inverse Gaussian
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: alpha, role: shape, domain: '(0, inf)', simulate: 2}
- {name: beta, role: skewness, domain: '(-alpha, alpha)', simulate: 0.5}
- {name: delta, role: scale, domain: '(0, inf)', simulate: 1}
- {name: mu, role: location, domain: '(-inf, inf)', simulate: 0}
r:
  density: dnig
  sampler: rnig
  control:
    alpha: Optional held positive tail parameter.
    beta: Optional held tilt, with absolute value less than alpha.
    delta: Optional held positive scale.
    mu: Optional held location.
    tol: Requested relative coefficient accuracy (default 1e-10).
    iterlim: 'Per solve: min(iterlim, 100000) iterations. Per side comparison: 128 * min(iterlim, 100000) cell subdivisions.'
log_density: 'log(alpha*delta/pi) - log(sqrt(delta**2+(x-mu)**2)) + log(besselk(1,alpha*sqrt(delta**2+(x-mu)**2))) + delta*sqrt((alpha-beta)*(alpha+beta)) + beta*(x-mu)'
inference_numeric:
- regime: finite interior
  available: false
  condition: 'Finite coefficients with alpha > abs(beta) and delta > 0.'
  reason: 'Fitted covariance has not been implemented or validated.'
  classification: 'dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness'
classification: specialist
classification_reason: A normal variance-mean mixture used for asymmetric return distributions with exponential tail tempering.
group: normal convolutions
construction: [compounding]
areas: [finance]
limits:
- kind: nonexistence
  name: unbounded likelihood
  when: Free scale can concentrate at an eligible data atom, or a normal peak can concentrate on a constant sample.
  detect: 'For nonconstant data with free scale, test $3m>n$ at an extreme atom when both shape coefficients are free, and $2m>n$ otherwise. If location is held, count only the atom there. Constant data use the corresponding concentration conditions.'
  status: Unbounded
  message: likelihood is unbounded
  firmness: proved
  detect_firmness: proved
  detect_proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#concentrating-traces"]
- name: normal
  model: norm
  when: 'The center and positive variance remain finite as $\delta\gamma\to\infty$.'
  detect: 'With held location and free alpha and delta, equal positive distances from that location give a proved normal escape. A numerical comparison may select the normal in other cases.'
  status: NormalLimit
  message: normal limit
  firmness: proved
  detect_firmness: proved
  detect_proof: ["dev/research/evaluations/2026-11-30-nig-math-report.md#holds-and-uniqueness"]
- name: translated or reflected inverse Gaussian
  when: '$\delta\to0$, $\alpha\delta^2\to h>0$ and $\alpha-|\beta|\to t>0$ at finite location.'
  detect: 'A profiled threshold and negative inward noise score can select this face by numerical margin.'
  status: InvGaussLimit
  message: inverse Gaussian limit
  firmness: proved
  detect_firmness: numerical
  proof: ["dev/research/evaluations/2026-11-30-nig-math-data/escape-proof.md#nondegenerate-traces"]
holds: []
relations: {}
fit:
  method: profile-search
  certified: partial
  note: 'Exact atom counts and the held-location normal envelope give proved stops. Finite optima and numerical side selections have open global comparisons.'
existence:
  uniqueness: unknown
  statement: >-
    An all-free fit can be unbounded on a constant sample or at a repeated
    observation. At an extreme the critical mass is one third. At an interior
    point it is one half. At equality a finite concentrating trace competes
    with the other faces and the finite likelihood. Holding location restricts
    the eligible atoms to that location. Holding scale excludes atom collapse
    for nonconstant samples.
  reason: >-
    The extreme atom can use a one-sided inverse Gaussian path. An interior
    atom uses the bounded-shape scale-collapse path. The two paths have
    different powers of the collapsing scale.
  equivariance:
    group: affine
    map: {alpha: 'alpha/B', beta: 'beta/B', delta: 'B*delta', mu: 'A+B*mu'}
    evidence: The radial argument and exponential tilt are invariant under this map. The density prefactor scales by the inverse of B.
  two_point:
    outcome: nonexistence(unbounded)
    evidence: One extreme always has mass at least one half, above its one-third collapse threshold.
  strict_exceptions:
  - class: ties
    outcome: nonexistence(unbounded)
    argument: The repeated interior observation has mass two thirds, above one half.
  - class: tie3
    outcome: nonexistence(unbounded)
    argument: The repeated extreme has mass two thirds, above one third.
  - class: near-constant
    outcome: nonexistence(unbounded)
    argument: The repeated minimum has mass two thirds even when the maximum is its adjacent floating-point value.
examples: |
  x <- c(-4, -1, -.5, -.2, 0, .2, .5, 1, 4)
  mlnig(x)
---

The normal inverse Gaussian is a normal variance-mean mixture that allows different rates of exponential tempering in its two tails. At the skew-Cauchy corner, tempering disappears on one side.

## Details

The tilt maximizer is explicit because its score is strictly decreasing.
With scale held, location fits can have separated maxima, including a
reflection pair on symmetric data. The search compares locally refined
candidates from multiple starts. A finite fit has unknown cardinality and
its accuracy is local to the selected maximum. The check uses observation
scale for location and inverse observation scale for the signed tilt.
The two inverse Gaussian faces use distance into the support measured
from their reported threshold. The sign of this distance is determined
by the model name. The global comparison with the finite parameter
region remains open. The atom criteria and oriented profiles follow from
the same likelihood analysis. [Derivation](../../../../../dev/research/evaluations/2026-11-30-nig-math-report.md)

## Quantiles near zero

A quantile close to zero can be poorly conditioned on the observation scale.
The inverse also accepts a bracket point when its probability, including
the numerical error allowance, is within relative $10^{-12}$ on the supplied
tail and scale. An interior inverse can return NaN if neither the observation
bracket nor the probability comparison establishes accuracy, for example
when the available floating-point values straddle a steep crossing.
