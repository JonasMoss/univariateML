---
id: gh
name: Generalized hyperbolic
summary: A normal variance-mean mixture with a generalized inverse Gaussian mixing law.
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: lambda, symbol: '\lambda', role: shape, domain: '(-inf, inf)', simulate: 2, kind: regular}
- {name: alpha, symbol: '\alpha', role: shape, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: beta, symbol: '\beta', role: skewness, domain: '(-alpha, alpha)', simulate: 0.6, kind: regular}
- {name: delta, symbol: '\delta', role: scale, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
r:
  density: dgh
  sampler: rgh
  control:
    lambda: Optional held index. The unrestricted likelihood is unbounded. Holding the index at 1 gives the classical hyperbolic law.
    alpha: Optional held positive tail coefficient.
    beta: Optional held tilt with absolute value below alpha.
    delta: Optional held positive scale.
    mu: Optional held location.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum steps per solve, capped at 100000.
fit_args: {lambda: 2}
log_density: 'lambda*(log((alpha-beta)*(alpha+beta))/2-log(delta))-log(besselk(lambda,delta*sqrt((alpha-beta)*(alpha+beta))))-log(2*pi)/2+beta*(x-mu)+(lambda-1/2)*(log(delta**2+(x-mu)**2)/2-log(alpha))+log(besselk(lambda-1/2,alpha*sqrt(delta**2+(x-mu)**2)))'
inference_numeric:
- regime: finite interior
  condition: 'Finite coefficients with positive delta and alpha greater than the absolute tilt.'
  available: false
  reason: 'Conditional numerical covariance has not been validated. An unrestricted maximum does not exist.'
  classification: 'dev/research/evaluations/2026-12-28-gh.md#conditional-curvature'
regularity: []
classification: specialist
classification_reason: The generalized hyperbolic family models skew and tail behaviour of financial returns.
group: normal convolutions
construction: [compounding, generalisation]
areas: [finance, actuarial]
relations: {}
holds:
- {held: [], status: no-mle, reason: 'The generalized hyperbolic likelihood is unbounded.'}
- {held: [alpha], status: no-mle, reason: 'The generalized hyperbolic likelihood is unbounded.'}
- {held: [beta], status: no-mle, reason: 'The generalized hyperbolic likelihood is unbounded.'}
- {held: [alpha, beta], status: no-mle, reason: 'The generalized hyperbolic likelihood is unbounded.'}
fit:
  method: multistart
  certified: partial
  note: >-
    All-free fits have unbounded likelihood. Fixed-index reductions retain the
    subfamily decision. The tilt-only fit is strictly concave. Other interior
    fits use conditional GIG moments and report local solutions without global certification.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: A density spike at an observed location dominates the remaining sample factors.
  detect: >-
    With free scale and location a free index or an index from zero through
    one half gives divergence. The same holds at a fixed observed location.
    Negative indices admit a multiplicity test. Constant data admit additional concentration paths.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-gh.md#the-spike']
  detect_proof: ['dev/research/evaluations/2026-12-28-gh.md#the-spike']
- name: held-index subfamily boundary
  status: Limit
  message: subfamily limit
  when: Holding the index at one or minus one half retains the limiting laws of the corresponding subfamily.
  detect: Use the hyperbolic or normal inverse Gaussian boundary comparison and retain its certification.
  firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-gh.md#conditional-curvature']
  detect_firmness: numerical
existence:
  uniqueness: unknown
  statement: >-
    Every nonempty finite sample has unbounded unrestricted likelihood.
    Holding the two tail coefficients alone does not prevent this. At fixed
    index one and minus one half the classical hyperbolic and normal inverse
    Gaussian results apply. With only tilt free an interior solution is unique.
    Other conditional fits need separate boundary comparisons.
  reason: >-
    As the scale decreases to zero with the location at an observation and
    the index strictly between zero and one half, a singular variance-gamma
    density emerges. No other data factor tends to zero.
  equivariance:
    group: affine
    map: {alpha: 'alpha/B', beta: 'beta/B', delta: 'B*delta', mu: 'A+B*mu'}
    evidence: The mixing variance scales by the square of the multiplier and the conditional normal mean transforms affinely.
references:
- 'Barndorff-Nielsen, O. (1977). Exponentially decreasing distributions for the logarithm of particle size. Proceedings of the Royal Society of London A, 353, 401–419.'
key_references: [1]
examples: |
  x <- c(-3, -1, 0, 0.25, 1, 2, 6)
  mlgh(x, lambda = 2, alpha = 2, delta = 1, mu = 0)
  mlgh(x, lambda = 1, delta = 1, mu = 0)
---

The generalized hyperbolic distribution has a real index and location,
a positive scale and tail coefficient, and a tilt strictly between the
negative and positive tail coefficient.

## Details

There is no unrestricted maximum likelihood estimate for any nonempty
sample. Choose holds that reflect the model of interest. Holding the
index at one gives the classical hyperbolic law. Holding it at minus
one half gives the normal inverse Gaussian law. The corresponding
fitters supply the estimates and limit decisions in these cases.

For the other conditional fits a finite local solution can be returned
without a global certificate. A small Newton correction and positive
definite observed information check local accuracy. Some samples lead
to unresolved boundary comparisons or iteration failures.

## Probability calculations

Let $W$ have the generalized inverse Gaussian law with parameters
$(\lambda,\delta^2,\alpha^2-\beta^2)$. Given $W$, the law is normal
with mean $\mu+\beta W$ and variance $W$. Independent draws use this
representation. Density and tail integration take place on the log
variance scale. Where the conditional normal probability is small,
absorbing its Gaussian factor into a second mixing density avoids
underflow. Quantiles invert the log tails with a bracketed Newton solve.
