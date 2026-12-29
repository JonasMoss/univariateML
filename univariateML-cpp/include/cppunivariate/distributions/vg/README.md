---
id: vg
name: Variance-gamma
summary: A normal variance-mean mixture with a gamma mixing law.
support: {type: real, lower: -inf, upper: inf, closed: [false, false]}
params:
- {name: lambda, symbol: '\lambda', role: shape, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: alpha, symbol: '\alpha', role: shape, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: beta, symbol: '\beta', role: skewness, domain: '(-alpha, alpha)', simulate: 0.6, kind: regular}
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
r:
  density: dvg
  sampler: rvg
  control:
    lambda: Optional held index. The unrestricted likelihood is unbounded. The index must be positive. At 1 the law is asymmetric Laplace.
    alpha: Optional held positive tail coefficient.
    beta: Optional held tilt with absolute value below alpha.
    mu: Optional held location.
    tol: Requested relative coefficient accuracy.
    iterlim: Maximum steps per solve, capped at 100000.
fit_args: {lambda: 2}
log_density: 'lambda*log((alpha-beta)*(alpha+beta)/2)-loggamma(lambda)-log(2*pi)/2+beta*(x-mu)+Piecewise((oo, And(Eq(x,mu), lambda <= 1/2)), (loggamma(lambda-1/2)+(lambda-1/2)*log(2/alpha**2), Eq(x,mu)), (log(2)+(lambda-1/2)*(log((x-mu)**2)/2-log(alpha))+log(besselk(lambda-1/2,alpha*sqrt((x-mu)**2))), True))'
inference_numeric:
- regime: finite interior
  condition: 'Finite coefficients with positive lambda and alpha greater than the absolute tilt.'
  available: false
  reason: 'Conditional numerical covariance has not been validated. An unrestricted maximum does not exist.'
  classification: 'dev/research/evaluations/2026-12-28-vg.md#conditional-curvature'
regularity:
- regime: variance-gamma location cusp
  when: "free(mu) && lambda > 1/2 && lambda <= 3/4"
  reason: The Fisher information for a free location is infinite at this index.
  source: "dev/research/evaluations/2026-12-29-geometry-checks.md#variance-gamma"
classification: specialist
classification_reason: The variance-gamma family models skew and tail behaviour of financial returns.
group: normal convolutions
construction: [compounding, generalisation]
areas: [finance, actuarial]
relations: {}
holds:
- {held: [], status: no-mle, reason: 'The variance-gamma likelihood is unbounded.'}
- {held: [alpha], status: no-mle, reason: 'The variance-gamma likelihood is unbounded.'}
- {held: [beta], status: no-mle, reason: 'The variance-gamma likelihood is unbounded.'}
- {held: [alpha, beta], status: no-mle, reason: 'The variance-gamma likelihood is unbounded.'}
fit:
  method: multistart
  certified: partial
  note: >-
    The unrestricted likelihood is unbounded. The tilt-only root and the
    fixed-rate Laplace location interval are exact reductions. Other conditional
    fits use gamma and GIG moments and report numerical candidates explicitly.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: An observation coincides with a singular location, or a constant sample can be concentrated there.
  detect: >-
    A free index or an index at most one half permits a spike at an observation.
    A free tail coefficient permits concentration at a constant sample
    equal to the location. If the index and both rates are free, constant
    data permit concentration even with the location held elsewhere.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-vg.md#the-spike']
  detect_proof: ['dev/research/evaluations/2026-12-28-vg.md#the-spike']
existence:
  uniqueness: unknown
  statement: >-
    There is no unrestricted maximum for a nonempty sample. Conditional
    cases include a unique tilt-only solution and potentially nonunique
    location estimates at index one.
  reason: >-
    A free location can equal any observation. At that location the gamma
    integral diverges when the index is at most one half.
  equivariance:
    group: affine
    map: {alpha: 'alpha/B', beta: 'beta/B', mu: 'A+B*mu'}
    evidence: The difference of gamma variables scales both rates inversely with the multiplier.
references:
- 'Madan, D. B. and Seneta, E. (1990). The variance gamma (V.G.) model for share market returns. Journal of Business, 63, 511–524.'
key_references: [1]
examples: |
  x <- c(-3, -1, 0, 0.25, 1, 2, 6)
  mlvg(x, lambda = 2, alpha = 2, mu = 0)
  mlvg(x, lambda = 1, beta = 0)
---

The variance-gamma distribution is the limit of the generalized hyperbolic
distribution as its scale tends to zero at positive index. The tail
coefficient must exceed the absolute tilt.

## Details

With all parameters free the likelihood is unbounded on every nonempty
sample. Conditioning on a positive index greater than one half avoids the
singularity. An index of one gives the asymmetric Laplace distribution,
which is symmetric Laplace at zero tilt with scale equal to the reciprocal
of the tail coefficient. At this index a location fit can have a whole
interval of maximizers. Other conditional fits may return a local estimate
without a global certificate or report an unresolved boundary comparison.

## Probability calculations

For positive index $\lambda$ let $W$ be gamma with shape $\lambda$ and
rate $(\alpha^2-\beta^2)/2$. Given $W$, the observation is normal with
mean $\mu+\beta W$ and variance $W$. Equivalently, subtract independent
gamma variables with shape $\lambda$ and rates $\alpha-\beta$ and
$\alpha+\beta$, then add $\mu$. The density at $\mu$ is infinite
when $\lambda\leq 1/2$. The distribution function remains continuous.
