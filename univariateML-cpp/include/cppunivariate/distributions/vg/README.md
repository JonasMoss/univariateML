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
    lambda: Optional positive index. Below 1 a free location and two free rates still give unbounded likelihood. At 1 the law is asymmetric Laplace.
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
    fixed-rate Laplace location interval are exact reductions. With alpha
    or beta held and index strictly between one half and one, equal counts
    at two values give one or two maximizing points. For free alpha a
    monotone score determines the shared optimum. One-sided
    gamma and exponential limits have exact tests below. Other conditional
    fits use gamma and GIG moments and report numerical candidates explicitly.
limits:
- kind: nonexistence
  name: unbounded likelihood
  status: Unbounded
  message: likelihood is unbounded
  when: A density pole, a one-sided gamma limit at a sample extreme or concentration on constant data makes the likelihood diverge.
  detect: >-
    A free index or an index at most one half permits a spike at an observation.
    Below index one, two free rates permit a spike at either sample extreme
    when location is free or held at that extreme.
    A free tail coefficient permits concentration at a constant sample
    equal to the location. If the index and both rates are free, constant
    data permit concentration even with the location held elsewhere.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-28-vg.md#the-spike', 'dev/research/evaluations/2026-12-29-vg-location.md#a-second-unbounded-likelihood']
  detect_proof: ['dev/research/evaluations/2026-12-28-vg.md#the-spike', 'dev/research/evaluations/2026-12-29-vg-location.md#a-second-unbounded-likelihood']
- name: translated or reflected gamma
  status: GammaLimit
  message: one-sided gamma limit
  when: One gamma rate tends to infinity with the other fixed and the index below one.
  detect: Both rate coefficients are free and the held location lies strictly outside the sample range.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-29-vg-location.md#fixed-index-closure-and-attainment']
  detect_proof: ['dev/research/evaluations/2026-12-29-vg-location.md#fixed-index-closure-and-attainment']
- name: translated or reflected exponential
  status: ExponentialLimit
  message: one-sided exponential limit
  when: At index one a single gamma rate tends to infinity with the other fixed.
  detect: >-
    Both rate coefficients are free. The held location leaves residuals
    of one sign with at least one nonzero value, or location is free
    and a nonconstant sample has an endpoint median.
  firmness: proved
  detect_firmness: proved
  proof: ['dev/research/evaluations/2026-12-29-vg-location.md#fixed-index-closure-and-attainment']
  detect_proof: ['dev/research/evaluations/2026-12-29-vg-location.md#fixed-index-closure-and-attainment']
existence:
  uniqueness: unknown
  statement: >-
    With free location, a free index or a held index at most one half gives
    unbounded likelihood. Between one half and one the likelihood is also
    unbounded when both rates are free. Holding alpha or beta in this range
    gives attainment for nonconstant data and a finite comparison at data
    points. At index one the location can have a maximizing interval.
  reason: >-
    A free location can equal any observation. At that location the gamma
    integral diverges when the index is at most one half. At higher indices
    below one a gamma rate can diverge at a sample extreme.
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
sample. Above index one half the central density is finite. Below index
one, letting one gamma rate tend to infinity can still make that density
diverge at a sample extreme when both rates are free. Holding alpha or
beta rules out this path. For an index strictly between one half and one
the location optimum must be an observation. There can be two separate
maximizing points. An index of one gives the asymmetric Laplace distribution,
which is symmetric Laplace at zero tilt with scale equal to the reciprocal
of the tail coefficient. At this index a location fit can have a whole
interval of maximizers. Other conditional fits may return a local estimate
without a global certificate or report an unresolved boundary comparison.

With both rate coefficients free and a held index below one, a location
held strictly outside the data range gives a finite supremum at a
translated or reflected gamma law. At index one the limit is exponential
and also applies at a held sample extreme on nonconstant data. With free
location at this index, a sample extreme that is a median gives the same
limit on nonconstant data. The limiting rate equals the index divided by
the mean absolute distance from the threshold.

## Comparison with limits

With both rate coefficients free and the index held above one, letting one
rate tend to infinity gives a gamma law with the same index as its shape and
a free threshold outside the data. This limit often wins in small samples. On
each side its threshold solves
$\bar y\,\overline{1/y}=\lambda/(\lambda-1)$ for the distances $y$ to the
threshold. The left side decreases strictly in the offset, so the root is
unique. With a free index and a held location the limits are an ordinary
gamma law on one side and a normal law. The
[closure of the model](../../../../../dev/research/evaluations/2026-12-29-vg-location.md#fixed-index-closure-and-attainment)
proves that this list is complete.

A finite fit must reach the best of these limits. If it does not, the fitter
searches again beside the limit when nearby finite laws improve it, and
otherwise reports the limit without a certificate. The uncertified part is
the search for a better finite fit.

## Probability calculations

For positive index $\lambda$ let $W$ be gamma with shape $\lambda$ and
rate $(\alpha^2-\beta^2)/2$. Given $W$, the observation is normal with
mean $\mu+\beta W$ and variance $W$. Equivalently, subtract independent
gamma variables with shape $\lambda$ and rates $\alpha-\beta$ and
$\alpha+\beta$, then add $\mu$. The density at $\mu$ is infinite
when $\lambda\leq 1/2$. The distribution function remains continuous.
