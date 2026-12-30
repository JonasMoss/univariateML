---
id: powbend
name: Power-bend
summary: A discrete power law with an exponential cutoff and a zeta boundary.
support: {type: integer, lower: 1, upper: inf, closed: [true, false]}
params:
- {name: s, symbol: 's', role: shape, domain: '(-inf, inf)', simulate: -1, kind: regular}
- {name: omega, symbol: '\omega', role: rate, domain: '[0, inf)', simulate: 0.3, kind: regular}
r:
  density: dpowbend
  sampler: rpowbend
  control:
    s: Real power exponent to hold fixed, or NULL to estimate.
    omega: Nonnegative cutoff rate to hold fixed, or NULL to estimate. Zero requires s greater than one.
    tol: Relative coefficient accuracy, using a unit scale near zero.
    iterlim: Maximum steps per scalar solve, capped at 100000.
log_density: '-s*log(x)-omega*x-log(polylog(s,exp(-omega)))'
holds: []
inference_numeric:
- regime: all masks
  available: false
  condition: 'Finite exponent and admissible cutoff rate.'
  reason: The fitted model has no validated covariance implementation.
  classification: univariateML-cpp/include/cppunivariate/distributions/powbend/README.md#details
regularity:
- regime: zeta boundary
  when: 'free(omega) && omega == 0'
  reason: the fitted cutoff is on the edge of its parameter space
  source: univariateML-cpp/include/cppunivariate/distributions/powbend/README.md#details
classification: specialist
classification_reason: Used for positive abundance counts and truncated power-law frequencies.
group: discrete heavy-tailed
construction: [generalisation]
areas: [counts and ecology, rank-frequency]
relations: {}
fit:
  method: convex-solve
  certified: 'yes'
  note: >-
    Monotone conditional exponent and cutoff scores bracket the maximum.
    The one-sided mean test includes the proper zeta member.
limits:
- name: point mass
  status: PointMass
  message: point mass
  when: 'An exposing ray concentrates the distribution at one observed rank.'
  detect: 'All data coincide with both coefficients free, or all data equal one with a free coefficient.'
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/powbend/README.md#details']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/powbend/README.md#details']
- name: adjacent two-point law
  status: AdjacentLimit
  message: adjacent two-point
  when: 'The power tends to minus infinity while the cutoff preserves the two adjacent mass ratios.'
  detect: 'Both coefficients are free and exactly two adjacent ranks occur.'
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/powbend/README.md#details']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/powbend/README.md#details']
existence:
  uniqueness: proved
  statement: >-
    The unrestricted maximum exists exactly when the sample range is at
    least two. With a single free coefficient it exists unless all observations
    are one. Every attained maximum is unique.
  reason: >-
    The sufficient statistics are log rank and rank. Strict concavity gives
    uniqueness. An interior empirical statistic keeps maximizing sequences
    bounded, and the admissible zero-cutoff boundary includes the zeta law.
examples: |
  x <- c(1, 1, 2, 3, 4, 6, 9)
  mlpowbend(x)
  mlpowbend(x, s = 0)
---

Power-bend models positive integer frequencies with a power law at small ranks
and an exponential cutoff in the tail. It also permits a mode above one.

## Details

The weight at $k$ is $k^{-s}\exp(-\omega k)$. A positive cutoff permits every
real exponent. At $s=0$ this is a shifted geometric law. At $\omega=0$ it
is a proper zeta distribution precisely for $s>1$. The free cutoff is then
a boundary parameter, and the usual interior normal approximation can fail.

The statistics $(\log k,k)$ lie on a strictly convex curve. When the sample
range exceeds one, its average statistic is inside the polygon formed by
ranks from one through the sample maximum plus one. Indeed the lower edges
only join neighbours and the closing edge uses the extra rank. The support
function of this polygon exceeds the sample linear term by at least a
positive constant times the norm of the natural parameter. Hence the log
likelihood tends to minus infinity along every divergent sequence. At
a finite improper boundary the normalizer diverges by Fatou's lemma.
A maximum therefore exists. Strict convexity of the log normalizer gives
uniqueness because the statistics and the constant function are independent.

A single rank $k$ is exposed by $s=-t$ and $\omega=t/k$ as $t$ grows.
For neighbours $k,k+1$, choose $s=-t$ and
$\omega=t\log(1+1/k)-\log(n_{k+1}/n_k)$.
Only those two ranks survive and their probabilities tend to the empirical
frequencies. No finite member attains this unrestricted likelihood bound.
With one coefficient held, only the all-one sample can escape to a point
mass. The conditional log-rank mean decreases from infinity to zero as
the exponent increases through its admissible range. At fixed exponent
the mean decreases towards one as the cutoff increases.

At zero cutoff the fitted zeta exponent $s_0$ must exceed two for a finite
right score. The maximum stays there when
$\bar x\ge\zeta(s_0-1)/\zeta(s_0)$. An unresolved floating-point comparison
stops the fit. At positive cutoff the conditional exponent matches the mean
log rank. The profiled mean rank decreases strictly by the Schur complement
of the covariance of the statistics. Bounding both conditional solutions on
either side of the cutoff root brackets both coefficients.

For narrow samples at large counts the two statistics nearly coincide
after rescaling. With $b=\bar x$ the fit first tries Newton steps in the
equivalent coordinates $k-b$ and $b^2((k-b)/b-\log(k/b))$. The latter
is close to half the squared deviation. The covariance must be positive
definite and successive corrections must meet the requested accuracy
after conversion to both public coefficients.

For wide supports, the probability kernel sums polynomial expansions about
short blocks of consecutive ranks. It uses the exact discrete moments of
each block through degree 40 and sums directly near a sharp mode.
