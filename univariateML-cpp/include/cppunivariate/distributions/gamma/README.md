---
id: gamma
inference_numeric:
  - regime: interior
    available: true
    condition: "shape > 0 and scale > 0 finite; shape and/or scale free"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
  - regime: boundary or limit
    available: false
    condition: "shape or scale at a boundary or limit"
    reason: "gamma boundary and limit models are outside the interior derivative regime"
    classification: "dev/roadmap/2026-10-30-inference-and-dqm.md#standard-models"
regularity: []
name: Gamma
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape
  symbol: 'k'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: '\theta'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
r:
  density: core_dgamma
  sampler: stats::rgamma
  control:
    shape: Optional held shape; NULL estimates it.
    scale: Optional held scale; NULL estimates it.
    tol: "Requested relative accuracy of the shape (default 1e-10); the scale follows in closed form."
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations."
log_density: -shape*log(scale) - loggamma(shape) + (shape - 1)*log(x) - x/scale
references:
  - "Choi, S. C, and R. Wette. \"Maximum likelihood estimation of the parameters of the gamma distribution and their bias.\" Technometrics 11.4 (1969): 683-690. doi:10.1080/00401706.1969.10490731."
  - "Johnson, N. L., Kotz, S. and Balakrishnan, N. (1994) Continuous Univariate Distributions, Volume 1, Chapter 17. Wiley, New York."
examples: |
  x <- datasets::precip
  mlgamma(x)

summary: The gamma distribution models positive measurements with separate shape and scale coefficients.
classification: classical
classification_reason: A standard model for positive waiting times and skewed measurements with a power-law onset.
aliases: []
key_references:
- 1
- 2
limits:
- name: unbounded likelihood
  firmness: proved
  when: The free shape tends to infinity while scale tends to zero at fixed mean
  detect: all observations are equal and both shape and scale are free
  status: Degenerate
  message: does not exist
  kind: nonexistence
  detect_firmness: proved
  proof: ["UnivariateML.Gamma.constant_unbounded"]
  detect_proof: ["UnivariateML.Gamma.constant_unbounded"]
group: gamma and Weibull
construction:
- base
relations:
  special_case_of:
  - family: trgamma
    at:
      shape1: shape
      shape2: 1
      scale: scale
  transform_of:
  - family: naka
    at:
      shape: shape
      scale: shape*scale
    transform: power
    power: 0.5
fit:
  method: scalar-solve
  certified: 'yes'
  note: 'gamma/README.md, Details; gamma/mle.hpp (public fitter and held overloads); gamma/test.cpp: Gamma shape
    has a unique monotone digamma equation; scale is analytic, with bracketed fallback and held-coordinate solves.
    Transformation preserves the maximum.'
areas:
- reliability and survival
- waiting times and queues
existence:
  uniqueness: proved
  statement: >-
    With $k$ and $\theta$ free, the MLE exists if and only if the
    observations are not all equal, and it is then unique. With $k$ or
    $\theta$ held, it exists and is unique for every positive sample.
  reason: >-
    The gamma family is a regular exponential family with sufficient
    statistic $(\log x, x)$ and natural parameter $(k, -1/\theta)$, a
    one-to-one reparameterization. The log-likelihood is strictly concave in
    the natural parameter, so it has at most one maximizer. A maximizer
    exists exactly when the mean sufficient statistic lies in the interior of
    its convex support, here $\overline{\log x} < \log \bar x$, which holds by
    Jensen's inequality unless all observations are equal. Holding one
    coefficient leaves a concave one-dimensional slice whose score changes
    sign for every positive sample.
---

The gamma distribution models positive measurements and waiting times.

## d/p/q/r

### Concentrating log density

For large shape, a log-gamma subtraction can lose the entire finite density near the mode. The density separates its Stirling normalizer from the nonnegative deviance k*(u-log1p(u)). Binary mantissas and an FMA residual retain the exact scale-times-shape center without overflow or subnormal product loss; the finite Taylor polynomial preserves k*u^2 even when u^2 underflows. The omitted Stirling term is below 3e-17 at the regime boundary.

For shape at least 16, probabilities integrate the centered log-gamma density with the bounded Simpson and log-concave tangent construction also used by the Prentice family. The exact binary64 scale-times-shape center is retained before standardization. The smaller-shape path passes a representable unit-scale argument directly to the gamma backend instead of exponentiating its logarithm. A small FMA division residual is transported through the density; above 1e-7 the upper tail moves by its hazard instead, at quotients beyond 1e6, and the remaining unresolved region returns NaN. A subnormal quotient enters by its logarithm alone. Far from the mode, an explicit log-concave Laplace bound controls the tail remainder by 1e-12. Exhausted series or continued fractions also return NaN.

The inverse solves for the logarithm of the unit-scale quantile and keeps it in two words, because exponentiating a one-word logarithm $L$ costs about $|L|/2$ ulps. The method depends on where the quantile $x$ lies.

- $x\le8$: the alternating series for $P(a,x)$, solved for $\log x$ in a form that keeps relative accuracy as the shape tends to zero.
- $x>8$ and shape below $10^5$: the positive series for $P$, or the continued fraction for $Q$.
- Shape at least $10^5$: the centered log-gamma integral, on ten-point Gauss panels.

Newton's method runs in double precision and is monotone after at most one step, because log G has a log-concave density. One last step evaluates the residual of the log tail with two-word logarithms and the caller's own probability. An unresolved solve returns NaN. The code is `special/gamma_inverse.hpp`; the inverse gamma, loggamma, transformed gamma, inverse transformed gamma, Nakagami and Prentice inverses share it.

## Details

At fixed gamma shape the log-data location criterion is strictly concave. The physical standard gamma density is log-concave when shape is at least one. [Proof](../../../../../dev/research/evaluations/2026-11-25-transfer-math-report.md#appendix-dossier-ready-existence-and-uniqueness-text).

The [positive-family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-positive.md) gives the boundary arguments and their held-parameter conditions.

2026-10-30 (TASK-125): when the held-shape total overflows, the scale is computed from the mean accumulated as `sum(x/n)`, and the likelihood penalty as `sum(x/scale)`. The existing held-shape overflow test checks the result; it is not an error bound for arbitrary sample sizes.

Holding either shape or scale gives a unique finite fit for any positive sample, including constant data. With both free, constant data have unbounded likelihood.

With both coefficients free, profiling scale gives the shape score
$\log(k)-\psi(k)=\log(\bar x)-\overline{\log x}$. Its unique positive
root is sought by Newton iteration; near ties or after Newton failure the
implementation uses a geometrically bisected shape bracket. The bracket follows
digamma bounds, and an exhausted bracket search reports failure. With
shape held, scale is analytic; with scale held, the monotone digamma
equation is bisected. This establishes uniqueness of the mathematical
solution, subject to floating-point and solver tolerances.

With both coefficients free the shape is scale-free, and the scale is
$\bar x/k$. Its MLE can lie below binary64 resolution: on $(1,2,3)$ times
the smallest subnormal it is $0.372$ of that number and rounds to zero.
Such a fit stops with `TransformFailure` and a tolerance detail giving the
attainable relative accuracy; a scale above the binary64 range stops with
`TransformFailure` alone. A subnormal sample mean is itself a rounded
multiple of the smallest subnormal, so the shape score then comes from
relative deviations.

The concentrated-shape bracket reports a relative radius that adds Jensen-gap and digamma-score rounding over the log-shape slope, with a margin for reconstructing the shape.

## Decision history

The historical Newton initialization and absolute step tolerance were kept
for compatibility with dependent fits and goldens. The near-tie fallback
addresses cancellation in the score and likelihood; see `mle.hpp`, family
tests and `dev/research/evaluations/2026-10-29-p0-positive.md`. On 2026-10-30
commit `cd3993d` changed the reported coefficient from rate to scale;
the rate remains an internal calculation. The original reason for the
empirical initialization constants is unknown; historical source or an
independent comparison of starts would settle it.

### Diagnostic status contract (2026-10-31)

Empty or invalid input carries a non-success status. Degenerate samples depend
on which coefficients are free; delegate failures survive transformations.
See the [shared diagnostic contract](../../../../../dev/validation/diagnostics.md)
and the appended TASK-132 cases in `test.cpp` for the validation scope.

For highly concentrated samples, rounding the returned scale can move the gamma center appreciably relative to its width. The exact-scale profile likelihood then differs from the likelihood at the returned binary64 law; density evaluation at that law is the reported quantity. The [120-digit comparison](../../../../../dev/research/evaluations/2026-11-14-core5b-d-data/reference.json) includes adjacent observations and a large offset.

The [binary64 verification experiment](../../../../../dev/validation/rounding/transformed.md)
checks both free coefficients and each one-held fit.

The [binary64 research pilot](../../../../../dev/validation/rounding/native/gamma64.md)
checks joint and single-hold fits in Lean, including rounding of the
public coefficients and overflow.
