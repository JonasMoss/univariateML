---
id: pgw
name: Power generalized Weibull
summary: A lifetime model with separate shape parameters for the early and late hazard.
holds: []
regularity: []
fit:
  method: profile-search
  certified: partial
  note: >-
    pgw/conditional.hpp uses strict conditional concavity. pgw/search.hpp
    compares stationary profile values with both optimized boundary laws.
    A locally accurate estimate can survive an incomplete global comparison.
support: {type: real, lower: 0, upper: inf, closed: [true, false]}
params:
- {name: scale, symbol: a, role: scale, domain: '(0, inf)', simulate: 2, kind: regular}
- {name: shape, symbol: b, role: shape, domain: '(0, inf)', simulate: 1.5, kind: regular}
- {name: exponent, symbol: c, role: shape, domain: '(0, inf)', simulate: 2.5, kind: regular}
r:
  density: dpgw
  sampler: rpgw
  control:
    scale: Positive lifetime scale to hold fixed, or NULL to estimate.
    shape: Positive Weibull shape to hold fixed, or NULL to estimate.
    exponent: Positive power in the cumulative hazard to hold fixed, or NULL to estimate.
    tol: Requested relative accuracy in each estimated coefficient.
    iterlim: Limit of min(iterlim, 100000) iterations per solve and 128 times this many certificate evaluations.
log_density: 'log(shape) + log(exponent) - log(x) + shape*log(x/scale) + (exponent-1)*log(1+(x/scale)**shape) - ((1+(x/scale)**shape)**exponent-1)'
inference_numeric:
- regime: finite positive interior
  available: false
  condition: 'Finite positive scale, shape and exponent with any nonempty free subset.'
  reason: 'Finite positive models have nonsingular information. Numerical covariance and the derivatives needed for inference have not been validated.'
  classification: 'dev/research/evaluations/2026-11-11-pgw-theory-report.md#interior-inference'
classification: specialist
classification_reason: Flexible positive lifetime model with distinct early and late hazard powers.
group: gamma and Weibull
construction: [generalisation]
areas: [reliability and survival]
limits:
# Keep the two reviewed path numbers stable in the existence and pointwise tables.
- name: power-transformed Gompertz
  status: PowerGompertzBoundary
  message: power-transformed Gompertz
  detect: 'Scale and exponent are free and the optimized limit wins strictly, including constant data at fixed shape'
  detect_firmness: proved
  detect_proof: ["dev/research/evaluations/2026-11-25-pgw-math-report.md#gompertz-decisions-and-the-finite-critical-list"]
  firmness: proved
  when: '$c\to\infty$, $a=s c^{1/b}$, with $b,s>0$ fixed: $H(x)\to\exp\{(x/s)^b\}-1$.'
  proof: ["dev/research/evaluations/2026-11-25-pgw-math-report.md#bounds-and-exhaustive-competitive-escapes"]
- name: lower-threshold conditional Weibull
  status: ThresholdBoundary
  message: lower-threshold conditional Weibull
  detect: 'Both shapes are free and the optimized threshold strictly wins. At a held threshold equal to the sample minimum each tied observation contributes a factor of one half'
  detect_firmness: proved
  detect_proof: ["dev/research/evaluations/2026-11-25-pgw-math-report.md#threshold-decisions-and-the-tail-cutoff"]
  firmness: proved
  when: '$a=s$, $b\to\infty$, $c=k/b$, with $s,k>0$ fixed: $H(x)\to0$ below $s$ and $(x/s)^k-1$ above $s$.'
  proof: ["dev/research/evaluations/2026-11-25-pgw-math-report.md#bounds-and-exhaustive-competitive-escapes"]
- name: unbounded concentration
  kind: nonexistence
  status: Unbounded
  message: unbounded
  firmness: proved
  detect_firmness: proved
  when: 'The shape tends to infinity and the density concentrates at a common observation'
  detect: 'The sample is constant, shape is free, and either scale is free, scale equals the observation or the free exponent can compensate for a larger held scale'
  proof: ["dev/research/evaluations/2026-11-11-pgw-theory-report.md#constant-data-and-all-hold-subsets"]
  detect_proof: ["dev/research/evaluations/2026-11-25-pgw-math-report.md#attainment-by-held-coefficients"]
relations: {}

existence:
  uniqueness: unknown
  statement: >-
    For positive data, holding all three coefficients gives evaluation. With
    two held, exponent and scale estimation are unique. Shape estimation
    is unique except for a sample constant at the held scale, where the
    likelihood is unbounded. At held exponent the joint fit is unique
    exactly for nonconstant data, with divergence on constants. With only
    scale held, nonconstant data attain exactly when that scale exceeds the
    sample minimum. At equality the threshold limit incurs a factor $2^{-m}$
    for $m$ tied minima. Constant data at or below held scale are unbounded;
    constants above it select the threshold. At held shape, constant data
    select the Gompertz face. Nonconstant data attain exactly when a retained
    stationary value at least equals that face; the face strictly wins when
    $(x_{\min}/x_{\max})^b\ge1/2$, where $b$ is the held shape. All-free
    constant samples are unbounded. Other all-free samples attain exactly
    when a retained stationary value ties or exceeds both optimized faces.
  reason: >-
    Log-scale compactness bounds exhaust competitive nonconstant escapes in
    the threshold and power-transformed Gompertz charts. Their tail cutoffs
    reduce the exact comparison to finitely many stationary profile values.
  equivariance:
    group: power-scale
    map: {scale: "A*scale**B", shape: "shape/B"}
    evidence: 'Under $x\mapsto A x^B$ for positive $A,B$, the standardized power and the cumulative hazard stay fixed. The density gains exactly the reciprocal Jacobian.'
  two_point:
    outcome: limit
    evidence: 'For two distinct observations the lower-threshold conditional Weibull strictly dominates every finite fit and the Gompertz face by the log-slope comparison in the attainment proof.'
references:
- "Burke, K., Jones, M. C. and Noufaily, A. (2019). arXiv:1901.03212. Adapted power generalized Weibull model."
key_references: [1]
examples: |
  x <- c(1, 2, 4, 4, 4, 8)
  mlpgw(x)
  mlpgw(x, exponent = 1)
---

The ordinary power generalized Weibull has cumulative hazard
$H(x)=\{1+(x/a)^b\}^c-1$ and survival $\exp\{-H(x)\}$.
It is distinct from the adapted power generalized Weibull.

## Details

The positive coefficients are scale $a$, shape $b$ and exponent $c$.
The hazard is proportional to $x^{b-1}$ near zero and to $x^{bc-1}$ in
the upper tail. Holding the exponent at one gives the Weibull model.
Holding both shape and exponent at one gives an exponential with rate $1/a$.

Fitting requires finite, strictly positive observations. Any subset of
the coefficients can be held fixed. At fixed exponent the log likelihood
is strictly concave in the shape and the offset of the log observations.
When exponent is free the fitter compares the resulting profile peaks
with two limiting likelihoods. A fit with incomplete global comparisons
carries a false certification flag.

If the shape tends to infinity with the product $bc$ fixed, the limit
is a Weibull conditioned on exceeding its own scale. When scale is
held at the sample minimum, the limiting likelihood includes a factor
of one half for each observation there. If exponent tends to infinity
with $a/c^{1/b}$ fixed, the limit is a power-transformed Gompertz model.
Neither limiting fit can be replaced by an unrestricted fit of its
parent family.

## See also

[mlweibull()], [mlexpweibull()], [mlexp()]

## d/p/q/r

The support includes zero. Density there is infinite for $b<1$, equals
$c/a$ for $b=1$ and vanishes for $b>1$.

## Correct rounding research

The [Weibull extensions pilot](../../../../../dev/validation/rounding/native/weibullextra64.md)
fits scale and shape at held exponent or any single free coefficient
for [#90](https://github.com/JonasMoss/univariateML/issues/90).

## Numerical domain

Quantiles conservatively return NaN when the computed
$|\log((x/a)^b)|<0.2$ and $b<10^{-4}$. In this inverse-cancellation
region, rounding in the near-unit power can be amplified beyond the
quantile accuracy contract by division by the small shape. Rounded zero or
infinity is still returned when both sides of a $10^{-12}$ absolute margin
in the log power imply that same endpoint. Upper log probabilities equal to
$1-2^c$ for integer
$c\le53$ return the exact scale. The inverse sampler inherits unresolved
quantile failures.

### Quantile arithmetic (2026-12-22)

With $h=-\log S$ and $v=\log(1+h)/c$, the quantile is $a(e^v-1)^{1/b}$. The logarithm of the power is formed in two words. The refusal region above is unchanged.

## Boundary laws

The power-transformed Gompertz boundary at $b=1$ has Gompertz rate and
shape both $1/s$. An unrestricted Gompertz fit adds a degree of freedom.
The threshold boundary is Weibull conditioned on exceeding its own scale,
not an unrestricted truncated Weibull.
The pointwise endpoint density depends on the path to this law.
The fitter reports the winning limit and its optimized coefficients in the shared outcome format. The [attainment proof](../../../../../dev/research/evaluations/2026-11-25-pgw-math-report.md#bounds-and-exhaustive-competitive-escapes) exhausts the competitive nonconstant escapes.


## Fitting evidence

The [profile search note](../../../../../dev/research/evaluations/2026-12-28-pgw-fit.md)
derives the cutoffs and likelihood bounds, describes the numerical certificate
and gives reproducible checks. Exact ties and degenerate scores can leave the
global comparison unresolved. Standard errors are unavailable pending numerical
validation of the information calculation.
