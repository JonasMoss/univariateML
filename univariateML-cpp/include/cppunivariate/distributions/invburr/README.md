---
id: invburr
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape1 > 0, shape2 > 0 and scale > 0; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity: []
name: Inverse Burr
support: {type: real, lower: 0, upper: inf, closed: [false, false]}
params:
- name: shape1
  symbol: 'k'
  role: shape
  domain: (0, inf)
  simulate: 1.0
  kind: regular
- name: shape2
  symbol: 'c'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: 's'
  role: scale
  domain: (0, inf)
  simulate: 1.0
  kind: regular
r:
  density: dinvburr
  sampler: rinvburr
  control:
    shape2: Known positive finite coefficient; NULL estimates it.
    shape1: Known positive finite coefficient; NULL estimates it.
    tol: Requested relative accuracy of every free coefficient.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
log_density: log(shape1) + log(shape2) - log(x) + shape2*log(scale/x) - (shape1+1)*log(1+(scale/x)**shape2)
limits:
  - name: unbounded likelihood
    firmness: proved
    when: The free power $c$ tends to infinity while the free scale follows a concentrating path at the common observation. With scale held, concentration is also possible at a common observation above $s$ by letting $k$ grow, or at $s$ itself.
    detect: All observations are equal and $c$ and $s$ are free. With $s$ held, $c$ is free and either every observation equals $s$, or both shapes are free and the common observation is above $s$.
    status: Unbounded
    message: unbounded
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  - model: invweibull
    firmness: proved
    fixed: [shape2]
    when: With $c$ held, $k$ tends to infinity and $s k^{1/c}$ stays at a positive inverse Weibull scale.
    detect: With only $c$ held, the signed Lomax cover can select the exponential limit on the rounded powered reciprocals. Selection on this mask carries a numerical grade because the cover lacks original-data enclosures.
    status: InvWeibullBoundary
    detect_firmness: numerical
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
    detect_proof: [UnivariateML.ShapeFacesInverseBurr.held_power_face]
  - model: 'invweibull'
    firmness: proved
    when: The shape $k$ tends to infinity while $s k^{1/c}$ tends to a positive inverse Weibull scale.
    detect: With all coefficients free, the reciprocal Burr certificate strictly excludes every finite competitor and the other face; unresolved comparisons retain a successful finite search as uncertified.
    status: 'InvWeibullBoundary'
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#face-comparisons-and-equality"]
  - model: 'power'
    firmness: proved
    when: The power $c$ tends to infinity while $kc$ tends to a positive power shape and $s$ stays at its endpoint.
    detect: With all coefficients free, the reciprocal Burr certificate strictly excludes every finite competitor and the other face; unresolved comparisons retain a successful finite search as uncertified.
    status: 'PowerBoundary'
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#face-comparisons-and-equality"]
  - model: 'power'
    firmness: proved
    fixed: [scale]
    when: The power $c$ tends to infinity while $kc$ tends to a positive power shape and $s$ stays at its endpoint.
    detect: Only scale is held and all observations are at most $s$. The all-equal-to-$s$ case has unbounded likelihood instead.
    status: 'AllLeOne'
    detect_firmness: proved
    proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
    detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
references:
- Shao, Q. (2004). Notes on maximum likelihood estimation for the three-parameter Burr XII distribution. Computational
  Statistics & Data Analysis 45, 675-687. doi:10.1016/S0167-9473(02)00367-5.
- Johnson, N. L., Kotz, S. and Balakrishnan, N. (1994). Continuous Univariate Distributions, Volume 1, Chapter 20.
  Wiley, New York.
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
holds: []
examples: |
  set.seed(1)
  x <- rml(200, mlinvburr())
  mlinvburr(x)

group: beta and generalised beta
construction:
- transformation
- generalisation
relations:
  transform_of:
  - family: burr
    transform: inverse
    at:
      shape1: shape1
      shape2: shape2
      scale: 1/scale
  - family: invpareto
    at:
      shape: shape1
      scale: scale**shape2
    transform: power
    power: shape2
  special_case_of:
  - family: gb2
    at:
      shape1: 1
      shape2: shape2
      shape3: shape1
      scale: scale
fit:
  method: delegation
  certified: partial
  note: 'Reciprocal Burr and Lomax fits transport the likelihood Jacobian, inverse-Weibull/power faces and per-fit certification flag. Raw log-ratio refinement checks the physical held-scale root; the held-first-shape location fit has its own flag.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model insurance loss severity with the reciprocal Burr tail pattern.
summary: Inverse Burr provides a model for insurance loss severity with the reciprocal Burr tail pattern.
aliases:
- "Burr type III"
- "Dagum"
- "Dagum type I"
- "beta-K"
- "three-parameter kappa"
key_references:
- 3
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, constant positive data have unbounded likelihood.
    For nonconstant data, the inverse Weibull and power limits can compete with finite
    fits. Each certified finite fit is unique and global for that sample;
    each accepted all-free limit is certified globally optimal. With only
    power held, a limit selected on rounded powered reciprocals carries a
    numerical grade. A universal joint sample
    criterion and universal joint uniqueness theorem are not established.
    With only scale $s$ held, a unique finite maximum exists for nonconstant data if some observation is
    above $s$. Constant data above $s$ have unbounded likelihood.
    If all observations are at most $s$, the supremum is on the
    power path, except that all observations equal to $s$ give unbounded likelihood.
    Holding $k$ gives a unique finite fit for nonconstant data, but constant data
    remain unbounded when $c$ and $s$ are free. Holding $c$ reduces existence to
    the Lomax criterion on $x_i^{-c}$, with a possible inverse Weibull limit.
    Holding both shapes gives a unique scale estimate for any positive sample.
    Holding $k$ and $s$ gives a unique finite $c$ estimate unless all observations
    equal $s$. Holding $c$ and $s$ gives a unique finite $k$ estimate.
    Holding all coefficients leaves likelihood evaluation.
  reason: >-
    Reciprocation transports the Burr arguments and changes likelihood only by a data-dependent Jacobian. With $k$ held, the log-data likelihood is strictly concave in
    $c$ and $c\log s$, with coercive profiles for nonconstant samples.
    With $c$ held, a power transformation gives a Lomax likelihood.
    With $s$ held, profiling $k$ gives a one-dimensional likelihood whose
    endpoints yield the stated existence and power conditions.
    The single-coordinate scores are strictly decreasing in suitable coordinates.
    The all-free search additionally certifies each accepted outcome through the reciprocal Burr certificate; a universal joint sample criterion remains unknown.
  equivariance:
    group: power-scale
    map: {shape2: "shape2/B", scale: "A*scale**B"}
    evidence: >-
      The density depends on $x$ only through
      $(x/\mathrm{scale})^{\mathrm{shape2}}$ and the factor $1/x$.
      dev/validation/equivariance.py checks the density identity at 24 seeded
      points on the dossier density (40 digits, largest relative difference
      below $10^{-39}$) and dpqr.hpp (binary64); SymPy did not simplify it
      within its guard.
---

The inverse Burr distribution is the distribution of the reciprocal of a Burr type XII variable. It models positive size and loss data.
The scale $s$ sets the measurement scale. The shapes $k$ and $c$ control the
lower and upper tails. The upper-tail exponent is $c$,
and the lower-tail power is $kc$.

## Details

With shape2 held, the [power path](../../../../../dev/research/evaluations/2026-12-16-pareto-peaks.md)
counts all maximizing fits. On $k$ distinct positive levels at most $k-1$
finite fits can win. This bound is sharp even with the limit tied.

All-free inverse Burr can also have two strict finite global maxima on exact real observations. Both limiting likelihoods are strictly below them. [Proof](../../../../../dev/research/evaluations/2026-11-25-burr2-math-report.md#two-finite-global-maximizers-above-both-faces).

Reciprocating the exact real held-power Burr sample, and inverting fitted scale, gives two distinct finite global maxima. The power hold can be any fixed positive value. [Proof](../../../../../dev/research/evaluations/2026-11-25-burr-math-report.md#held-power-has-an-exact-global-tie).

Fitting requires a nonempty positive finite sample. The
[family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md)
describes the limiting paths and the scope of the boundary comparisons.
The fit delegates to Burr on reciprocal observations, mapping a held scale to its reciprocal.

With only scale held at $s$ and nonconstant observations all at most $s$,
the supremum is the endpoint-$s$ power log-likelihood minus $Z\log 2$,
where $Z$ counts observations equal to $s$. This endpoint penalty must be
retained when comparing likelihoods. If every observation equals $s$, the
likelihood is unbounded. For nonconstant data, if any observation is above $s$, a finite maximum
exists and is unique by the reciprocal strict-concavity profile argument. Constant data above $s$
instead have unbounded likelihood: $k$ can grow as $c$ tends to infinity,
concentrating the distribution at that common value even with scale held.

The constant-sample concentrating path above a held scale is the reciprocal
of the path below a held Burr scale. The explicit profiled-density calculation
in the [Burr dossier](../burr/README.md) proves that its likelihood is unbounded.

Holding $c$ gives a Lomax likelihood on $x^{-c}$, whose exponential
limit becomes inverse Weibull with that power held. Its existence criterion is the
one in the [Lomax dossier](../lomax/README.md), applied to the transformed
observations. Holding $k$ instead gives a strictly concave log-data likelihood
in inverse spread and standardized location for nonconstant samples.
With $k$ and $s$ held, a free $c$ is unbounded only when every observation
equals $s$. Holding $c$ and $s$ leaves an explicit estimate of $k$.

## R notes

Supply `scale = s` to estimate only the shapes. The fixed-scale path reciprocates observations and scale, then delegates
to the certified Burr scalar profile, including its reciprocal Jacobian.
For held scale, the same Burr profile is evaluated with the log ratios
negated at the original held scale. Signed endpoint scores and the mapped
coefficient widths certify the bisected result at `tol`. Detected limits stop with
`mlinvweibull` or `mlpower`; unresolved Burr comparisons retain the converged finite search and transport
its `certified=false` flag through the reciprocal map.

## Correct rounding research

The [binary64 pilot](../../../../../dev/validation/rounding/native/burrrate64.md)
checks the first shape with scale and second shape fixed using Lean.
It runs separately from the installed fitter.

## Decision history

univariateML 1.x estimated only the shapes, with scale fixed at 1.
The current default also estimates scale. The fixed-scale limit retains
endpoint $s$, including the likelihood penalty at observations equal to it.

## Certified joint delegation (2026-11-04, TASK-116)

For $y_i=1/x_i$, $k$ and $c$ are unchanged and $s_x=1/s_y$.
The log likelihood is $\ell_x=\ell_y-2\sum_i\log x_i$; this additive,
parameter-independent Jacobian preserves strict comparisons and maximizers.
The Weibull face becomes inverse Weibull with shape $c$ and scale $1/s_y$;
the Pareto face becomes power with endpoint $1/\min y_i=\max x_i$ and
shape equal to the Pareto tail exponent. Boundary result fields carry the
transformed limiting scale and checked likelihood, with $k=\infty$ or
$(k,c)=(0,\infty)$ as sentinels, rather than finite Burr coefficients.
No secondary face optimizer can override the certificate.

The certificate is exact-arithmetic conditional on its computed comparisons,
with the practical floating-point margins and libm assumptions in the
[Burr dossier](../burr/README.md#details) and
[production certificate report](../../../../../dev/research/evaluations/2026-11-04-burr-port-report.md).
It is not an outward-rounded interval guarantee. Reciprocal or excess
observations must be representable in binary64; nonfinite transformed
coefficients or likelihoods cannot become successful fits. Ties (including
sign-uncertain seams), the `128 * min(iterlim, 100000)` profile budget and arithmetic failures have
separate diagnostics and never return unchecked estimates. Joint and held routes
preserve the delegate's per-fit certification flag. Held power inherits the Lomax certificate; held scale with both shapes free inherits the strict-concavity scalar certificate.
The general joint uniqueness theorem remains open; the certificate proves
uniqueness only for each certified finite sample.

This replaces the former multi-start/near-face comparison for the joint fit.
The [dependency report](../../../../../dev/research/evaluations/2026-11-04-burr-deps-report.md)
records transformation checks, unchanged goldens, timings and final validation.

The certified transformation rejects arithmetic overflow and any merging of
distinct observations into equal transformed values with `NumericalFailure`.
This prevents rounded transformations from supplying artificial constant-sample
or tied-endpoint certificates. Genuine data ties remain allowed.
The power-limit endpoint is taken from the original sample maximum, avoiding
a one-ulp support error from a reciprocal round trip. Its likelihood still
transports the certificate value with the data-only Jacobian.

When the observations lie within relative distance $10^{-6}$ of the first one,
rounding the reciprocals (about $10^{-16}$ per log) would change the
coefficients by more than the default tolerance, so the all-free certificate
works on $-\log x$ relative to an anchor and never forms $1/x$. Artificial
ties cannot arise there; the face likelihoods are evaluated at the returned
coefficients on the original sample.


The held-scale two-shape reduction now inherits the
[Burr scalar concavity certificate](../burr/README.md#held-scale-certificate-task-1164),
including strict endpoint score comparisons, coefficient accuracy checks,
practical floating-point margins and the delegate's uncertified fallback.
The certificate uses the original observations and negated log ratios.
It maps the Pareto face to a power face at the exact held scale, including
the endpoint penalty for observations tied with that scale.

Arithmetic that rounds a distinct observation onto a held scale stops numerically: reciprocation checks equality against the original scale, and threshold subtraction checks its error-free sum residual. This protects the exact endpoint classification and its tied-observation penalty.

With first shape held, the fitter instead works directly on negative centered
log ratios of the original observations. Strict concavity in power and power
times log scale gives a unique root without rounding reciprocals. Scale
restoration uses expm1, and its represented likelihood is checked against the
latent optimum.

The held-first-shape route retains finite estimates with an explicit uncertified
flag when the binary64 scale grid prevents transfer of its latent likelihood
certificate. The reported likelihood still evaluates the returned coefficients.

### Extreme d/p/q arithmetic

The inverse forms $-\log(e^{h/k}-1)/c$, with $h=-\log F$, in two words before one exponential. The shape1 = 1 inverse uses centered log odds. At the origin, a fused product-minus-one determines the endpoint exponent: a rounded shape product equal to one need not have an exact product equal to one.

For held power, the normalized inverse rate is
$r=(s/x_{\min})^c$. Its relative error contributes $1/c$ times as much to
the public scale error. The original log ratios retain the input spacings
before this map; a rounded reciprocal sample can otherwise perturb the
weak shape direction while preserving the parent's numerical convergence.

The [conditional binary64 experiment](../../../../../dev/validation/rounding/conditional.md)
covers holding `shape2` and `scale` to fit `shape1`.

### Held-shape rounding pilot

With shape1 held, the
[asymmetric logistic pilot](../../../../../dev/research/evaluations/2026-12-21-rounding-frontier/asymmetric.md)
proposes both shape2 and scale in C++ for nonconstant data strictly above
the threshold. For equal transformed shapes, the checker can pair log
excesses to certify symmetric two-level samples. The [held-shape stress test](../../../../../dev/validation/rounding/certificates/stress_shapes.md)
also exercises subdivision of the location interval at fixed precision.
For two distinct positive excesses in either order, a scalar score
bracket can certify the same two coefficients. With repeated levels the
checker counts the observations at each level and weights the two score
responses by twice their empirical frequencies. For general samples
the profile checker brackets log scale separately at each endpoint of
the proposed power interval. Opposite spread signs at the two location
roots bracket the fitted power. The
[extreme shape sweep](../../../../../dev/validation/rounding/certificates/stress_extreme.md)
covers all 252 requests across five families. Subtracting an observed
log excess preserves exact zeros at repeated pivots. The checker
bounds saturated responses by monotonicity. For very large equal
shapes it computes rational exponential bounds on the rectangle faces.
The [randomized sweep](../../../../../dev/validation/rounding/certificates/stress_random.md)
separates numerical disagreements, deferrals and Lean rejections.
For a tight cluster, the tail producer propagates log interval widths
through multiplication by the power before bounding each exponential.
The [follow-up](../../../../../dev/validation/rounding/certificates/stress_frontier.md)
tests three distinct levels with one observation repeated 62 times.
Comparing log scale with
binary64 limits can also certify scale overflow or rounding to +0
alongside the rounded power. For nonconstant samples a sufficiently
small held shape or narrow relative excess range can prove power
overflow at the unique maximum without a scale claim. The checker
also bounds reciprocal power by a weighted sum around a sample pivot.
This can prove overflow when the full log range is too wide.
A finer grid covers
adjacent observations even at extreme exponents. The checker can reduce
the input logs and restore the scale enclosure by an exact power of two
before testing the rounding cell. Use the words
only after Lean accepts their U1 certificate. With finite data and
valid holds, a nonpositive excess gives a verified `invalid` outcome
under the strict fitting contract. Constant positive excesses give
a verified `unbounded` outcome.
The installed fitter keeps its existing accuracy contract.
