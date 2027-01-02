---
id: pareto4
inference_numeric:
  - regime: primary interior
    available: true
    condition: "finite shape1 > 0, shape2 > 0, scale > 0 and min; min held; any regular subset free"
    classification: "dev/research/evaluations/2026-10-31-inference-1-report.md#family-by-family-classification"
regularity:
  - regime: min at a positive-density edge
    when: "free(min) && shape2 == 1"
    affects: [min]
    reason: "refits never pass the observed extreme, so the percentile interval excludes the true endpoint almost surely"
    source: "dev/research/asymptotics-coverage/coverage.csv"
  - regime: min with edge exponent at most two
    when: "free(min) && shape2 <= 2 && shape2 != 1"
    affects: [min]
    reason: "the density does not vanish fast enough at the free endpoint for a root-n normal estimate"
    source: "dev/research/asymptotics-coverage/coverage.csv"
name: Pareto type IV
support: {type: real, lower: "min", upper: "inf", closed: [true, false], endpoint_log_density: {lower: "if (shape2 < 1) Inf else if (shape2 > 1) -Inf else log(shape1) - log(scale)"}}
params:
- name: shape1
  symbol: '\alpha'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: shape2
  symbol: '\gamma'
  role: shape
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: scale
  symbol: '\sigma'
  role: scale
  domain: (0, inf)
  simulate: 1
  kind: regular
- name: min
  symbol: '\mu'
  role: lower endpoint
  domain: (-inf, inf)
  simulate: 0
  advice: 'The fully free likelihood is unbounded. Omitting min is not supported. Supply a finite threshold to hold it or NULL to estimate it.'
  kind: threshold
r:
  density: dpareto4
  sampler: rpareto4
  control:
    min: Finite lower endpoint to hold, or NULL to leave it free.
    tol: Delegate fitting tolerance.
    iterlim: "Work limit per solve: 1 * min(iterlim, 100000) solver iterations; per certificate: 128 * min(iterlim, 100000) certificate evaluations."
    shape1: Known positive finite coefficient; NULL estimates it.
    shape2: Known positive finite coefficient; NULL estimates it.
log_density: log(shape1) + log(shape2) - log((x-min)) - shape2*log(scale/(x-min)) - (shape1+1)*log(1+((x-min)/scale)**shape2)
limits:
- firmness: proved
  kind: nonexistence
  name: free-threshold unbounded likelihood
  status: Unbounded
  when: 'min is free and (shape2 is free or below 1, or both shape1 and scale are free).'
  detect: 'Every nonempty finite sample; endpoint spikes or a simultaneous shape1/scale collapse give an unbounded likelihood.'
  message: 'likelihood is unbounded'
  detect_firmness: proved
  proof: ["univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md#details"]
  detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md#details"]
- name: unbounded likelihood
  firmness: proved
  when: A free power $\gamma$ tends to infinity while the other free coefficients concentrate the excess distribution at its common observed value.
  detect: With threshold held, the excesses are constant and the held coefficients permit concentration. In particular, this occurs with both shapes and scale free.
  status: Unbounded
  message: unbounded
  detect_firmness: proved
  proof: ["univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md#details"]
  detect_proof: ["univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md#details"]
  fixed: [min]
- when: The shape $\alpha$ tends to infinity with $\gamma$ fixed and $\sigma\alpha^{-1/\gamma}$ fixed at a positive scale.
  firmness: proved
  detect: With all regular coefficients free, a strict Burr envelope on the original log excesses selects this face and its reported coefficients reproduce the face height. With power held, use the strict Lomax comparison. A comparison on rounded excesses alone reports an uncertified limit.
  status: WeibullBoundary
  name: shifted weibull; subtract min before fitting
  detect_firmness: proved
  detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  fixed: [min]
- when: The power $\gamma$ tends to infinity with $\alpha\gamma$ fixed at a positive tail exponent and $\sigma$ fixed.
  firmness: proved
  detect: With all regular coefficients free, a strict Burr envelope on the original log excesses selects this face. A comparison on rounded excesses alone reports an uncertified limit.
  status: ParetoBoundary
  name: shifted pareto; subtract min before fitting
  detect_firmness: proved
  detect_proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  fixed: [min]
- when: The power $\gamma$ tends to infinity with $\alpha\gamma$ fixed at a positive tail exponent and $\sigma$ fixed.
  firmness: proved
  detect: Scale and threshold are held, both shapes are free, and every excess is at least $\sigma$. If all excesses equal $\sigma$, the likelihood is instead unbounded.
  status: AllGeOne
  name: shifted Pareto with its endpoint held at min + scale
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  detect_proof: ["UnivariateML.BurrHeld.scale_pareto_supremum", "dev/research/evaluations/2026-11-25-burr-math-report.md#inverse-and-shifted-burr"]
  fixed: [min, scale]
- name: critical scale collapse
  status: Unattained
  message: 'finite unattained supremum'
  fixed: [shape1, shape2]
  when: 'The scale decreases to zero and the threshold gap stays at its density-maximizing ratio to scale.'
  detect: 'With a free threshold and scale, the lower power is at least one and the collapse exponent is exactly zero.'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale"]
  detect_proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale"]
- kind: nonexistence
  name: unbounded free-threshold likelihood
  status: Unbounded
  message: unbounded
  when: 'A free-endpoint spike or an allowed scale collapse increases the likelihood without bound.'
  detect: 'The held mask permits a lower power below one, simultaneous free scale and upper shape, negative collapse exponent, or a constant sample with free upper shape.'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale", "dev/research/evaluations/2026-11-25-thresh-math-report.md#structural-spikes", "dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-scale-and-free-upper-tail-shape"]
  detect_proof: ["dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-shapes-and-free-scale", "dev/research/evaluations/2026-11-25-thresh-math-report.md#structural-spikes", "dev/research/evaluations/2026-11-25-thresh-math-report.md#fixed-scale-and-free-upper-tail-shape"]
holds:
- {held: [], status: no-mle, reason: 'With these holds, a free endpoint spike or scale collapse makes the likelihood unbounded.'}
- {held: [shape1], status: no-mle, reason: 'With these holds, a free endpoint spike or scale collapse makes the likelihood unbounded.'}
- {held: [shape2], status: no-mle, reason: 'With these holds, a free endpoint spike or scale collapse makes the likelihood unbounded.'}
- {held: [scale], status: no-mle, reason: 'With these holds, a free endpoint spike or scale collapse makes the likelihood unbounded.'}
- {held: [shape1, scale], status: no-mle, reason: 'With these holds, a free endpoint spike or scale collapse makes the likelihood unbounded.'}
fit_args:
  min: 0
examples: |
  set.seed(1)
  x <- rml(200, mlpareto4())
  mlpareto4(x, min = 0L)

group: Pareto and Lomax
construction:
- base
- generalisation
relations:
  special_case_of:
  - family: fpareto
    at:
      shape1: shape1
      shape2: shape2
      shape3: 1
      scale: scale
      min: min
  transform_of:
  - family: burr
    transform: shift
    at:
      shape1: shape1
      shape2: shape2
      scale: scale
    shift: min
fit:
  method: delegation
  certified: partial
  note: 'Joint and held-scale excess fits transport the Burr certificate or its uncertified search through the held threshold. Concentrated held-first-shape fits preserve centered excess spacings. Subtraction overflow and artificial ties remain representation failures.'
areas:
- actuarial
- economics and income
classification: specialist
classification_reason: Used to model thresholded income and losses with a Burr excess distribution.
summary: Pareto type IV provides a model for thresholded income and losses with a Burr excess distribution.
aliases: []
references:
- 'Dutang, C., Goulet, V. and Pigeon, M. (2008). actuar: An R Package for Actuarial Science. Journal of Statistical
  Software, 25(7), 1–37. doi:10.18637/jss.v025.i07.'
key_references:
- 1
existence:
  uniqueness: unknown
  statement: >-
    With all coefficients free, every nonempty sample has unbounded likelihood.
    Holding $\mu$ gives the Burr likelihood on the excesses. Constant excesses
    have unbounded joint likelihood, while nonconstant samples may favour
    Weibull or Pareto limits. The finite/face existence criterion is inherited from Burr; general joint
    uniqueness is not established, but accepted finite certificates prove it for the sample. Holding $\alpha$ gives a unique finite
    fit on nonconstant excesses. Holding $\gamma$ reduces existence to Lomax
    on powered excesses. Holding both shapes gives a unique scale estimate.
    Holding scale alone gives a unique finite maximum for nonconstant excesses if
    some excess is below it, by strict concavity of the shape profile. Other conditional
    cases are described below. Free-threshold fits with the lower power held can attain a maximum or have a scale-zero supremum.
    Holding all coefficients leaves likelihood evaluation.
  reason: >-
    A free threshold approaching the sample minimum with $\gamma<1$ creates
    a density singularity of order $(x-\mu)^{\gamma-1}$.
    With $\mu$ held, subtracting it gives Burr exactly. With $\alpha$ held,
    the log-excess likelihood is strictly concave in $\gamma$ and
    $\gamma\log\sigma$ and has coercive profiles for nonconstant data.
    With $\gamma$ held, the transformation $(x_i-\mu)^\gamma$ gives Lomax.
    The single-coordinate scores decrease strictly in suitable coordinates.
    The separate Burr certificate certifies accepted joint regular fits.
  equivariance:
    group: power-scale
    map: {shape2: "shape2/B", scale: "A*scale**B"}
    held: {min: 0}
    evidence: >-
      The density depends on $x$ (with min held at 0) only through
      $(x/\mathrm{scale})^{\mathrm{shape2}}$ and the factor $1/x$.
      dev/validation/equivariance.py checks the density identity at 24 seeded
      points on the dossier density (40 digits, largest relative difference
      below $10^{-39}$) and dpqr.hpp (binary64); SymPy did not simplify it
      within its guard.
---

Pareto type IV models sizes above a threshold $\mu$ with Burr-distributed excesses. The scale $\sigma$ sets the size unit. The shapes $\alpha$ and $\gamma$ give upper-tail exponent $\alpha\gamma$ and lower-end power $\gamma$.

## d/p/q/r

At shape2 $10^8$, density evaluation near the transition at `min + scale`
must retain the displacement from that transition. Subtracting two logarithms
loses accuracy even at scale 1000; a centered log ratio resolves the
high-precision regression at x = 999.9976974175579.

## Details

With minimum and shape2 held, the [power path](../../../../../dev/research/evaluations/2026-12-16-pareto-peaks.md)
counts all maximizing fits. On $k$ distinct positive excesses at most $k-1$
finite fits can win. This bound is sharp even with the limit tied.

With threshold free and the lower power held, the scale-zero collapse exponent
depends on the multiplicity of the sample minimum. With scale held and the upper
shape free, an interior fit above lower power one can have competing local
maxima. The bounded profile search reports a stationary candidate as uncertified.
The endpoint fit at lower power one has a unique maximum.
[Threshold analysis](../../../../../dev/research/evaluations/2026-11-25-thresh-math-report.md).

Fitting requires finite observations strictly above a held threshold. Subtracting that threshold gives [Burr](../burr/README.md) with unchanged shapes and scale. The joint fit uses the Burr global certificate, including root isolation, negative profile curvature, dual/chord envelopes and both tail exclusions. Certified finite results have a sample-specific unique global maximum certificate; unresolved comparisons retain a successful finite search as uncertified.

With only scale held, nonconstant excesses all at least $\sigma$ have a supremum on the endpoint-$\sigma$ Pareto path. Its log-likelihood is the held-endpoint Pareto log-likelihood minus $Z\log2$, where $Z$ counts excesses equal to $\sigma$. The endpoint remains $\mu+\sigma$, so estimating it anew would change the constrained model. For nonconstant data with an excess below $\sigma$, a finite maximum exists. Constant excesses at or below $\sigma$ instead have unbounded likelihood with both shapes free. Constant excesses above it have a finite unattained Pareto path limit.

Holding $\alpha$ permits a unique joint scale/power fit for nonconstant excesses, but constant data remain unbounded when power and scale are free. Holding $\gamma$ reduces to Lomax on powered excesses, whose exponential limit becomes a Weibull limit with that power held. Holding both shapes gives a unique scale maximum, even for constant data. Holding $\alpha$ and scale gives a unique power maximum unless every excess equals scale. Holding $\gamma$ and scale gives an explicit unique estimate of $\alpha$.

For the fully free model, choose $\gamma<1$ and let the threshold approach the sample minimum. The $k$ minimum factors diverge as $\varepsilon^{k(\gamma-1)}$ while all other density factors have positive limits. Holding some coefficients can remove this path. For example, $\gamma=1$ with both other coefficients held gives a finite endpoint maximum. For a fixed power above one, attained fits are interior in the threshold.

The [family analysis](../../../../../dev/research/evaluations/2026-10-29-p0-genbeta.md) gives the boundary arguments and their held-parameter conditions.

For tightly clustered excesses with $\alpha$ held and scale and power free, the location/power profile uses centered $\log(1+(x_i-x_0)/(x_0-\mu))$ values, scaled by their range. This retains raw spacings when separate log-excess values would round them away. Strict concavity in power and power times log scale identifies the unique finite root. The likelihood is reevaluated at the represented scale using the same centered differences; restoration of a latent profile root alone does not determine the returned likelihood. A distant held threshold can make the optimal scale unrepresentable at the data’s resolution. A separated likelihood loss after restoring that scale gives a numerical failure. The [concentrated held-shape checks](../../../../../dev/research/evaluations/2026-11-09-audit-beta-data/reference.json) distinguish power accuracy from rounding the restored scale.

## R notes

With `min = 0`, the model is Burr. The concentrated held-first-shape profile retains centered raw-excess spacings. The joint regular fit attempts to certify the finite winner or limiting face; numerical near-ties leave a successful search uncertified. Held power inherits the certified Lomax face comparison; held scale with both shapes free uses a strictly concave scalar certificate. Detected faces stop with a recommendation to use `mlweibull(x - min)` or `mlpareto(x - min)`, as applicable. Held-scale endpoint faces classify original excesses against the held scale and preserve `min + scale`.
For the joint Pareto limit, a nonzero `b_low` in the diagnostic makes the excess
endpoint the exact sum `b + b_low`. Recover its location on the observation axis
as `(min + b) + b_low` when the shifted origin is distant. Unresolved searches stop.

## Decision history

2026-10-31 (golden comparison precision):


The double-only baseline and TASK-132 headers return bit-identical estimates;
the largest relative coefficient difference from the extended-precision golden
is 4.18e-7. The double-only comparison uses 5e-7 (also used for wasm), retaining
the 1e-8 native tolerance. An independent analytic total score in log(shape1),
log(shape2), log(scale) has norm 2.02e-5 and independently summed likelihood is
within 1.1e-12 of the golden. These are numerical stationarity/regression checks,
not a global optimality proof. The appended precision case retains a 1e-3 score
gate and 1e-8 absolute likelihood checks. Reproducer:
[pareto4-precision.cpp](../../../../../dev/validation/pareto4-precision.cpp).
The fitter and golden are unchanged.

## Certified excess default (2026-11-04, TASK-116)

The explicit C++ `pareto4_mle_certified(x, min, tol, maxit)` entrypoint
transports the Burr certificate to excesses. For $y_i=x_i-\mu$ with
$\mu$ held, both shapes and scale are unchanged and the Jacobian is one:
$\ell_x=\ell_y$. Thus every global exclusion, unique finite root and
Weibull/Pareto face certificate transfers unchanged. The two faces are
shifted Weibull and shifted Pareto; subtract `min` to fit those models.
A retained Burr search transports its per-fit certification flag. Remaining
failed or refuted searches preserve the Burr stop statuses and NaN estimates. This entrypoint never fits a free threshold or alters
held-subset algorithms.

The exact-arithmetic guarantee is conditional on computed comparisons,
with the practical floating-point margin and libm assumptions of the
[Burr dossier](../burr/README.md) and
[production certificate report](../../../../../dev/research/evaluations/2026-11-04-burr-port-report.md).
It is not an outward-rounded interval guarantee. The transformed observations
must be representable in binary64. A universal joint uniqueness theorem is
not claimed; an accepted finite outcome has a sample-specific proof.

The public default and R fit now use this certified entrypoint when all three
regular coefficients are free. The Pareto IV golden alone was regenerated with
author authorization; the independent 80-digit root confirms the corrected
coefficients. The [switch report](../../../../../dev/research/evaluations/2026-11-04-pareto4-switch-report.md)
records validation. The [dependency report](../../../../../dev/research/evaluations/2026-11-04-burr-deps-report.md)
retains the historical compatibility conflict and transformation evidence.

The certified transformation rejects arithmetic overflow and any merging of
distinct observations into equal transformed values with `NumericalFailure`.
This prevents rounded transformations from supplying artificial constant-sample
or tied-endpoint certificates. Genuine data ties remain allowed.


The held-scale two-shape reduction now inherits the
[Burr scalar concavity certificate](../burr/README.md#held-scale-certificate-task-1164),
including strict endpoint score comparisons, coefficient accuracy checks,
practical floating-point margins and uncertified fallback. Both joint and
held-scale excess fits transport Burr's per-fit flag with the held threshold.
Subtracting the held threshold transports the certificate to excess data with Jacobian one; artificial ties or overflow in this subtraction stop.

For inexact threshold differences the held-scale certificate uses the
error-free subtraction residual in the numerator of the log ratio. It
normalizes the resulting log intervals before bounding the power score and
the Pareto exponent. A rounded equality in a nonconstant sample still triggers the
endpoint arithmetic guard on the two-free-shape route. The [subtraction counterexamples
and centered-log derivation](../../../../../dev/research/evaluations/2026-11-25-pareto34-math-report.md#what-this-changes-for-the-fitter)
show why the endpoint and tie guards alone are insufficient.

For a joint fit on two distinct support values, the affine map between
the exact and rounded log excesses preserves the ordering of the Burr
profile and its face heights. When subtraction materially changes the
log spacing, the selected Pareto face uses the original spacing for its
exponent. With power held, a material amplified residual instead calls
for the Lomax search on powers centered at the largest excess. The
finite result on this route is flagged uncertified after checking its
coefficients on the original inputs.

### Extreme d/p/q arithmetic

The inverse carries the log hazard, its division by shape1 and the final exponent in two words. At shape1 one it uses the Pareto III inverse; centering before exponentiation preserves answers close to a cancelling location and scale.

With $t=\gamma\log((x-\mu)/\sigma)$ and $h=\alpha\log(1+e^t)$ the log density is
$\log(\alpha\gamma/(x-\mu))-\log(1+e^{-t})-h$, as for the Burr law. The
expanded form subtracts two terms of size $|t|$, which cancel when a small
$\alpha$ meets a large $\gamma$.
References at the extremes come from [closed.py](../../../../../dev/validation/silent-failures/closed.py).

For a rounded excess $y_i=\operatorname{fl}(x_i-\mu)$, the exact
subtraction residual $e_i=(x_i-\mu)-y_i$ contributes
$\log(1+e_i/y_i)$ to its log excess. This term can affect the weak shape
direction of an uncertified fit even when every support classification is
unchanged. The local correction therefore retains the subtraction residual.

For a free threshold, a power below one produces an endpoint spike. Even
with a larger held power, letting shape1 = 1/t, scale = exp(-t), and
min = min(x)-scale makes the likelihood unbounded when both shape1 and scale
are free. The [free-threshold arguments](../../../../../dev/research/evaluations/2026-11-14-core5b-c-data/mathematics.md)
describe the structural spikes. Fixed-shape fits use the collapse exponent and signed profile brackets.

### Held-shape rounding pilot

With shape1 and the minimum held, the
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
For equal shapes the validation checker handles an
[exact scale midpoint](../../../../../dev/research/transcendence/asymmetric-rounding.md)
by pairing observations whose exact excess products equal the squared
cut. It verifies the pairing including multiplicities, even ownership
and a separate power enclosure. For two observations with a tiny relative
gap it bounds the log ratio directly from the exact excess difference.
For unequal shapes it uses the zero of the location response and the
verified lower power bound to enclose scale around the excess range.
This remains effective when forming the excesses at working precision
would erase the gap.

The [randomized sweep](../../../../../dev/validation/rounding/certificates/stress_random.md)
separates numerical disagreements, deferrals and Lean rejections.
When twice the sample size times the upper shape is below one, the
scale lies strictly below every excess. A one-sided check can certify
a scale next to an exact binary64 midpoint after threshold subtraction.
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
