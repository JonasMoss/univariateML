---
id: fkml
name: Generalized lambda (FKML)
holds: []
fit:
  method: profile-search
  certified: partial
  note: >-
    With all four coefficients free, compare the peaks of the profiled
    likelihood over the closed shape square. Exact uniform fits and
    some conditional fits also have global proofs. An estimate without
    global exclusion has a verified local optimum and unknown uniqueness.
regularity:
- regime: moving left endpoint
  when: "a >= 0.5 && (free(mu) || free(sigma) || free(a))"
  reason: The moving left endpoint has a faster rate than the square root of the sample size.
  source: "dev/research/fkml/asymptotics.md#extension-to-arbitrary-fkml-holds"
- regime: moving right endpoint
  when: "b >= 0.5 && (free(mu) || free(sigma) || free(b))"
  reason: The moving right endpoint has a faster rate than the square root of the sample size.
  source: "dev/research/fkml/asymptotics.md#extension-to-arbitrary-fkml-holds"
- regime: constrained tail shape
  when: "(free(a) && a == -1) || (free(b) && b == -1)"
  reason: A free shape at its lower bound has a constrained limit.
  source: "dev/research/fkml/asymptotics.md#selection-at-the-lower-bounds"
limits:
- name: scale collapse
  status: Unbounded
  kind: nonexistence
  message: "scale collapse"
  when: 'The free scale tends to zero at an observed location'
  detect: 'Some eligible level has negative collapse exponent. With all parameters free this means a strict majority at one value'
  firmness: proved
  detect_firmness: proved
  proof: ["dev/research/fkml/subsets.md#existence-rules"]
  detect_proof: ["dev/research/fkml/subsets.md#existence-rules"]
examples: |
  set.seed(114)
  x <- rnorm(30)
  mlfkml(x)
  mlfkml(x, a = 0, b = 0)
existence:
  uniqueness: unknown
  statement: >-
    With all four coefficients free, a maximum exists when every
    multiplicity is below half the sample size. A strict majority gives
    unbounded likelihood. At exactly half a finite trial must reach every
    collapse ceiling. Holding scale reduces positive attainment to support
    feasibility. With scale free the collapse test uses the held location
    or all observed levels when location is free. For $d$ free coefficients
    and fixed counts at more than $2d$ distinct levels, a positive maximum
    is unique for almost every level vector except for a feasible uniform
    location interval at held scale.
  reason: >-
    In the all-free fit, scale collapse at a level of multiplicity $k$
    has exponent $n-2k$. Holding a shape can make one tail decay faster.
    For uniqueness the dimension bound for distinct nonuniform competitors
    is $2d$. Feasible uniforms at held scale all reach the density bound.
  collapse:
    at: any
    exponent: "(n - k)/(-a) - k"
    infimum: "n - 2*k"
    attained: true
    evidence: >-
      Proved in Lean for the all-free fit (majority_unbounded in
      dev/research/fkml/subsets.md): a value of multiplicity $k$ bounds the
      likelihood by order $\sigma^{n-2k}$, attained with both shapes at $-1$.
      The exponent is stated for equal shapes $a = b < 0$. With unequal
      shapes each observation uses the shape on its side of the value.
support:
  type: real
  lower: "if (a > 0) mu - sigma/a else -Inf"
  upper: "if (b > 0) mu + sigma/b else Inf"
  closed: [true, true]
  endpoint_log_density:
    lower: "if (a == 1) -log(2) - log(sigma) else -Inf"
    upper: "if (b == 1) -log(2) - log(sigma) else -Inf"
params:
- {name: mu, symbol: '\mu', role: location, domain: '(-inf, inf)', simulate: 0, kind: regular}
- {name: sigma, symbol: '\sigma', role: scale, domain: '(0, inf)', simulate: 1, kind: regular}
- {name: a, symbol: a, role: shape, domain: '[-1, 1]', simulate: 0, kind: regular}
- {name: b, symbol: b, role: shape, domain: '[-1, 1]', simulate: 0, kind: regular}
r:
  density: dfkml
  sampler: rfkml
  control:
    mu: Location to hold fixed, or NULL to estimate.
    sigma: Positive multiplicative scale to hold fixed, or NULL to estimate.
    a: Left shape in `[-1, 1]` to hold fixed, or NULL to estimate.
    b: Right shape in `[-1, 1]` to hold fixed, or NULL to estimate.
    tol: Requested relative coefficient accuracy with a scale floor for location and a unit floor for shapes.
    iterlim: Shared budget of 128 times min(iterlim, 100000) likelihood evaluations, derivative passes and profile boxes.
log_density: '-log(sigma) - log(u**(a-1) + (1-u)**(b-1))'
inference_numeric:
- regime: shapes below one half
  condition: 'Both shapes are in [-1, 1/2).'
  available: false
  reason: 'No numerical covariance path is available. Active lower bounds require constrained inference.'
  classification: 'dev/research/fkml/asymptotics.md#coordinates-and-scope'
- regime: moving endpoints below contact
  condition: 'At least one shape is at least 1/2 and both shapes are below 1.'
  available: false
  reason: 'The endpoint rates depend on which coordinates can move. The package has no numerical inference API.'
  classification: 'dev/research/fkml/asymptotics.md#extension-to-arbitrary-fkml-holds'
- regime: contact
  condition: 'At least one shape equals 1.'
  available: false
  reason: 'The package has no inference API for contacts or the uniform corner.'
  classification: 'dev/research/fkml/contact.md#fkml-with-a-contact-edge'
summary: The FKML generalized lambda distribution allows different tail shapes on the two sides of a location-scale model.
classification: specialist
classification_reason: Quantile models for asymmetric errors can combine a bounded tail with a heavy tail.
group: skewed and robust location-scale
construction: [location-scale, generalisation]
areas: [robust modelling, measurement and errors]
relations: {}
---

The Freimer–Kollia–Mudholkar–Lin (FKML) generalized lambda distribution
extends [Tukey lambda](../tlambda/README.md) with a separate shape for
each tail. It can model errors whose extremes differ substantially on the
two sides.

The [standalone R inference prototype](../../../../../dev/research/fkml/inference.md)
tests specified shape pairs and projects simultaneous order-statistic bands
across the whole square, including contacts. The availability flags above
refer to package integration.

The [15 choices of free coefficients](../../../../../dev/research/evaluations/2026-12-30-fkml-geometry.md)
have separate attainment, uniqueness and closure results. These refer
to the ideal maximum on the fitted square.

## Details

For $0<u<1$, write $T_t(u)=(u^t-1)/t$ with $T_0(u)=\log u$. The quantile is

$$
Q(u)=\mu+\sigma q(u),\qquad q(u)=T_a(u)-T_b(1-u).
$$

Here $\sigma$ multiplies the standardized quantile. In the convention
using four lambdas, $\sigma=1/\lambda_2$. The default parameters
$(\mu,\sigma,a,b)=(0,1,0,0)$ give the standard logistic distribution.
The density expression uses $u=F(x)$, the solution of $Q(u)=x$ in the
interior. This solution is unique because
$Q'(u)=\sigma[u^{a-1}+(1-u)^{b-1}]>0$.

The implementation covers the square $[-1,1]^2$. The left shape $a$
and right shape $b$ each give a power-law tail below zero, exponential
decay at zero and a finite endpoint above zero. At a finite endpoint
the density tends to zero for a shape below one and to $1/(2\sigma)$
at one. Equal shapes recover the symmetric Tukey family. At $a=b=1$
the law is uniform on $[\mu-\sigma,\mu+\sigma]$.

For unequal shapes the median generally differs from $\mu$. To compare
shapes at a common median $m$ and interquartile range $s>0$, use

$$
\sigma=\frac{s}{q(3/4)-q(1/4)},\qquad
\mu=m-\sigma q(1/2).
$$

The fitter accepts at most 10,000 observations and supports all 15
nonempty choices of free coefficients. With all coefficients free, a
strict majority at a single value makes the likelihood unbounded.
A half tie can require an unresolved comparison with a scale-zero
limit. With scale held, the maximizing locations for a uniform fit
may form a closed interval.

An estimate with `certified = FALSE` passed the local accuracy checks.
Its global optimality and uniqueness remain open. In particular, holding
a single shape generally gives this weaker result. The
[profile search](../../../../../dev/research/fkml/peaks.md#library-implementation)
shares a budget with the preliminary search and local verification.
If it runs out of work, the stop can include a candidate and bounds on
the global log likelihood. Those bounds alone give no coefficient guarantee.

## Sampling limits

At uniform truth, [Lean](../../../../../dev/lean/Asymptotics/Families/FKMLUniform.lean)
verifies the joint limit of the midpoint, half-range, known-center scale
and both ends of the held-scale location interval. Holding scale at truth
forces both maximizing shapes to one almost surely from sample size two,
even when both are free. See [the nine cases](../../../../../dev/research/fkml/contact.md#uniform-truth-with-holds).

With location held at truth and scale free, the limiting probability of
an exactly uniform global fit is one half with one free shape and zero
with two. [Lean](../../../../../dev/lean/Asymptotics/Families/FKMLUniformSelection.lean)
proves this for the ideal likelihood under iid uniform sampling. Equality
of the two fitted shapes to one is an exact event here.
For either single free shape, [the joint limit](../../../../../dev/research/fkml/contact.md#one-free-shape-with-held-location-and-free-scale)
gives the scale and shape errors at rate $n$ and twice the log likelihood
gain over truth. Its last coordinate has an equal mixture of chi-square
laws with two and four degrees of freedom.
With both shapes free, a strict win for either
[one-shape fit](../../../../../dev/research/fkml/contact.md#comparing-the-two-boundary-fits-at-held-location)
forces its free shape below one in every global fit almost surely
eventually. Each side wins with limiting probability one half. A
[common-shape trial](../../../../../dev/research/fkml/contact.md#common-shape-at-fixed-endpoints)
at fixed endpoints can exclude both faces when the positive score
gain exceeds the better boundary gain. A
[trial with separate endpoints](../../../../../dev/research/fkml/contact.md#moving-both-endpoints-at-held-location)
and a [rank bound](../../../../../dev/research/fkml/contact.md#positive-score-and-the-probability-of-leaving-both-upper-faces)
give a lower limit of one half for the probability that both shapes
are below one. This holds for any measurable sequence that almost surely
maximizes globally eventually. Along subsequences with finite limiting
spacings and a [negative limiting score](../../../../../dev/research/fkml/contact.md#negative-score-and-localization-at-held-location),
Lean shows that both fitted endpoints are within $o(1/n)$ of the
sample extremes almost surely. A fixed-endpoint comparison gives the
[exact selection limits](../../../../../dev/research/fkml/contact.md#exact-shape-selection-with-both-shapes-free)
for the same class of fits. Both shapes are below one with limiting
probability $1/2$. Each event that just one specified shape equals one
has limiting probability $1/4$. The
[joint limit](../../../../../dev/research/fkml/contact.md#joint-law-with-both-shapes-free-at-held-location)
gives the same root-n fluctuation for the relative scale and both
shapes. Their shape difference has rate $n$. Twice the log likelihood
gain over truth converges to an equal mixture of chi-square laws with
four and five degrees of freedom.

At uniform truth, Lean covers all 15 nonempty choices of free parameters.
With [location and scale free](../../../../../dev/research/fkml/contact.md#free-location-and-scale-in-lean)
the joint MLE limit includes endpoint movements at rate $n$ and
clearances from the sample extremes at rate $n^{3/2}$. A fitted endpoint
eventually touches the extreme exactly when its shape is one, almost
surely. The probability of an exactly uniform fit tends to $1/2$ with
one shape free. With both free it tends to the negative quadrant mass
of a centered Gaussian with correlation $1-\pi^2/6$, about $0.138$.
These are pointwise results for the ideal global likelihood.

## Coefficient checks in C++

The [core search](checked_search.hpp) uses the
[held-coordinate contraction](../../../../../dev/research/fkml/local_fit.md#core-verification-with-held-coefficients)
and [endpoint checks](../../../../../dev/research/fkml/contact_fit.md#local-contacts-with-holds).
The coefficient tolerance uses the fitted scale as the floor for location
and scale and one for each shape. The default is $10^{-10}$. A local result
leaves global optimality and uniqueness undecided. An unchecked proposal
cannot be returned as an estimate. The
[replay](../../../../../dev/research/fkml/mask_check.py) compares all
15 masks with independent 55-digit solutions.

The [global profile comparison](global_certificate.hpp) checks
competing shape cells for the all-free fit. It uses the
[bounded search](../../../../../dev/research/fkml/peaks.md#library-implementation)
after local verification. If exclusion stops early, even a small
likelihood gap gives no global coefficient guarantee.

## See also

[mltlambda()] fits the symmetric Tukey lambda family.
[mllogis()] fits the logistic subfamily at two zero shapes.

## Theory and verification

The [identification proof](../../../../../dev/research/fkml/theory.md#identification-on-the-fitted-square)
explains how the two tails determine the shapes.
The [moving-shape analysis](../../../../../dev/research/fkml/transitions.md)
derives the critical and contact transitions for the all-free global
MLE when each shape approaches one of these two thresholds.
The [likelihood analysis](../../../../../dev/research/evaluations/2026-11-25-gld-math-report.md)
explains the choice of the square, including why unrestricted likelihood
can diverge. The [research prototype](../../../../../dev/research/fkml/README.md)
includes [global uniform certificates](../../../../../dev/research/fkml/global_uniform.md)
and a [nonuniform corner theorem](../../../../../dev/research/fkml/global_corner.md)
for the fitted square. The [shape cover](../../../../../dev/research/fkml/shape_cover.md)
excludes regions using quantile spacings. A [local curvature check](../../../../../dev/research/fkml/interior.md)
and [stationary-point exclusion](../../../../../dev/research/fkml/exclusion.md)
prove a unique interior global maximum for the symmetric example.
The [asymmetric example](../../../../../dev/research/fkml/edge.md) has a unique
global maximum on the left contact edge. The [research fitter](../../../../../dev/research/fkml/certified.md)
computes sample-specific bounds and attempts global exclusion for new data.
A [double-contact argument](../../../../../dev/research/fkml/contact_fit.md#both-endpoints-in-contact)
proves the sample-span uniform is a strict local maximum for every
nonconstant sample on the fitted square. Global optimality still requires
excluding rivals. Single contacts allow a negative opposite shape.
Near contact the research worker can [change the Hessian basis](../../../../../dev/research/fkml/peaks.md#curvature-near-a-fitted-extreme)
to verify curvature when the endpoint and shape effects nearly cancel.
[Adaptive blocks](../../../../../dev/research/fkml/block_bound.md) tighten
the global likelihood and rank bounds for irregular spacings.
[Interior checks](../../../../../dev/research/fkml/local_fit.md) verify
strict local maxima and can exclude all four shape edges on ordinary samples.
The [profile search](../../../../../dev/research/fkml/peaks.md#profile-bounds-and-interruption)
bounds the best likelihood over location and scale for each shape rectangle.
A [strict shape-only search](../../../../../dev/research/fkml/affine_profile.md)
is available via `mlfkml_certified(x, shape_only=TRUE)`. The polygon
sweep and integrated curvature bound keep one enclosure per shape cell.
All 15 ordinary and five heavy-tail examples certified without location
or scale splits and returned the same coefficient and likelihood bounds
as the hybrid fitter. A uniform upper bound of $1/4$ on standardized
log-density curvature lets the sweep group nearby observations.
Skipping irrelevant rays and earlier crossings helped the shape-only
search run faster in [17 of 20 paired timings](../../../../../dev/research/fkml/affine_profile.md#timing-the-two-searches).
The research fitter now tries shape-only first below 1,000 observations,
keeping the extremes separate and allowing hybrid to use any remaining
budget if the proof stalls. The [stress test](../../../../../dev/research/fkml/shape_stress.md)
certified all 120 fixed samples under automatic routing and 99 under
hybrid at the same 100,000-node budget. All five
[lower shape fits](../../../../../dev/research/fkml/lower_face.md) finished
within this budget. The default uses hybrid directly for larger samples,
explicitly requested stepped sweeps and a simultaneous lower shape and
opposite contact. Other samples may still exhaust the search budget.
A [conditional concavity check](../../../../../dev/research/fkml/conditional.md)
can eliminate both coordinates in one step, with interval subdivision
as a fallback. For negative shapes a joint quadratic can offset
positive tail curvature against the center and the log rate term.
The bound extends to −1. At fixed shapes (−1, −1), even four distinct
observations can have [multiple location-scale maxima](../../../../../dev/research/fkml/conditional.md#multiple-conditional-maximizers).
An optional [shape-only bound](../../../../../dev/research/fkml/mode_profile.md)
uses a finite sweep over affine parameters. It verifies two conditional
local maxima throughout $[-1,-15/16]^2$ for that sample.
With `sweep_limit=12L` the global fitter excluded two shape cells on
the seeded normal sample of size 30, retaining the same certificate.
The default is zero because inconclusive sweeps add runtime.
The [negative-shape sweep](../../../../../dev/research/fkml/tail_sweep.R)
checks five samples with one or both fitted shapes negative.
The search can certify global uniqueness, including on normal and logistic
samples of sizes 30, 50 and 100. The
[contact search](../../../../../dev/research/fkml/contact_fit.md)
certifies the three symmetric half-shape samples at those sizes,
including a right contact at size 50. The
[directional tangent](../../../../../dev/research/fkml/peaks.md#a-tangent-bound-including-heavy-tails)
uses a smaller density power when the anchor slope has verified sign.
All nine examples finished within the default 100,000 nodes, as did
the six ordinary samples at sizes 250 and 500.
The nonnegative quadrant needed only shape splits in all nine searches,
including the contact cases. The worker reports any return to nuisance
box subdivision there in the `concave_fallbacks` field of `peaks`. A search stopped early can tighten the likelihood
bound while leaving the coefficients uncertified.
The [finite-sample Lean proofs](../../../../../dev/research/fkml/subsets.md#lean-coverage-of-existence)
settle the all-free boundedness and attainment criteria, including the
[sharp half-tie ceiling](../../../../../dev/research/fkml/subsets.md#exact-half-ties).
A numerical comparison with that ceiling can still be undecided.
The [held-coordinate theorems](../../../../../dev/research/fkml/subsets.md#held-coordinates-in-lean)
cover all 15 nonempty free subsets. Fixed scale uses a support intersection.
Free scale uses the collapse exponents, followed at zero by a comparison
with every admissible limiting height. The numerical fitter can leave
that comparison unresolved. For $d$ free parameters and at least $2d+1$
distinct levels with fixed multiplicities, [generic uniqueness](../../../../../dev/research/fkml/subsets.md#generic-uniqueness-in-lean)
holds conditional on positive attainment, apart from a feasible uniform
interval when location is free and scale held.

The [fractional endpoint proofs](../../../../../dev/research/fkml/fractional_lean.md)
verify the centered power criterion and its limiting maximizer in Lean.
At every fixed truth on the closed square, [Lean](../../../../../dev/lean/Asymptotics/Families/FKMLStrong.lean)
proves almost sure attainment from sample size three for all correct holds
and strong consistency for every fit whose ideal total log likelihood
falls at most $o(n)$ below truth. This assumes iid observations without rounding.
For two strictly fractional true shapes Lean proves measurable selection and independent Poisson endpoint
limits over the full fitted square. The two shape errors have a joint
Gaussian limit after root-n scaling, independent of both endpoint roots.
Lean also verifies the [likelihood-ratio limit](../../../../../dev/research/fkml/fractional_lean.md#likelihood-ratio-limit)
against truth. The Gaussian quadratic and two optimized Poisson gains
are independent. A maximum exists for every pairwise distinct sample
of size at least three. The selector maximizes
almost surely for all such sizes, even when maximizers are nonunique.
For [shape profiles](../../../../../dev/research/fkml/fractional_lean.md#shape-profiles-and-confidence-sets)
with free location and scale, Lean verifies chi-square limits and pointwise
coverage of the inverted tests. With both shapes free, the
[physical profiles](../../../../../dev/research/fkml/fractional_lean.md#fixed-location-and-scale)
also give chi-square limits and pointwise coverage for location, scale
or both. The [combined holds](../../../../../dev/research/fkml/fractional_lean.md#combined-physical-and-shape-holds)
complete the endpoint and likelihood-ratio laws for all 15 nonempty
free subsets in the two-fractional regime. When only one coordinate
is free the likelihood ratio retains a Poisson term.
This dossier provides distribution functions only.
