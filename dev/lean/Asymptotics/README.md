# Asymptotics

`Basic/` defines the sample, the interior truth, measurable estimators,
likelihood and score sums, and limit laws. Use `sampleLogLikelihood` and
`normalizedScore` for an `IIDSample`. Use `finLogLikelihood` and
`finNormalizedScore` for a fixed `Fin n` data vector. The corresponding
`_eq_fin` lemmas connect the two forms. `Basic.Argmax` selects a measurable
real-valued maximizer of a jointly continuous criterion on a nonempty compact set.
Use `IIDSample.exists_measurable_mle_of_fin` to lift finite-data selectors
to a measurable estimator sequence.

For moving supports use [Basic.ExtendedArgmax](Basic/ExtendedArgmax.lean)
and [Confine.Restriction](Confine/Restriction.lean). The criterion may
equal $-\infty$. On a nonempty $\sigma$-compact parameter set,
`exists_measurable_argmax_when_attained` selects a maximizer whenever
one exists under joint upper semicontinuity on compact pieces.
`exists_density_rule` specializes this to finite samples from continuous
densities, including zeros. Attainment still requires a separate proof.

For two moving endpoints see [the proof map](../../research/asymptotics-coverage/two-endpoints.md).
[Convex.RandomDomain](Convex/RandomDomain.lean) recovers the optimizer
and value from finite lists of trial likelihood ratios on random domains.
[Edge.TwoEndpointRows](Edge/TwoEndpointRows.lean) starts from marginal
limits of sums, with mixed moment conditions for asymptotic independence.
[Edge.PoissonContrast](Edge/PoissonContrast.lean) supplies the fractional
limit geometry for free and linearly constrained displacements.
[Edge.FractionalLikelihood](Edge/FractionalLikelihood.lean) proves
finite-dimensional convergence for one compensated edge with support tests.
[TukeyFractionalLikelihood](Families/TukeyFractionalLikelihood.lean)
combines both edges and the Gaussian score. [TukeyFractionalShape](Families/TukeyFractionalShape.lean)
controls the actual shape gain near fixed test shifts.
[TukeyFractionalFixed](Families/TukeyFractionalFixed.lean) centers the
fixed-shape correction and [TukeyFractionalPoleSum](Families/TukeyFractionalPoleSum.lean)
controls its Taylor error. [TukeyFractionalPhysical](Families/TukeyFractionalPhysical.lean)
gives the joint law of the actual ratios at finite lists of tests,
including the exact held-scale constraint.
[TukeyFractionalLaw](Families/TukeyFractionalLaw.lean) gives the global
fit, twice the gain and the two sample minima jointly on every slice
with shape or scale free at these fractional truths.

For held scale and shape above one, [TukeyContactPhysical](Families/TukeyContactPhysical.lean)
gives measurable attainment and the Laplace law in physical units,
excluding shape two from the law. [TukeyContactLaw](Families/TukeyContactLaw.lean)
combines the smooth result with a [reflection argument](../../research/asymptotics-coverage/two-endpoints.md#tukey-contact-competition)
for U-shaped densities. [TukeyContactScore](Families/TukeyContactScore.lean)
gives the exact second moment cutoff at three halves.

At uniform truth [Threshold.Avoidance](Threshold/Avoidance.lean) and
[Threshold.UniformScore](Threshold/UniformScore.lean) separate both
extremes from the [inward score](Families/TukeyAliasScore.lean).
[TukeyAliasGlobal](Families/TukeyAliasGlobal.lean) gives attainment and
localization on the principal branch from either generating shape.
It proves the support contact rule simultaneously for all global fits.
[TukeyAliasExpansion](Families/TukeyAliasExpansion.lean) bounds the
quadratic remainder uniformly over inward shapes, almost surely for
large samples and with probability tending to one. [TukeyAliasPhysical](Families/TukeyAliasPhysical.lean)
applies the expansion to the extended log likelihood at fixed endpoints.
[TukeyAliasComparisons](Families/TukeyAliasComparisons.lean) compares every
global fit with the best uniform interval. [TukeyAliasDecision](Families/TukeyAliasDecision.lean)
proves agreement on the exact branch. [TukeyAliasProfileLaw](Families/TukeyAliasProfileLaw.lean)
gives the [joint law](../../research/asymptotics-coverage/two-endpoints.md#what-transfers-to-a-fit)
of fitted shape, gain, selection, score and sample extremes for free or
held location. [TukeyAliasFitBounds](Families/TukeyAliasFitBounds.lean)
proves the [full joint estimator law](../../research/asymptotics-coverage/two-endpoints.md#global-clearance-limit)
including both fitted endpoints and the finer clearances. [TukeyAliasSpacings](Families/TukeyAliasSpacings.lean)
folds the sample for a held center so both fits use the same spacing bound.

[Confine.LocalDensity](Confine/LocalDensity.lean) derives attainment in
probability from a gap outside every ball and local joint upper
semicontinuity of the total log likelihood. The gap also gives consistency
for estimators competitive with truth. [Basic.ScoreCovariance](Basic/ScoreCovariance.lean)
constructs positive information from centered square-integrable projections
and an almost sure rank test. Its score CLT applies before imposing constraints.
For Tukey lambda see [global fits](Families/TukeyWideGlobal.lean),
[finite-sample rules](Families/TukeyWideRule.lean), [score information](Families/TukeySeamInformation.lean)
and [held-shape logistic limits](Families/TukeySeamLogistic.lean).
[Global uniqueness below shape one](Families/TukeyJointBelowOne.lean)
combines the regular result with [selection in inverse affine coordinates](Families/TukeyJointUnique.lean)
at and above one half. See the [two-endpoint guide](../../research/asymptotics-coverage/two-endpoints.md#joint-concavity-and-global-uniqueness)
for the curvature argument and the exact held-scale constraint.
[MovingPeak](Convex/MovingPeak.lean) transfers a sequential expansion
on varying concave domains to a joint limit of the maximizer and value.
At shape one half the [global law](Families/TukeyCriticalLaw.lean) gives
the reported fit and twice the gain for every mask with shape free.
[Confine.AffinityWindow](Confine/AffinityWindow.lean) turns an affinity gap,
pointwise density control and a sample density lower bound into localization
on a shrinking ball. Its exterior step requires separate global separation.
[TukeyWindowFits](Families/TukeyWindowFits.lean) combines localization with
interior support and score conditions on the original slice.
[Basic.ShrinkingLaw](Basic/ShrinkingLaw.lean) allows sample-dependent
envelope conditions. [Basic.OperatorLaw](Basic/OperatorLaw.lean) lifts
uniform convergence of the entries to operator norm. Together these
give the [Tukey Hessian limit](Families/TukeyUniformHessian.lean).
[Local.ScoreMonotone](Local/ScoreMonotone.lean) supplies the deterministic
comparison used for [uniqueness and rate](Families/TukeyUniqueRate.lean).
[Local.OneBound](Local/OneBound.lean) turns a relative score expansion
into Gaussian and one-bound laws (`score_bound_limit`). [Local.ScoreGain](Local/ScoreGain.lean)
uses orthogonality of the fitted score and estimation error to identify
the doubled gain. The [Tukey application](../../research/asymptotics-coverage/pointwise-tools.md#tukey-estimator-laws)
covers the [exact fit](Families/TukeyExactLimit.lean), [near fits](Families/TukeyNearLimit.lean)
and [joint gain laws](Families/TukeyGainLimit.lean).

For GEV products, [GEVSelection](Endpoint/GEVSelection.lean) gives a
measurable rule on locally closed restrictions, including the closed
contact convention. Exact GEV sequences in the critical and fractional
limit theorems now start at sample size two. See the
[scope audit](../../research/asymptotics-coverage/qualifications.md)
for the one-observation obstruction and the remaining assumptions.

[GEVNegativeFit](Families/GEVNegativeFit.lean) proves fixed negative shape
attainment and uniqueness for nonconstant samples down to shape minus one.
[GEVHeldAt](Families/GEVHeldAt.lean) translates the fractional laws and
[GEVUnitShape](Families/GEVUnitShape.lean) gives the exact reverse
exponential fit. [GEVUnitFit](Families/GEVUnitFit.lean) proves attainment
with scale held and consistency at the lower bound under any restriction
containing the truth. [GEVUnitBalance](Families/GEVUnitBalance.lean)
relates shape selection to exact contact for free location.
[GEVUnitGlobal](Families/GEVUnitGlobal.lean) proves the gain inequalities
for scale held and the joint selection law. [GEVUnitReported](Families/GEVUnitReported.lean)
includes the errors in location, shape and endpoint. See the
[held-scale proof and build](../../research/asymptotics-coverage/pointwise-tools.md#gev-with-scale-held).

[GEVLocationFit](Families/GEVLocationFit.lean) gives almost sure attainment
with location held. [GEVLocationGlobal](Families/GEVLocationGlobal.lean)
proves the joint law and agreement of the exact selection events.
[GEVLocationReported](Families/GEVLocationReported.lean) recovers scale,
shape and endpoint. See the [held-location proof and build](../../research/asymptotics-coverage/pointwise-tools.md#gev-with-location-held).

[GEVFullFit](Families/GEVFullFit.lean) supplies measurable unrestricted
fits for atomless IID data from sample size two. [GEVFullProfile](Families/GEVFullProfile.lean)
recovers scale after profiling at the lower shape bound.
[GEVFullLimit](Families/GEVFullLimit.lean) proves the exact selection
probabilities and [GEVFullReported](Families/GEVFullReported.lean)
the joint law of all reported coefficients, endpoint and contact.
See the [full GEV proof and build](../../research/asymptotics-coverage/pointwise-tools.md#gev-with-all-coefficients-free).

For joint GPD with fixed threshold, [GPDUnitSelection](Families/GPDUnitSelection.lean)
supplies a measurable exact fit at every positive sample size.
[GPDUnitProfile](Families/GPDUnitProfile.lean) verifies the comparison for
global fits at uniform truth. [GPDUnitLimit](Families/GPDUnitLimit.lean)
gives the joint law in both endpoint and reported coordinates at any
width. See [the gain bounds](../../research/asymptotics-coverage/pointwise-tools.md#joint-gpd-at-uniform-truth).

For GPD with shape or scale held, [GPDFractionalFits](Families/GPDFractionalFits.lean)
transports exact global fit hypotheses to unit width. [GPDUniformFits](Families/GPDUniformFits.lean)
identifies four maximizer sets at shape minus one, including both ends
of the threshold interval. See the [hypotheses and targets](../../research/asymptotics-coverage/pointwise-tools.md#gpd-at-and-above-the-uniform-boundary).

For a smooth likelihood with one active linear constraint,
[OneBound](Local/OneBound.lean) gives the projected Gaussian fit jointly
with the exact selection indicator. Use `LocalLikelihood.bound_limit`
given consistency, or `global_bound_limit` for a convex restriction
with an exterior gap. [SkewStudentBound](Families/SkewStudentBound.lean)
applies it to every coordinate slice with free degrees of freedom at
$\nu=1$. See the [proof and build targets](../../research/asymptotics-coverage/pointwise-tools.md#one-active-bound).

For a moving support, [BoundMajorant](Face/BoundMajorant.lean)
allows a smooth upper likelihood agreeing with the exact criterion
on a shrinking ball. [FrechetBoundLaw](Families/FrechetBoundLaw.lean)
and [GEVBoundLaw](Families/GEVBoundLaw.lean) use this to prove joint
limits and exact shape selection. See the [comparison and target list](../../research/asymptotics-coverage/pointwise-tools.md#one-bound-with-moving-support).

With fixed positive Fréchet shape, [WindowRule](Local/WindowRule.lean)
selects a measurable maximizer on a shrinking ball. A feasible local
maximum is already strictly global. [FrechetFixedLaw](Families/FrechetFixedLaw.lean)
uses this to prove the Gaussian law with free threshold and either
fixed or free scale. [GEVFixedPositive](Families/GEVFixedPositive.lean)
transports the joint result to every positive held GEV shape. See
[the proof and target list](../../research/asymptotics-coverage/pointwise-tools.md#fixed-positive-shape).

A single `ExteriorGap` event compares all exterior trials to inside
trials. Use `Excludes.benchmark` for a fixed finite true log likelihood,
or `exteriorGap_of_benchmark` for a benchmark reached only as a supremum.
`ExteriorGap.restrict_near` localizes fits whose total loss is below
the linear margin with high probability. `ExteriorGap.restrict` handles
vanishing total loss and `ExteriorGap.global_of_compact` transfers
exact compact fits. See [Birnbaum–Saunders](Families/FatigueGlobal.lean)
for the physical sample, submatrix information and all six proper holds.

For regular fits, [FiniteSlice](Confine/Slice.lean) transfers a full-domain
gap to a restricted fit. [StrictConcavity](Local/StrictConcavity.lean)
and its [restriction](Held/StrictConcavity.lean) give simultaneous uniqueness
with probability tending to one. See [GB2 and Feller–Pareto](Families/GB2GlobalSlice.lean),
[fixed-scale generalized beta](Families/GenBetaFixedGlobal.lean) and
[the held lower shape](Families/GenBetaFixedHeld.lean). For two free endpoints
see [NSBetaBoth](Families/NSBetaBothPhysical.lean) and the
[proof guide](../../research/asymptotics-coverage/pointwise-tools.md#regular-coordinate-fits).

At a unit edge use [Contact](Threshold/Contact.lean) to reduce the joint
fit to a nuisance maximum at the sample minimum. [ContactLimit](Threshold/ContactLimit.lean)
transfers joint limits to exact global fits. [ParetoContactJoint](Families/ParetoContactJoint.lean)
gives the three Pareto III and IV applications. [ParetoClanContact](Families/ParetoClanContact.lean)
and [NSBetaContact](Families/NSBetaContact.lean) give five endpoint-only laws.
[NSBetaFullFit](Families/NSBetaFullFit.lean) and [FellerContactJoint](Families/FellerContactJoint.lean)
give four joint limits retaining the observation at the endpoint.
[ScalarPeak](Local/ScalarPeak.lean) transfers a quadratic approximation
to a global scalar maximum when superlevel sets are intervals.
See the [contact proof and targets](../../research/asymptotics-coverage/pointwise-tools.md#inclusive-contact)
and the [full-sample checks](../../research/asymptotics-coverage/pointwise-tools.md#full-sample-at-contact).

With only the endpoint free, start with the [global results and normalizations](../../research/asymptotics-coverage/pointwise-tools.md#one-free-endpoint).
[ParetoThresholdRegular](Families/ParetoThresholdRegular.lean) and
[ParetoThresholdLimits](Families/ParetoThresholdLimits.lean) give the
three rate regimes. [ParetoThresholdUnique](Families/ParetoThresholdUnique.lean)
controls all maximizers simultaneously. For the beta scale use
[GenBetaEndpointGlobal](Families/GenBetaEndpointGlobal.lean) and
[GenBetaEndpointEdgeGlobal](Families/GenBetaEndpointEdgeGlobal.lean).
[NSBetaEndpointGlobal](Families/NSBetaEndpointGlobal.lean) treats either
end of a translated or reflected beta sample.

For a held generalized beta endpoint, [GenBetaGammaGlobal](Families/GenBetaGammaGlobal.lean)
and [GenBetaGammaSelected](Families/GenBetaGammaSelected.lean) cover gamma truth
at nonunit upper shape. At unit upper shape with all shapes free,
[GenBetaRidgeSelection](Families/GenBetaRidgeSelection.lean) proves finite
selection over both faces with high probability.
[GenBetaRidgeJoint](Families/GenBetaRidgeJoint.lean) proves the joint
law of the gain, power exponent, sign and product rate.
[GenBetaRidgeExponents](Families/GenBetaRidgeExponents.lean) supplies the
two other logarithmic exponents. See the [proof guide](../../research/asymptotics-coverage/marks.md).
At a power law ending strictly below that endpoint,
start with [GenBetaSoftResult](Families/GenBetaSoftResult.lean). The
[proof guide](../../research/asymptotics-coverage/written.md#smaller-endpoint)
connects the approximate left gamma optimization, the Poisson width law
and the two tie preferences used to prove ordinary attainment probabilities.

For a free endpoint and nuisance parameters, [GenBetaJointGlobal](Families/GenBetaJointGlobal.lean)
proves a likelihood gap on the full positive domain and passes it to
each slice. The regular laws for physical observations are in
[GenBetaJointRegularGlobal](Families/GenBetaJointRegularGlobal.lean)
and [NSBetaJointRegular](Families/NSBetaJointRegular.lean). Both
families use [GenBetaJointLimits](Families/GenBetaJointLimits.lean)
for the critical and fractional laws. The [proof guide](../../research/asymptotics-coverage/pointwise-tools.md#one-beta-endpoint-with-free-nuisance-parameters)
explains the five-point recovery and the signs of the endpoint errors.

With a free threshold and one free Pareto coefficient,
[ParetoJointGlobal](Families/ParetoJointGlobal.lean) proves attainment,
consistency, uniqueness with high probability and all three limit laws
from three family inputs. With threshold and scale both free and all
shapes held, [ParetoScaleGlobal](Families/ParetoScaleGlobal.lean) supplies
the inputs and states regular efficiency and uniqueness, and
[ParetoScaleLimits](Families/ParetoScaleLimits.lean) gives the independent
endpoint and scale limits at exponents up to two.
The [proof guide](../../research/asymptotics-coverage/pointwise-tools.md#pareto-threshold-and-scale)
tracks the normalizations and the reusable steps.

For a free threshold and upper shape with scale held, see
[ParetoShapeGlobal](Families/ParetoShapeGlobal.lean) and
[ParetoShapeLimits](Families/ParetoShapeLimits.lean). The
[upper-shape argument](../../research/asymptotics-coverage/pointwise-tools.md#pareto-threshold-and-upper-shape)
uses the same generic theorems.
The variance simplifies to the squared upper shape for Pareto IV
in both mixed-rate regimes.

For the [common pointwise arguments](../../research/asymptotics-coverage/pointwise-tools.md)
choose the theorem according to the remaining proof obligation.

* [OneSidedCurvature](Edge/OneSidedCurvature.lean) and
  [CurvatureSelection](Edge/CurvatureSelection.lean) identify a localized
  local maximum with any localized fit scoring at least as well.
  [EndpointCurvature](Edge/EndpointCurvature.lean) gives Pareto and beta bounds.
* [ExactSelection](Face/ExactSelection.lean) relates exact face membership
  to the sign of an inward score. `ExactSelection.region_probability` in
  [Face.Halfspace](Face/Halfspace.lean) gives the limiting selection
  probability of any region with null frontier, and
  [Face.Comparison](Face/Comparison.lean) `cone_law` is the local law on a cone.
* [Argmax.Window](Argmax/Window.lean) is the argmax continuous mapping
  theorem with compact windows, marks (`marked_winner`) and report uniqueness.
* [MovingArgmax](Basic/MovingArgmax.lean) uses comparison trials and upper
  bounds along maximizing sequences. [Edge.Arrivals](Edge/Arrivals.lean)
  holds the rate-one arrival process and the exponential race;
  [OrderedArrivals](Edge/OrderedArrivals.lean)
  and [ArrivalSums](Edge/ArrivalSums.lean) give coupled endpoint limits.
  [SmoothingWinner](Basic/SmoothingWinner.lean) `Winner`/`series_winner`
  is the hard-versus-soft winner statement.
* [Edge.Joint](Edge/Joint.lean), [Edge.RareWindow](Edge/RareWindow.lean) and
  [Edge.WindowMixed](Edge/WindowMixed.lean) give the product law of a rare
  endpoint window and a regular score.
* [MonotoneClosure](Geometry/MonotoneClosure.lean) controls weak limits
  of densities with uniformly bounded numbers of monotonicity cuts.

## Regular routes

Most regular families follow one path. They supply a `LocalLikelihood`
(local derivatives with an integrable Hessian envelope) and
`ScoreMoments`, prove a likelihood gap (`Excludes`) off a compact
neighbourhood, and get consistency from `consistent_of_positive_excludes`
in [Confine.Basic](Confine/Basic.lean). [Held.Limit](Held/Limit.lean)
and [Held.CoordinateGeneral](Held/CoordinateGeneral.lean) then give
efficiency on the full domain or on any held coordinate slice.

Every regular local step is one theorem, [Local.Law](Local/Law.lean). A
consistent near-maximizer whose rescaled log likelihood is
`⟨S_n,h⟩ - ⟨Jh,h⟩/2` up to `ε(1+‖h‖²)` on a shrinking window satisfies
`√n(θ̂-θ) - b_n → 0`, where `b_n = J⁻¹S_n`, or more generally any oracle
from which the quadratic grows on the feasible set, such as a cone projection.
The remainder providers differ only in how they prove `LocalExpansion`.
The Hessian-envelope route instead solves the score equation
(`LocalLikelihood.mle_limit_of_small_score`).

File counts are the `Families/` files that mention the hypothesis
structure, other than the route's own files (`C1*`, `RelativeScoreLLN`,
and the former `MovingSupportSlack`). They are `grep` counts from 18 December 2026.

| Route | Hypotheses | Entry theorem | Families |
| --- | --- | --- | ---: |
| Hessian envelope, gap consistency, holds | `LocalLikelihood`, `ScoreMoments`, `Excludes` gaps for `consistent_of_positive_excludes` | `LocalLikelihood.efficient`, `NearLocal.efficient_near`, `Held.mle_limit_of_consistent`, `Held.mle_limit_confined`, `Held.coordinate_mle_limit_confined` | 64 (75 use the gap, 73 import `Held`) |
| Local law, chaining | `Chaining.C1LocalLikelihood`, an L⁴-Lipschitz remainder in dimension below four | `C1LocalLikelihood.mle_limit`, `near_mle_limit` | 2 |
| Local law, peeling | `Chaining.PeelingLocalLikelihood` with `PeelingBound`, or `ShellLocalLikelihood k` | `PeelingLocalLikelihood.mle_limit`, `near_mle_limit`, `ShellLocalLikelihood.optimized_error` | 10 |
| Local law, relative score envelope | `RelativeScoreLLN.LocalData`, a score differentiable at the truth with a relative Lipschitz envelope | `LocalData.near_mle_limit` | 17 |
| Local law, moving support | Criterion values at the estimate and oracle on events of probability tending to one | `MovingSupport.limit_of_local_comparison`, `limit_of_local_comparison_slack` | 9 |
| Concave | `RegularConcaveLikelihood`: concavity, score moments, pointwise local quadratic expansion | `RegularConcaveLikelihood.mle_limit` | 10 |
| Wald and local | `WaldLocalLikelihood`: Wald or block-Wald consistency, `LocalLikelihood`, score limit | `WaldLocalLikelihood.mle_limit` | 7 |
| Change of coordinates | `Reparam.ReparametrizedLikelihood`: a regular concave source and a diffeomorphic parameter map | `Reparam.ReparametrizedLikelihood.mle_limit` | 1 (`InvGauss`) |

Consistency by compactification uses `BlockWaldCondition.consistent`
(7 families) or `WaldCondition.consistent` (one family, `CauchyLocation`).
Exact maximizers (`MaximizesInProbability`) are near-maximizers
(`MaximizesInProbability.near` in [Local.Near](Local/Near.lean); the same fact
as `LocalLaw.nearMaximizes_of_maximizes`). In the local routes the score is
the gradient at the truth. The generic theorems accept a specified score
limit law, so the scalar route can use `gaussianReal` directly. Euclidean
routes can use `ScoreMoments.inverse_information_clt` for the vector score.

## Adding a family

- Define the observation law, parameter domain and truth, log density,
  score at the truth, and Fisher information in the reported coordinates.
- Prove a named identity relating the Fisher information to the score
  covariance (equivalently, the variances of all score projections).
  Supply the selected route's fields, including the information identity
  after any coordinate change.
- State the limit for every measurable sequence maximizing with probability
  tending to one. Include consistency and the centered root-sample-size
  Gaussian limit with inverse true Fisher information. Keep measurable
  existence as a separate claim when the family has such a construction.
- Import the narrowest module that provides the route. Keep public statements
  stable when rebuilding the library. Proofs may change freely.
- For parallel work, add only new files in your assigned family folder.
  The coordinator edits `Asymptotics.lean` and integrates changes to shared
  modules.
