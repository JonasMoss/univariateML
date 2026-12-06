# TASK-688 — support-change leftovers and ST at SN

2026-12-06. Worktree `asymp-supp3`, branch `codex/asymp-supp3`.

## Disposition

One new full global estimator limit at the requested nonsymmetric
skew-normal truth. The ST result uses the actual extended ST chart
and is not a conditional local limit. Five new family modules also
supply intermediate results for the Bhatt, half-t, double-Pareto and
Tukey lambda problems. **The remaining estimator limits are not proved.**
No rate-only result or truth-score CLT is counted as a closed estimator
row. The problems below are outstanding mathematical obligations, not
proofs that the limits cannot exist.

## ST at SN: nonsymmetric finite-information face — closed

The fitting restriction is df >= 1, hence the closed reciprocal-df
interval [0,1]. The reported chart is (xi, omega, alpha, 1/nu),
with ordinary scale omega (not log-scale). At finite nonzero alpha,
the prior information theorem proves positive definite covariance
of the actual four coordinate scores. Location and scale components
are (z-alpha M)/omega and (-1+z²-alpha z M)/omega, the slant
component is z M, and the fourth is
(z⁴-2z²-1)/4 + M alpha z (1-(2+alpha²)z²)/4,
where z=(x-xi)/omega and M=phi(alpha z)/Phi(alpha z).
Information is the existing `SkewStudentNormalInformation.information`
in those coordinates, not the matrix for log-scale or raw df.

The earlier `Twopiece2NormalConfine.competitive_consistent` excludes
location/scale escapes (including scale collapse) and both slant
infinities via the two positive normal-truth tails; finite chart
boxes include the normal seam and are separated by normalized
square-root ratios and identifiability. The new direct consistency
proof transfers actual global maximization to that chart, with
zero comparison slack, and transfers back by the continuous unchart
map. At symmetry the nuisance scores remain collinear, and the
four-dimensional positive-information argument does not apply.

Locally the prior standardized polynomial Lipschitz bound is now
transferred explicitly to the physical chart, with B(x)=C(1+x²)^13.
All sixth moments of B under the normal truth are finite by the
normal density envelope. The score is proved to be the actual
Fréchet derivative of the extended criterion. The derivative norm
bound follows from the feasible-sided directional derivative,
using the sign of the fourth coordinate. For t=1/nu <= 1/64 the
log-kernel exponent is bounded by
-32 log(1+z²/64); concavity of log proves the bound uniformly down to
zero reciprocal df. Combining this with bounded nuisance coordinates
gives chart-density <= K/(1+x²)^32. The normalized likelihood
ratio identity is exact; the square of B times the ratio is bounded
by K C²/[f_truth(x)(1+x²)^6], which is integrable after multiplication
by the truth density. No unproved domination, derivative, information,
or consistency hypothesis is used in the limit.

The local route is `Chaining.nonsmooth_face_mle_limit` (clamped
criterion, strict local differentiability, residual-class chaining,
normalized mean expansion and tangent argmax). The tangent
is exactly the halfspace v[3]>=0. Consequently the stated Gaussian
with covariance I^{-1} is projected in the I-metric onto the appropriate
halfspace; the normal seam is an admissible closure competitor.
Measurable exact closure maximization with failure probability tending
to zero is the only estimator assumption, not a local root or a
rate assumption. The result covers the finite-information, nonzero
skew target specified on the card. It does not cover the singular
symmetric ST-at-normal problem.

**Supp3STDirectLip.mle_limit_nonsymmetric**
```lean
theorem mle_limit_nonsymmetric {p : N} (hp : p∈Singular.SkewNormal.directDomain) (ha : p 2≠0)
    (sample : IIDSample P (SkewNormalInterior.law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample ell Twopiece3NormalDirect.domain m) :
    Consistent P m.estimate (truth p) ∧
    let I := SkewStudentNormalInformation.information p
    let b := Face.argmax (C:=Face.tangent Twopiece3NormalDirect.domain (truth p))
      isClosed_closure (Face.zero_mem_tangent _ _ (truth_mem hp))
      (Chaining.faceInformation (SkewStudentNormalInformation.scoreMoments hp ha).posDef)
    TendstoInDistribution (rootNError m.estimate (truth p)) atTop
      (fun z : V ↦ b (Matrix.toEuclideanCLM (𝕜:=ℝ) I z)) (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹)
```

**Supp3STDirectLip.tangent_halfspace**
```lean
theorem tangent_halfspace {p : N} (hp : p∈Singular.SkewNormal.directDomain) :
    Face.tangent Twopiece3NormalDirect.domain (truth p)={v : V | 0≤v 3}
```

**Supp3STDirectLip.direct_consistent**
```lean
theorem direct_consistent {p : N} (hp : p∈Singular.SkewNormal.directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample ell Twopiece3NormalDirect.domain m) :
    Consistent P m.estimate (truth p)
```

**Supp3STDirectLip.density_tail_box**
```lean
theorem density_tail_box {c A : ℝ} (hc : 0<c) (hA : 1≤A) :
    ∃ C>0,∀ x : ℝ,∀ q : V, q∈Twopiece3NormalDirect.domain →
      c≤q 1 → q 1≤A → |q 0|≤A → q 3≤1/64 →
      SkewStudentCDF.chartDensity x (chart q)≤C/(1+x^2)^32
```

**Supp3STDirectLip.polynomial_box_lipschitz**
```lean
theorem polynomial_box_lipschitz {c A : ℝ} (hc : 0<c) (hA : 1≤A) :
    ∃ C≥0, ∀ x : ℝ, ∀ q r : V,
      q∈Twopiece3NormalDirect.domain → r∈Twopiece3NormalDirect.domain →
      c≤q 1 → c≤r 1 → |q 0|≤A → |r 0|≤A →
      |q 2|≤A → |r 2|≤A → q 3≤1/32 → r 3≤1/32 →
      |ell x q-ell x r|≤C*(1+x^2)^13*‖q-r‖
```

**Supp3STDirectLip.direct_derivative**
```lean
theorem direct_derivative {p : N} (hp : p∈Singular.SkewNormal.directDomain) (x : ℝ) :
    HasFDerivAt (ell x) (innerSL ℝ (SkewStudentNormalInformation.score p x)) (truth p)
```

**Supp3STDirectLip.ratio_normalized**
```lean
theorem ratio_normalized {p : N} (hp : p∈Singular.SkewNormal.directDomain)
    {q : V} (hq : q∈Twopiece3NormalDirect.domain) :
    (∫ x,exp (ell x q-ell x (truth p)) ∂SkewNormalInterior.law p)=1
```

## Bhatt normal member and uniform faces

For the normal member with free sigma the a² score is confounded
with scale; the held-sigma n^(1/4) result from the previous task
cannot be used for free sigma. At unit total variance let t=a/sigma,
sigma=(1+t²/3)^(-1/2), a=t sigma. The exact variance identity,
actual contrast transfer, and fourth-order log remainder are proved.
The cancelling term is -(x⁴-6x²+3)/180 in the t⁴ coordinate. Its
mean is zero, its scale cross moment is zero, and its variance is
1/1350. The actual scalar truth-score CLT is proved. Raw a⁴ at
truth standard deviation s would have score divided by s⁴ and
information 1/(1350 s⁸); this follows by the usual physical
standardization but no free-scale fit limit is asserted here.
The candidate n^(1/8) width scale and induced n^(1/4) change in
reported sigma are not proved estimator rates.

The normal ratio integral is reused, and a joint smoothness proof for
the standardized log-normal convolution correction is supplied by the
compact parametric integral. The actual width derivative has a third
order Taylor expansion; the normalized first moment of the uniform
mixing coordinate has its own expansion and second-derivative bound.
Combining them proves the derivative remainder along the matched
chart, rather than merely differentiating a pointwise Taylor remainder.
The fourth-power score is proved by the right-hand quotient limit.

The remaining normal obligations are the full jointly C¹ fourth-power
chart including the scale/location nuisance variation, the normalized
mean expansion (with domination of the likelihood ratio over the joint
neighborhood), and the projected argmax and physical reported
coefficient transfer. Prior `BhattNormalConsistency.held_consistent`
and `full_domain_excludes` give global confinement including the
zero-noise uniform face, shrinking-width normal member and escaping
scale/location/width directions; these are not the missing local
quartic transfer. In particular an O(t^5) observation-level remainder
cannot simply be summed at t~n^(-1/8): its crude n t^5 upper bound
diverges. The derivative estimate is intended to allow the first-order
normalized/chaining route instead of an eighth-order brute-force
expansion.

For uniform truth the sigma->0 escape is the actual covering-uniform
competitor. Prior `BhattFreeUniformFace` has free and held-centre
cover laws and a strict cap on finite winning width.
`BhattUniformLayer.local_likelihood_drift` has the deterministic
one-observation layer. What remains is the two-sided marked edge
process (not the ordinary Fisher matrix), its uniform tail envelope
and rate localization for positive-noise candidates, and exact
finite-versus-zero-noise global selection. None of the four target
Bhatt rows is promoted.

**Supp3BhattVarianceChart.variance_identity**
```lean
theorem variance_identity (t : ℝ) :
    (scale t)^2+(width t)^2/3=1
```

**Supp3BhattVarianceChart.physical_contrast**
```lean
theorem physical_contrast {t : ℝ} (ht : 0≤t) (x : ℝ) :
    fitLog x (width t,0,scale t)-fitLog x (0,0,1)=
      H (x*sqrt (1+t^2/3)) t-x^2*t^2/6+log (1+t^2/3)/2
```

**Supp3BhattVarianceChart.quartic_log_bound**
```lean
theorem quartic_log_bound {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (x : ℝ) :
    |fitLog x (width t,0,scale t)-fitLog x (0,0,1)-t^4*score x|≤
      (500*(B (x*sqrt (1+t^2/3)))^5+(x^4+2*x^2)/270+x^4/1620+1)*t^5
```

**Supp3BhattVarianceChart.score_moments**
```lean
theorem score_moments :
    (∫ x, score x ∂gaussianReal 0 1)=0 ∧
    (∫ x, (x^2-1)*score x ∂gaussianReal 0 1)=0 ∧
    (∫ x, (score x)^2 ∂gaussianReal 0 1)=1/1350
```

**Supp3BhattVarianceChart.width_derivative_taylor**
```lean
theorem width_derivative_taylor {z t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    |R1 z t-2*t*widthSqScore z-4*t^3*quartic z|≤500*(B z)^5*t^4
```

**Supp3BhattVarianceChart.matched_derivative_bound**
```lean
theorem matched_derivative_bound {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (x : ℝ) :
    |matchedD x t-4*t^3*score x|≤
      (500*(B (x*sqrt (1+t^2/3)))^5+8*|x| *(B (x*sqrt (1+t^2/3)))^2+
        (2*x^4+4*x^2)/135+x^4/405+1)*t^4
```

**Supp3BhattVarianceChart.fourth_power_score**
```lean
theorem fourth_power_score (x : ℝ) :
    Tendsto (fun u : ℝ ↦ matched x (tOfU u)/u) (𝓝[>] 0) (𝓝 (score x))
```

**Supp3BhattVarianceChart.quartic_score_clt**
```lean
theorem quartic_score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (law (0,0,1))) :
    TendstoInDistribution (normalizedScore s score)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((1/1350:ℝ).toNNReal))
```

## Half-t

Previous `HalfTMovingEndpoint.finite_fit_endpoint` forces the endpoint
of every attained positive-nuisance global fit to be the sample
minimum. Edge density at truth is positive and the n-rate exponential
endpoint limit is proved in that file. The shape branch restriction
df>=1 comes from scale-collapse control; df<1 at nominal interior
truth is incompatible (previous `HalfTEndpointPerturbation.below_one_incompatible`).
The shape->infinity route is the half-normal with the same endpoint.
The endpoint perturbation bound available on df>=1 controls the
log likelihood by 2*(m-mu)*sum(x_i-mu)/sigma²; it is not a uniform
nuisance-envelope proof for potentially escaping sigma or a proof of
the negligible derivative perturbation.

At standardized half-normal truth the prior scale/inverse-df
information is [[2,2],[2,7/2]] in log-scale and reciprocal df.
Subtracting the scale score from shape gives the efficient
(x⁴-6x²+3)/4, with variance 3/2 and zero scale covariance.
The new theorem is the joint law of n times the actual minimum
and the normalized efficient score, with the independent
Exponential and Gaussian factors. This is a score experiment, not
the law of a global MLE; physical scale score has the extra
1/sigma factor. For the interior regimes, nuisance consistency
after the random endpoint shift, root-n local score perturbation
and selection against the half-normal escape (and the df=1
constraint) remain. At the half-normal seam the joint nuisance
estimator projection and closure-selection transfer remain.
No row is closed.

**Supp3HalfTEfficient.efficient_moments**
```lean
theorem efficient_moments [IsProbabilityMeasure Q] :
    (∫ x, efficientScore x ∂Q)=0 ∧
    (∫ x, scaleScore x*efficientScore x ∂Q)=0 ∧
    (∫ x, (efficientScore x)^2 ∂Q)=3/2
```

**Supp3HalfTEfficient.normal_efficient_score_joint**
```lean
theorem normal_efficient_score_joint {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure (show 0<sqrt (2/Real.pi) by positivity)
    TendstoInDistribution (fun (n:ℕ) ω ↦ ((n:ℝ)*sampleMin s n ω,
      normalizedScore s efficientScore n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (sqrt (2/Real.pi))).prod (gaussianReal 0 ((3/2:ℝ).toNNReal)))
```

## Double-Pareto faces

The exact existence library profiles log-data at the kink. The
left rate -> infinity gives Pareto, the reflected right rate ->
infinity gives power; collapse of both rates at identical data is
not a probability-law face. At Pareto truth the log-data are
exponential with surviving rate b and the boundary profile involves
the integrated count S(v)=sum_i (v-n*x_i)_+.
The earlier `DoubleParetoBoundary.heldRight_local_contrast_limit`
has b*v-A*S(v)-b/A and optimizing A gives b*v-2*sqrt(b*S(v)).
The earlier all-free local profile has the same square-root
edge penalty with the surviving bulk fitted rate; exact reflection
gives the power case. The surviving rate has exponential bulk
information 1/b² when free; the edge is not a Fisher coordinate.

The new deterministic theorem proves an interval between two
successive edge marks cannot hide a larger value of the limiting
profile: integrated count is affine on that interval and the
profile is convex. This helps reduce the stochastic maximization
to the knots plus the hard Pareto competitor; it is not a claim
that every finite empirical maximizer enjoys the same limit.
Prior `DoubleParetoFaceCompetition.competitive_knot_bound` is a
necessary upper bound on the integrated count of competitive knots.
Prior `DoubleParetoBoundaryLaplace.edge_sum_laplace` and box counts
give pointwise edge laws. Still needed: uniform localization for
winning knots (including the transition from macroscopic to n-scale
windows), joint convergence on a finite window with the surviving
bulk score, Poisson knot winner existence/uniqueness, and the actual
finite/face argmax transfer. The reflected and held-rate rows inherit
the same unresolved stochastic selection, not a new regular Wald law.

**Supp3DoubleParetoProfile.affine_profile_convex**
```lean
theorem affine_profile_convex {b k d : ℝ} (hb : 0<b) :
    ConvexOn ℝ {v : ℝ | 0≤k*v+d}
      (fun v ↦ b*v-2*sqrt (b*(k*v+d)))
```

**Supp3DoubleParetoProfile.knot_interval_max**
```lean
theorem knot_interval_max {n : ℕ} (x : Fin n→ℝ) {b A B v : ℝ}
    (hb : 0<b) (hv : v∈Icc A B)
    (hgap : ∀ i, (n:ℝ)*x i≤A ∨ B≤(n:ℝ)*x i) :
    b*v-2*sqrt (b*edgeSum x v)≤
      max (b*A-2*sqrt (b*edgeSum x A)) (b*B-2*sqrt (b*edgeSum x B))
```

## Tukey lambda

Previous bounded-truth confinement and the finite-data existence
library govern location, scale and shape escapes (including
scale collapse). Held positive shape and scale impose the exact
feasible location interval. For 1/2<lambda<1 the actual physical
score has the inverse-distance pole plus a quantitatively weaker
residual, and `TukeyFractionalLocation.fractionalLocation_tight`
gives the actual held-scale location rate by exact interval
confinement. The sign/nearest-distance split is proved previously;
the signed compensated shifted Poisson score/root law remains
missing. With both endpoints free this becomes a joint experiment;
with shape free the fixed-endpoint regular score, constraints and
mixed-rate expansion must be joined. At lambda=1/2 the previous
joint truth score CLT is not yet a uniform mixed-rate likelihood
expansion. The critical rate is sqrt(n log n) for endpoints,
with root-n regular shape; for the fractional range it is n^lambda
for endpoints and the ordinary root-n scale for fixed-endpoint
shape. These are not all proved global estimator rates.

For lambda>2 the actual smooth-jump contact law is already covered
by the previous BV proof; 1<lambda<2 is U-shaped and the exact
finite optimizer is one of two feasible endpoints (previous
`heldScale_ushaped_endpoint_selection`). To compare their heights
one cannot simply extend the BV or finite-information CLT argument
through the singular range. The new theorem gives the signed
quantile-score edge limit u^(2-lambda) S(u) -> -(lambda-1).
The quantile score square has infinite integral for
1<lambda<=3/2; this is proved by domination of the nonintegrable
power u^(2(lambda-2)). Thus distinct stable/critical Gaussian and
finite-variance subranges must be handled rather than treating the
whole U-shaped interval as a smooth jump. The new infinite-information
theorem is an obstruction to the ordinary Gaussian sign shortcut,
not a proof that a location estimator limit does not exist.
Contact-height comparison and the selected endpoint law remain open.

At the uniform representations lambda=1 or 2, the principal branch
excludes the shape-two alias as already proved by
`TukeyPrincipalAlias.alias_two_incompatible`. The held slices
with shape free need the actual constrained shape-one mixed-rate
argmax, including endpoint feasibility and root-n shape. The
previous `TukeyUniformShapeScore` establishes positive fixed-endpoint
shape information, not the complete estimator law. Neither rate row
is promoted.

**Supp3TukeyJumpScore.left_score_edge**
```lean
theorem left_score_edge {l : ℝ} (hl : 1<l) (h2 : l<2) :
    Tendsto (fun u : ℝ ↦ u^(2-l)*jumpLogSlope l u) (𝓝[>] 0) (𝓝 (-(l-1)))
```

**Supp3TukeyJumpScore.jump_score_infinite_second_moment**
```lean
theorem jump_score_infinite_second_moment {l : ℝ} (hl : 1<l) (hcrit : l≤3/2) :
    ¬ IntegrableOn (fun u : ℝ ↦ (jumpLogSlope l u)^2) (Ioo 0 1)
```

## Validation

All checks used the requested wrapper, `nice -n 10`,
`LEAN_NUM_THREADS=1`, from `dev/lean`. The initial prerequisite
umbrella build was necessary because prior task object files were
missing in this worktree (the direct ST check failed on
Twopiece3NormalStandardLip.olean). The first prerequisite build
timed out at the prescribed 1200 seconds; peak RSS 2,012,416 KiB,
exit 124. Retrying the prerequisite build resumed cached work and
passed 11,900 jobs, 241.70 s wall, peak RSS 1,976,492 KiB, exit 0.
No Mathlib rebuild or cache update requested.

| Direct Lean module (final successful direct check) | Wall time | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| Supp3STDirectLip | 0:05.01 | 2080600 | 0 |
| Supp3BhattVarianceChart | 0:08.51 | 1991356 | 0 |
| Supp3HalfTEfficient | 0:02.72 | 2088116 | 0 |
| Supp3DoubleParetoProfile | 0:02.75 | 2034436 | 0 |
| Supp3TukeyJumpScore | 0:03.07 | 2123664 | 0 |

The final integrated build temporarily imported all five new modules
in the umbrella import block, and then restored it byte-for-byte.

**Build completed successfully (11910 jobs).** Wall time 0:19.14, peak RSS 1749396 KiB, exit 0.

The requested `git diff --exit-code dev/lean/Asymptotics.lean`
returned zero after restoration. Main theorem axiom audits print
only propext, Classical.choice, Quot.sound. There are no proof
escapes in the final modules. No changes to existing tracked source
files, coverage CSV, board, vendor, or existence library; no commit,
push, non-Lean build or lake update.

## Coverage ledger

23 distinct targeted CSV keys: 21 previously marked none and two
lean-rate. One new lean result for the specified finite-information
ST subcase, two existing rate rows, twenty still open. The existing
incompatible subcases are noted in their respective rows and are not
counted as closing the combined CSV rows.

| family | regime | point | status | theorem / outstanding obligation |
|---|---|---|---|---|
| st | all free | sn [atlas limit 1] | lean | Supp3STDirectLip.mle_limit_nonsymmetric (nonzero skew; singular symmetry excluded from this target) |
| bhatt | all free | a=0 normal member | open | Supp3BhattVarianceChart.fourth_power_score, matched_derivative_bound, quartic_score_clt; joint fourth-power chart, mean expansion and fit law remaining |
| bhatt | all free | unif [atlas limit 1] | open | BhattUniformLayer.local_likelihood_drift; two-sided stochastic contrast and localization, finite/face argmax remaining |
| bhatt | mu | a=0 normal member | open | Supp3BhattVarianceChart.fourth_power_score, matched_derivative_bound, quartic_score_clt; joint fourth-power chart, mean expansion and fit law remaining |
| bhatt | mu | unif [atlas limit 1] | open | BhattUniformLayer.local_likelihood_drift; two-sided stochastic contrast and localization, finite/face argmax remaining |
| ht | all free | interior | open | HalfTEndpointPerturbation.endpoint_shift_bound; below-one incompatible, nuisance confinement and joint regular transfer at df>=1 remaining |
| ht | all free | hnorm [atlas limit 1] | open | Supp3HalfTEfficient.normal_efficient_score_joint; full nuisance/endpoint fit transfer and closure selection remaining |
| ht | sigma | interior | open | HalfTEndpointPerturbation.endpoint_shift_bound; below-one incompatible, nuisance confinement and joint regular transfer at df>=1 remaining |
| dblpareto | all free | pareto [atlas limit 1] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| dblpareto | all free | power [atlas limit 2] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| dblpareto | left_rate | power [atlas limit 2] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| dblpareto | right_rate | pareto [atlas limit 1] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| tlambda | all free | lambda=1 or 2 (uniform representations) | open | TukeyPrincipalAlias.alias_two_incompatible; principal shape-one mixed-rate global fit remaining |
| tlambda | all free | lambda=1/2 | open | TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and constrained fit selection remaining |
| tlambda | all free | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |
| tlambda | lambda | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |
| tlambda | lambda+sigma | 1/2<lambda<1 | rate | TukeyFractionalLocation.fractionalLocation_tight; signed compensated crossing/root limit remaining |
| tlambda | lambda+sigma | lambda>=1 (away from uniform aliases) | rate | held_scale_location_interval_limit; heldScale_bv_contact_limit for lambda>2; Supp3TukeyJumpScore.jump_score_infinite_second_moment; U-shaped 1<lambda<2 height comparison remaining |
| tlambda | mu | lambda=1 or 2 (uniform representations) | open | TukeyPrincipalAlias.alias_two_incompatible; principal shape-one mixed-rate global fit remaining |
| tlambda | mu | lambda=1/2 | open | TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and constrained fit selection remaining |
| tlambda | mu | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |
| tlambda | sigma | lambda=1/2 | open | TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and constrained fit selection remaining |
| tlambda | sigma | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |

## Continuation

The historical ST ledger above counted the nonsymmetric result separately.
The corrected coverage interpretation is that the row contains both strata.
No new whole coverage row is closed in this continuation.

### ST at symmetry

New module `Supp3STSymmetric`. The SN cubic-centred chart is augmented
by reciprocal degrees of freedom t. At normal truth (m,s) the actual
log likelihood in this chart is differentiable at (truthAt m s,0),
even though its inverse cubic chart is not differentiable there.
Specifically:

```lean
theorem centered_derivative (x : ℝ) {m s : ℝ} (hs : 0<s) :
    HasFDerivAt (fun r : N×ℝ ↦ centeredEll x r.1 r.2)
      ((innerSL ℝ (Singular.SkewNormal.symmetryScore x m s)).comp
          (ContinuousLinearMap.fst ℝ N ℝ) +
        reciprocalScore x m s • ContinuousLinearMap.snd ℝ N ℝ)
      (truthAt m s,0)

theorem scoreMoments : ScoreMoments (gaussianReal 0 1) efficientScore information
```

The reciprocal score is (z⁴−2z²−1)/4. Subtracting the ordinary normal
scale score yields H4(z)/4. The efficient information at standardized
truth is diagonal (1,2,1/6,3/2) for location, scale, normalized cubic skew,
and reciprocal df. The latter is a one-sided coordinate. The candidate
rates are root-n in the corrected chart, with n^(1/6) for direct skew
and location displacement and n^(1/3) for ordinary scale displacement.
These are chart predictions, not proved estimator rates. The existing
ST global escape confinement continues to apply. The new pointwise
reciprocal remainder is uniform in the relative approach of the four
coordinates, but does not constitute a uniform empirical estimate.

**Remaining obstruction:** a stochastic shell bound on the mixed
reciprocal-df/cubic-skew remainder. Direct C1 in ordinary skew does not
imply a locally Lipschitz derivative in cubic skew away from the seam.
The centered derivative at truth and finite information alone therefore
do not establish the constrained argmax limit. A combined row theorem
would require that bound and the resulting estimator transfer.

### Bhatt normal member

New module `Supp3BhattFourthC1`. Let t=a/noise, u=t⁴. Use total standard
deviation sqrt(noise²+a²/3) as the scale coordinate. The previous
`Supp3BhattVarianceChart` pointwise calculation is now upgraded to a
joint C1 extension of the variance-matched log correction in (x,u).
For positive u the extension is the actual matched contrast and for
nonpositive u it is u times the quartic score −H4(x)/180. Both partial
derivatives are bounded on the seam and throughout u∈[0,1] by an
explicit fifth-degree observation envelope.

```lean
theorem correction_C1 : ContDiff ℝ 1 correction

theorem derivative_box {Z : ℝ} (hZ : 1≤Z) {x u : ℝ}
    (hx : |x|≤Z) (hu : u∈Icc (0:ℝ) 1) :
    |obsDerivative (x,u)|≤3*(1+Z)^5 ∧
    |shapeDerivative (x,u)|≤20000*(1+Z)^5

theorem correction_box_lip {Z : ℝ} (hZ : 1≤Z) {r q : ℝ×ℝ}
    (hr : r∈Icc (-Z) Z ×ˢ Icc (0:ℝ) 1)
    (hq : q∈Icc (-Z) Z ×ˢ Icc (0:ℝ) 1) :
    ‖correction r-correction q‖≤20003*(1+Z)^5*‖r-q‖
```

The C1 proof includes the derivatives on both sides of u=0, not just
a one-sided expansion. Normalization and density bounds for the
actual physical family, and global consistency, remain available in
the earlier Bhatt modules. In this chart the expected information
at standardized truth is diagonal (1/1350,1,2) for quartic shape,
location, total scale. The proposed physical rates are n^(1/8) width,
n^(1/4) noise displacement, root-n location. No new estimator limit
has been established.

**Remaining normal-member obstruction:** the normalized mean expansion
and global-fit transfer for the composed quartic-location-total-scale
criterion (and its location-held slice). The new correction C1 and
box envelope remove the preceding seam differentiability difficulty.
The two uniform-member rows still require localization and selection
of the stochastic layer contrast.

### Half-t, double-Pareto, Tukey lambda

No additional verified theorem for these families in this continuation.
The earlier established components are retained. The precise unresolved
steps are:

* HT interior (all free and sigma): joint nuisance confinement on the
  df≥1 branch under the sample-minimum endpoint shift, with the below-one
  incompatible stratum separately proved. At the half-normal face the
  remaining step is transfer of the efficient normal score and endpoint
  law to the jointly fitted nuisance parameters, including the admissible
  reciprocal-df closure.
* Double-Pareto, both mirror faces and the one-rate-held slices: uniform
  localization of the actual global winning knot profile, to establish
  selection between finite and face competitors. The finite sample
  knot maximization identity is not a stochastic winner theorem.
* Tukey lambda rate rows: for 1/2<lambda<1 the unresolved step is convergence
  and uniqueness of the signed compensated shifted-score crossing; for
  1<lambda<2 the unresolved step is comparison of the two endpoint-contact
  heights, including the non-square-integrable jump-score regime. The
  rate results remain rate results. At critical lambda=1/2 the mixed-rate
  likelihood expansion needs a uniform empirical remainder; for the
  other fractional rows the joint shifted marked-score law is missing.
  For the uniform representations the principal shape-one global
  selection remains unresolved; the alias incompatibility is unchanged.

These are open proof obligations, not impossibility theorems. The
continuation has not discharged the requested complete estimator limits.

### Updated coverage ledger

23 distinct keys; 21 open and two rate. No new full row closure.

| family | regime | point | status | theorem / outstanding obligation |
|---|---|---|---|---|
| st | all free | sn [atlas limit 1] | open | Supp3STDirectLip.mle_limit_nonsymmetric; Supp3STSymmetric.centered_derivative, scoreMoments; symmetric stochastic shell bound unresolved |
| bhatt | all free | a=0 normal member | open | Supp3BhattFourthC1.correction_C1, correction_box_lip; normalized joint-chart mean expansion and actual fit law remaining |
| bhatt | all free | unif [atlas limit 1] | open | BhattUniformLayer.local_likelihood_drift; two-sided stochastic contrast and localization, finite/face argmax remaining |
| bhatt | mu | a=0 normal member | open | Supp3BhattFourthC1.correction_C1, correction_box_lip; normalized joint-chart mean expansion and actual fit law remaining |
| bhatt | mu | unif [atlas limit 1] | open | BhattUniformLayer.local_likelihood_drift; two-sided stochastic contrast and localization, finite/face argmax remaining |
| ht | all free | interior | open | HalfTEndpointPerturbation.endpoint_shift_bound; below-one incompatible, nuisance confinement and joint regular transfer at df>=1 remaining |
| ht | all free | hnorm [atlas limit 1] | open | Supp3HalfTEfficient.normal_efficient_score_joint; full nuisance/endpoint fit transfer and closure selection remaining |
| ht | sigma | interior | open | HalfTEndpointPerturbation.endpoint_shift_bound; below-one incompatible, nuisance confinement and joint regular transfer at df>=1 remaining |
| dblpareto | all free | pareto [atlas limit 1] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| dblpareto | all free | power [atlas limit 2] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| dblpareto | left_rate | power [atlas limit 2] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| dblpareto | right_rate | pareto [atlas limit 1] | open | Supp3DoubleParetoProfile.knot_interval_max; joint rate localization, path law and finite/face winner remaining |
| tlambda | all free | lambda=1 or 2 (uniform representations) | open | TukeyPrincipalAlias.alias_two_incompatible; principal shape-one mixed-rate global fit remaining |
| tlambda | all free | lambda=1/2 | open | TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and constrained fit selection remaining |
| tlambda | all free | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |
| tlambda | lambda | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |
| tlambda | lambda+sigma | 1/2<lambda<1 | rate | TukeyFractionalLocation.fractionalLocation_tight; signed compensated crossing/root limit remaining |
| tlambda | lambda+sigma | lambda>=1 (away from uniform aliases) | rate | held_scale_location_interval_limit; heldScale_bv_contact_limit for lambda>2; Supp3TukeyJumpScore.jump_score_infinite_second_moment; U-shaped 1<lambda<2 height comparison remaining |
| tlambda | mu | lambda=1 or 2 (uniform representations) | open | TukeyPrincipalAlias.alias_two_incompatible; principal shape-one mixed-rate global fit remaining |
| tlambda | mu | lambda=1/2 | open | TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and constrained fit selection remaining |
| tlambda | mu | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |
| tlambda | sigma | lambda=1/2 | open | TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and constrained fit selection remaining |
| tlambda | sigma | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted scores and tangent fit selection remaining |

### Continuation validation

| Check | Wall time (s) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| Supp3STSymmetric direct | 5.83 | 1910700 | 0 |
| Supp3BhattFourthC1 direct | 12.14 | 1971988 | 0 |
| Integrated umbrella build | 20.22 | 1702088 | 0 |

Final build completed successfully (11972 jobs). All checks used
the prescribed CPU wrapper, nice level and LEAN_NUM_THREADS=1.
The final printed axiom dependencies are propext, Classical.choice,
Quot.sound only. Temporary imports were restored; the requested
git diff --exit-code on Asymptotics.lean returned zero. No board,
coverage, vendor or existence files were edited; no commits.
