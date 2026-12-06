# TASK-641 — jump endpoints with nuisance parameters in Lean

2026-12-02 · branch codex/asymp-jumps · **partial completion**

New module: [JumpReduction.lean](../../lean/Asymptotics/Threshold/JumpReduction.lean).
All theorem names below are in Asymptotics.Threshold unless qualified.
Five coverage rows were updated: four held-nuisance endpoint limits and the
Pareto II all-free nonexistence. No incomplete joint-limit row was promoted.
No commit or board edit was made.

## Corrections to the targets

- **Pareto II all free has no MLE.** With the endpoint at the sample minimum,
  choose a sufficiently small fixed positive shape and let scale go to zero.
  The log likelihood diverges. pareto2_free_unbounded proves divergence for
  every nonempty finite sample using shape \(1/(2n)\). This agrees with the
  dossier's explicit no-MLE hold mask. There can be no all-free MLE limit.
- **Inverse Pareto is not a jump-endpoint family.** Its support is
  \((0,\infty)\), independent of both coefficients. Its log density is
  \(\log\alpha+\log\theta-2\log x-(\alpha+1)\log(1+\theta/x)\).
  Reciprocation gives Lomax with rate \(\theta\), shape \(\alpha\), and a
  parameter-independent Jacobian. There is no estimated upper endpoint.
  The all-free and shape-held coverage rows consequently have incorrect
  support-change predictions. They were not edited because no full regular
  asymptotic theorem was proved for them. A regular Lomax inference/transfer
  task should correct them.
- **Half-t:** the dossier restricts estimated \(\nu\ge1\) with a free
  endpoint. True \(\nu=1\) is a boundary of that constrained problem,
  not a regular interior Gaussian nuisance case. Held positive \(\nu\),
  including values below one, is a separate regime.

## Generic reduction

For a lower endpoint \(\theta\), suppose the supported log density up to
a nuisance-dependent additive constant is \(g(x-\theta)\), with \(g\)
strictly decreasing on \([0,\infty)\). For every positive sample size its
feasible endpoint maximizer is the sample minimum \(M_n\).
endpoint_strict_improvement and jump_endpoint_argmax prove this by
pointwise comparison, for every feasible nuisance value, even when the
profile supremum is unattained. The corresponding upper-endpoint argument
uses reflection; the existing upper_endpoint_limit supplies the reflected
exponential law.

hnorm_excess_strictAnti, pareto2_excess_strictAnti,
hcauchy_excess_strictAnti and ht_excess_strictAnti discharge the four
monotonicity hypotheses.

Let \(s(t,x)\) be a nuisance influence score (e.g. inverse information
times likelihood score), valued in a real normed vector space. Suppose

- \(n(\hat\theta_n-\theta)=O_P(1)\);
- there exist \(r>0\) and a nonnegative measurable integrable envelope
  \(L\) such that \(\|s(t,x)-s(\theta,x)\|\le |t-\theta| L(x)\)
  for \(|t-\theta|\le r\).

Then
\[
 n^{-1/2}\sum_{i=1}^n\{s(\hat\theta_n,X_i)-s(\theta,X_i)\}=o_P(1).
\]

This is proved in **jump_score_perturbation_local** (the global-bound
version is jump_score_perturbation). The proof bounds the normalized
sum by \(|n(\hat\theta_n-\theta)|(n^{-1}\sum_i L(X_i))/\sqrt n\)
on the neighborhood event; LLN makes the second factor tight. Endpoint
tightness implies that leaving the neighborhood has vanishing
probability. jump_envelope_tight and jump_product_negligible establish
the two steps without requiring independence of the factors.

If the plug-in nuisance fit has the expansion
\[
 \sqrt n(\hat\eta_n-\eta_0)=
 n^{-1/2}\sum_{i=1}^n s(\hat\theta_n,X_i)+o_P(1),
\]
the result above and Slutsky give the same nuisance limit as the
known-endpoint score sum. jump_nuisance_transfer establishes a
bound-based marginal Slutsky step; jump_joint_transfer proves the joint
Slutsky step when the comparison coordinate already has a joint limit
with the endpoint and the discrepancy tends to zero in measure.

A known-endpoint asymptotically linear expansion **alone** does not
establish the plug-in estimator's expansion, even with a Lipschitz score
at the truth: global maximization can change branches or escape under
a perturbation. One needs consistency of the perturbed maximizer, an
appropriate uniform local expansion, or direct stability of the
estimator formula. These are distinct from the score-sum bound.

The remaining generic statement, jump_score_joint_open, is the exact
extreme/score product-limit target: for an iid sample with positive
right CDF slope \(f>0\), a measurable mean-zero score in \(L^2\), and
normalized-score CLT with law \(Q\),
\[
 (n(M_n-\theta),n^{-1/2}\sum_i s(\theta,X_i))
 \ \Longrightarrow\ \operatorname{Exp}(f)\otimes Q.
\]
This statement has a named sorry. Existing joint_of_independent requires
finite-sample independence, which the general extreme and score do not
have. The Pareto/power template uses exact exponential memorylessness
in a special coordinate.

For the marginal endpoint results, jump_density_slope proves the CDF
slope for a continuous nonnegative inside-support density on a lower
half-line via the interval-integral fundamental theorem of calculus,
then lower_endpoint_limit supplies the limit. The density-defined family
theorems take iid samples with the specified observation laws; their
probability-measure instances follow from HasLaw on the probability space.
Standalone construction/normalization theorems for these density laws
were not added (nor is normalization an extra hypothesis of the family
limit statements).

## Coverage by family and regime

“Held” lists coefficients **not** estimated. “Endpoint only” means that
the endpoint marginal is proved at the true data law and any attained
global MLE must use that endpoint; this is not a joint limit.

| Family | Held | Result / theorem | Status |
|---|---|---|---|
| hnorm | sigma | hnorm_endpoint_limit, rate \(\sqrt{2/\pi}/\sigma\); jump_endpoint_argmax | **Proved** |
| hnorm | mu | hnorm_known_scale_limit, hnorm_scale_consistency; existing Asymptotics.ExpFamily.Hnorm.mle_limit | **Proved** |
| hnorm | none | hnorm_fit_unique_ae, hnorm_endpoint_limit, hnorm_free_scale_limit, hnorm_scale_consistency | **Marginals and consistency proved**; hnorm_joint_limit_open pending product law |
| pareto2 | none | pareto2_free_unbounded | **Proved nonexistence** |
| pareto2 | scale + shape | pareto2_endpoint_limit, rate \(\alpha/\sigma\); jump_endpoint_argmax | **Proved** |
| pareto2 | scale | pareto2_held_scale_joint_open, shape variance \(\alpha^2\) | Endpoint only; joint law open |
| pareto2 | shape | pareto2_held_shape_joint_open, scale variance \(\sigma^2(\alpha+2)/\alpha\) | Endpoint only; joint law open |
| pareto2 | min (and optionally one other) | regular Lomax fit | Not proved here |
| hcauchy | sigma | hcauchy_endpoint_limit, rate \(2/(\pi\sigma)\); jump_endpoint_argmax | **Proved** |
| hcauchy | none | hcauchy_joint_open, scale variance \(2\sigma^2\) | Endpoint only; joint law open |
| hcauchy | mu | regular scale limit | Not proved here |
| ht | nu + sigma | ht_endpoint_limit, rate \(2\Gamma((\nu+1)/2)/(\Gamma(\nu/2)\sqrt{\nu\pi}\sigma)\); jump_endpoint_argmax | **Proved** |
| ht | nu | ht_held_shape_joint_open, scale variance \(\sigma^2(\nu+3)/(2\nu)\) | Endpoint only; joint law open |
| ht | sigma or none | free shape, moving endpoint | Endpoint only; nuisance consistency, information, expansion and joint law open; nu=1 boundary separate |
| ht | mu (and optionally one other) | regular held-endpoint fit | Not proved here |
| invpareto | none, scale, or shape | reciprocal Lomax with fixed support | Not a jump model; regular asymptotics not proved here |
| all | every coefficient | evaluation only | No estimation |

### Half-normal global consistency

The finite-sample theorem UnivariateML.HalfNormal.jointMLE says that on
nonconstant data the unique joint MLE is the minimum and residual RMS.
hnorm_fit_unique_ae connects the theorem to the iid estimator: the continuous
law is atomless and the first two observations differ almost surely.
The known-endpoint scale is the unique RMS maximizer with any positive
residual by UnivariateML.HalfNormal.heldLocation.

The direct route is a closed-form moment argument, not a conditional
Wald consistency hypothesis. hnorm_even_moment evaluates even residual
moments via the Gamma integral after translating restricted Lebesgue
measure. hnorm_squared_moments gives the mean \(\sigma^2\), second
moment \(3\sigma^4\), and variance \(2\sigma^4\) of the squared residual
and its finite \(L^2\) norm. The iid CLT and square-root delta method give
\(N(0,\sigma^2/2)\) for the known-endpoint scale error
(hnorm_second_moment_limit, hnorm_known_scale_limit).

For every nonempty finite dataset, hnorm_rms_lipschitz proves
\[
 |\mathrm{RMS}(x-a)-\mathrm{RMS}(x-b)|\le |a-b|
\]
using the reverse triangle inequality in Euclidean space.
Consequently \(\sqrt n\) times the difference of the RMS fits tends to
zero in measure, since endpoint error is \(O_P(1/n)\).
hnorm_rms_perturbation, hnorm_scale_transfer and hnorm_free_scale_limit
yield the unconditional scale marginal \(N(0,\sigma^2/2)\).
hnorm_scale_consistency proves consistency of both RMS fits by their
root-n tightness. No unproved moment, expansion or localization
hypothesis enters these completed marginal results.

### Other nuisance routes (not discharged)

- Pareto II held scale: \(\log(1+(X-\mu)/\sigma)\) is exponential with
  rate \(\alpha\). The unique known-endpoint shape MLE is the reciprocal
  sample mean, so global consistency can follow from the existing
  exponential-mean route (or scalar concavity). The plug-in fit uses
  \(\log(1+(X-M_n)/\sigma)\), not exactly the Pareto I log-gap estimator.
  Need the log perturbation bound, reciprocal delta step, and transfer
  of the exponential memorylessness joint law or the generic joint theorem.
- Pareto II held shape: strict concavity in log scale and the monotone
  scale score provide the route. Need high-probability attainment at the
  observed minimum (the collapse sign is positive eventually for fixed
  shape and unique sample minimum), root localization/consistency,
  score moments, information and the perturbed-endpoint expansion.
  The two-free-coordinate regular Lomax problem at held min is separate.
- Half-Cauchy and held-shape half-t: strict concavity in log scale when
  some residual is positive. The scale-root characterizations in
  UnivariateML.Family.Misc and SkewLSHalfT are finite-sample routes, not
  consistency proofs. Need a population-score sign bracket or concavity
  consistency proof, scale-root attainment with probability tending to
  one (critical sample contact multiplicity), score covariance /
  expected Hessian, and joint limit. Global consistency of these
  nuisance fits is not proved here.
- Half-t with free shape: additionally need uniform competing-face
  analysis (normal face, collapse exclusions, fitting restriction), global
  profile consistency, and bivariate information/expansion. The restriction
  boundary requires a constrained local limit.
- Inverse Pareto: complete regular Lomax global and local results and
  transfer along the fixed reciprocal sample map. Do not introduce an
  endpoint estimator.

## Open declarations

Six named sorry declarations, none used by a completed result:

1. **jump_score_joint_open**: extreme/score asymptotic independence for
   finite-second-moment iid vector score and positive right CDF slope.
2. **hnorm_joint_limit_open**: the independent product law
   \(\operatorname{Exp}(\sqrt{2/\pi}/\sigma)\otimes N(0,\sigma^2/2)\)
   for the explicit joint MLE. Consistency is discharged within its
   proof; only joint weak convergence remains.
3. **pareto2_held_scale_joint_open**: consistency and joint law of
   exponential endpoint and Gaussian shape; missing log-excess fit
   stability, scalar score/CLT and product transfer.
4. **pareto2_held_shape_joint_open**: consistency and joint law of
   exponential endpoint and Gaussian scale; missing consistency,
   local expansion and information.
5. **hcauchy_joint_open**: consistency and endpoint/scale joint law;
   missing scale consistency, moment/information and perturbation/
   expansion proofs, and product law.
6. **ht_held_shape_joint_open**: corresponding held-nu scale obligations.

The four nuisance-root statements assume measurable sequences maximizing
at the observed endpoint with probability tending to one (JumpMaximizes).
That is the repository's MLE limit theorem convention; high-probability
existence of such maximizing sequences remains a separate open item.
The free-shape half-t targets and regular inverse Pareto targets are not
represented by weakened joint statements; they remain open beyond the
noted monotonicity and extreme marginal results for half-t.

## Checks and resources

All iterative checks were from dev/lean/, one Lean invocation at a time,
with /usr/bin/time -f '%e s %M KB', the specified CPU wrapper,
nice -n 10 and LEAN_NUM_THREADS=1. No Mathlib rebuild, cache update,
C++/R/JS build or just command.

| Check | Wall time | Peak RSS |
|---|---:|---:|
| JumpReduction.lean final successful direct check | 4.53 s | 2,020,556 KB |
| JumpReduction.lean slowest attempted direct check | 5.77 s | 2,020,200 KB |
| JumpReduction.lean largest observed attempted-check RSS | 5.63 s | 2,023,288 KB |
| Final lake build Asymptotics with temporary import | 34.23 s | 1,808,812 KB |

Only one new module, so it is the slowest new module by definition.
The final lake log reports Built Asymptotics.Threshold.JumpReduction
(3.2s) and **Build completed successfully (8424 jobs)**, exit code zero.
There are six intentional sorry warnings and linter warnings, including
unrelated baseline ones. The temporary import was removed after the
build; git diff --exit-code dev/lean/Asymptotics.lean exited zero.


## Appendix: open statements (removed from Lean at merge)

The coordinator removed these six `sorry` placeholders from `JumpReduction.lean` at merge so that the merged library stays `sorry`-free; nothing proved depended on them. Exact statements, for the follow-up job:

```lean
/-- Open: asymptotic independence of the extreme and an iid score sum.
Finite-sample independence, used in the exponential model, is not assumed. -/
theorem jump_score_joint_open {E : Type*} [NormedAddCommGroup E]
    [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E]
    (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ + s) / s) (𝓝[>] 0) (𝓝 f))
    (score : ℝ → E) (hscore : Measurable score)
    (h2 : MemLp score 2 ν) (hmean : ∫ x, score x ∂ν = 0)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin sample n ω - θ), normalizedScore sample score n ω))
      atTop id (fun _ ↦ P) ((expMeasure f).prod Q) := by
  sorry -- open
```

```lean
/-- Open exact target for the half-normal joint law, for its closed-form
global MLE. The variance is in the reported scale coordinate. -/
theorem hnorm_joint_limit_open {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
    Consistent P (hnormRMS sample (sampleMin sample)) σ ∧
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError (hnormRMS sample (sampleMin sample)) σ n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure (Real.sqrt (2/Real.pi)/σ)).prod (gaussianReal 0 (σ^2/2).toNNReal)) := by
  refine ⟨(hnorm_scale_consistency hσ sample).2, ?_⟩
  sorry -- open
```

```lean
/-- Open held-shape half-t target. True nu is strictly positive; the
asymptotic sample-size condition for scale attainment is automatic for
atomless samples and fixed nu. -/
theorem ht_held_shape_joint_open {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (ν+1)/2 * Real.log (1+y^2/(ν*s^2))) (Ioi 0) m) :
    let f := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
    let := isProbabilityMeasure_expMeasure (show 0 < f by dsimp [f]; positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure f).prod (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal)) := by
  sorry -- open
```

```lean
/-- Open half-Cauchy joint target, in the location and reported scale chart. -/
theorem hcauchy_joint_open {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - Real.log (1+y^2/s^2)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (2/(Real.pi*σ))).prod (gaussianReal 0 (2*σ^2).toNNReal)) := by
  sorry -- open
```

```lean
/-- Open Pareto II shape inference with fixed scale and estimated threshold. -/
theorem pareto2_held_scale_joint_open {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y a ↦ Real.log a - (a+1)*Real.log (1+y/σ)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate α ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate α n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal)) := by
  sorry -- open
```

```lean
/-- Open Pareto II scale inference with fixed shape and estimated threshold. -/
theorem pareto2_held_shape_joint_open {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (α+1)*Real.log (1+y/s)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (σ^2*(α+2)/α).toNNReal)) := by
  sorry -- open
```

