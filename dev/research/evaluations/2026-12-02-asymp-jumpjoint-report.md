# TASK-642 — extreme/score independence and jump joint limits

## Result

The three priority targets are proved in
[JumpJoint.lean](../../lean/Asymptotics/Threshold/JumpJoint.lean):
the generic extreme/score product limit, the unconditional half-normal
joint limit, and the Pareto II held-scale joint limit. The latter does
not depend on the generic theorem. The known-endpoint Pareto II shape
estimator's consistency, Gaussian limit, influence expansion and
almost-sure unique maximization are also proved. Three additional
family targets remain as named sorries.

The preceding dependency audit gave exactly
[propext, Classical.choice, Quot.sound] for each of the five central
completed declarations. None uses sorryAx or depends on the remaining
open family statements.

## Statements proved

These Lean statements are copied verbatim from the checked module,
without their proof bodies.

### jump_score_joint

```lean
theorem jump_score_joint {E : Type*} [NormedAddCommGroup E]
    [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E]
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ + s) / s) (𝓝[>] 0) (𝓝 f))
    (score : ℝ → E) (hscore : Measurable score)
    (h2 : MemLp score 2 ν) (hmean : ∫ x, score x ∂ν = 0)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin sample n ω - θ), normalizedScore sample score n ω))
      atTop id (fun _ ↦ P) ((expMeasure f).prod Q)
```

### hnorm_joint_limit

```lean
theorem hnorm_joint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
    Consistent P (hnormRMS sample (sampleMin sample)) σ ∧
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError (hnormRMS sample (sampleMin sample)) σ n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure (Real.sqrt (2/Real.pi)/σ)).prod (gaussianReal 0 (σ^2/2).toNNReal))
```

### pareto2_held_scale_joint

```lean
theorem pareto2_held_scale_joint {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y a ↦ Real.log a - (a+1)*Real.log (1+y/σ)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate α ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate α n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal))
```

### pareto2_known_shape_limit

```lean
theorem pareto2_known_shape_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    let A := pareto2LogMean sample (fun _ _ ↦ μ)
    let C := fun (n : ℕ) ω ↦ (A n ω)⁻¹
    Consistent P C α ∧
      TendstoInDistribution (rootNError C α) atTop id (fun _ ↦ P)
        (gaussianReal 0 (α^2).toNNReal) ∧
      TendstoInMeasure P
        (fun n ω ↦ rootNError C α n ω - normalizedScore sample
          (fun x ↦ -(α^2)*(Real.log (1+(x-μ)/σ)-α⁻¹)) n ω)
        atTop (fun _ ↦ 0)
```

### pareto2_known_shape_maximizer_ae

```lean
theorem pareto2_known_shape_maximizer_ae {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P,
      let a := (pareto2LogMean sample (fun _ _ ↦ μ) n ω)⁻¹
      a ∈ Ioi 0 ∧ ∀ b ∈ Ioi (0 : ℝ), b ≠ a →
        (∑ i ∈ Finset.range n, (Real.log b-(b+1)*Real.log (1+(sample.obs i ω-μ)/σ))) <
        (∑ i ∈ Finset.range n, (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-μ)/σ)))
```

### joint_of_mixed_char

```lean
theorem joint_of_mixed_char {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → E}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {F : Measure ℝ} [IsProbabilityMeasure F] {Q : Measure E} [IsProbabilityMeasure Q]
    (hF : ∀ t : ℝ, 0 < F.real (Ioi t))
    (hmix : ∀ (t : ℝ) (u : E), Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' Ioi t),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((F.real (Ioi t) : ℂ)*charFun Q u))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) (F.prod Q)
```

## Proof of the generic product limit

Let $a_n=\theta+t/n$, $p_n=\nu((-\infty,a_n])$ and
$g_n(x)=\exp(i\langle s(x),u\rangle/\sqrt n)$, with
$A_n=\int g_n\,d\nu$. The proof works for every real $t$ and every
characteristic-function direction $u$.

1. **Endpoint mass and support.** jump_cdf_zero derives
   $\nu((-\infty,\theta])=0$ from the CDF slope.
   jump_threshold_mass gives $np_n\to f\max(t,0)$, and
   jump_threshold_ae gives $a_n<x$ eventually for almost every $x$.
   For nonpositive thresholds this includes the zero-mass case.
   The exponential survival limit follows from
   $(1-p_n)^n\to e^{-f\max(t,0)}$.
2. **Finite-sample factorization.** jump_restricted_product expands
   the minimum-tail event into the intersection of the $n$ observation
   tails. By iid integration, its mixed characteristic expectation is
   $(\int_{(a_n,\infty)}g_n\,d\nu)^n$. The unrestricted characteristic
   expectation is $A_n^n$ (scoreChar_unrestricted).
3. **Cancellation and quantitative bound.** jump_truncation_difference
   proves
   $$
   \left|\int_{(a_n,\infty)}g_n\,d\nu-(1-p_n)A_n\right|
   \le \int_{(-\infty,a_n]}|g_n-1|\,d\nu+p_n|A_n-1|.
   $$
   Both input complex numbers lie in the closed unit disk.
   jump_pow_difference proves the $n$-Lipschitz bound for their
   $n$th powers; jump_restricted_product_bound combines the two.
4. **Rare-region estimate.** scoreChar_bound uses
   $|e^{iv}-1|\le |v|$ and the inner-product bound.
   jump_restrict_cs applies Hölder at exponents $2,2$ to the
   restricted law. jump_rare_integral applies dominated convergence
   to the indicator-weighted squared score, dominated by the integrable
   $\|s\|^2$. Consequently scoreChar_rare_tendsto proves
   $$
   n\int_{(-\infty,a_n]}|g_n-1|\,d\nu
   \le \|u\|\sqrt{np_n}
   \left(\int_{(-\infty,a_n]}\|s(x)\|^2\,d\nu\right)^{1/2}
   \longrightarrow 0.
   $$
   Separately, scoreChar_mean_tendsto proves $A_n\to1$ by
   dominated convergence using $|g_n|=1$. Thus
   $np_n|A_n-1|\to0$. Neither estimate requires a bounded score.
5. **Mixed characteristic limit.** jump_mixed_char combines the
   previous estimates with the assumed score CLT (via Mathlib's
   characteristic-function convergence) to give
   $$
   E\big[1_{\{n(M_n-\theta)>t\}}e^{i\langle S_n,u\rangle}\big]
   \longrightarrow e^{-f\max(t,0)}\,\varphi_Q(u).
   $$
6. **Joint weak convergence.** mixed_char_rectangle normalizes the
   pushforward of the restriction to each minimum-tail event (using an
   arbitrary probability-law fallback when its mass is zero). The
   event masses converge to a strictly positive exponential survival
   probability, so the normalized characteristic functions converge
   to those of $Q$. Mathlib's Lévy convergence theorem and Portmanteau
   yield tail-rectangle convergence with every nuisance continuity
   set. joint_of_mixed_char uses differences of first-coordinate
   upper tails to obtain convergence on $Ioc\times$ continuity-set
   rectangles. These form a pi-system and neighborhood basis:
   Mathlib's null-frontier thickening lemma gives arbitrarily small
   nuisance balls with null boundary. The probability-measure
   pi-system convergence theorem finishes the product limit.
   This works for vector-valued $Q$ including atoms, not just
   continuous scalar Gaussian laws.

There is no finite-sample independence assumption. The mean-zero
hypothesis is retained from the appendix statement; once the score CLT
is supplied, the independence argument itself does not use centering.

## Family routes

### Half-normal, both coefficients free

The previous module proves that the closed-form global MLE is the
sample minimum and residual RMS, with almost-sure uniqueness from
sample size two. Its raw even moments imply
$E[(X-\mu)^2]=\sigma^2$ and
$\operatorname{Var}((X-\mu)^2)=2\sigma^4$, and the centered second
moment is in $L^2$. Its scalar CLT and the positive right CDF slope
supply all hypotheses of jump_score_joint.

hnorm_joint_of_second_moment then applies the square-root delta
remainder at $\sigma^2$ and the Gaussian linear-map identity. The
RMS inequality
$|\operatorname{RMS}(x-a)-\operatorname{RMS}(x-b)|\le |a-b|$
and the tight $n$-scaled endpoint error give the negligible
plug-in effect. jump_joint_transfer preserves the joint,
not just marginal, law. Known and free endpoint RMS consistency
and finite-sample global-MLE identification are proved in
JumpReduction.lean.

### Pareto II, scale held

The proof uses the exact exponential route rather than the generic
score theorem. For true threshold $\mu$ and held scale $\sigma$,
pareto2_log_law and pareto2Logs give the iid rate-$\alpha$
exponential sample
$$
Z_i=\log(1+(X_i-\mu)/\sigma).
$$
pareto2_min_log and pareto2_min_exp relate the original minimum
exactly to the exponential minimum. The latter is independent of
the exponential gap-based shape estimator (the existing
exponential_indep_min_shape), whose variance is $\alpha^2$.

pareto2_shape_maximizer proves strict global maximization by the
reciprocal mean whenever the summed log excess is positive. The
known-endpoint estimator is almost surely the unique maximizer
for every positive sample size (pareto2_known_shape_maximizer_ae).
The exponential mean CLT and reciprocal delta method prove its
consistency, Gaussian limit, and asymptotic linearity with influence
$-\alpha^2(Z_i-\alpha^{-1})$ in pareto2_known_shape_limit.

For the moving endpoint the log difference is bounded by the
endpoint displacement divided by $\sigma$
(pareto2_log_shift_bound, pareto2_logMean_bound).
The exponential gap mean differs from the true-endpoint log mean
by the exponential minimum. Since
$\log(1+(M_n-\mu)/\sigma)\le (M_n-\mu)/\sigma$,
the discrepancy between the plug-in log mean and exponential gap
mean is at most $2|M_n-\mu|/\sigma$ almost surely for positive sample
size. pareto2_logMean_gap_close uses endpoint tightness to obtain
root-$n$ negligibility. Both means converge to the positive
value $\alpha^{-1}$ by the gap-mean CLT and Slutsky;
jump_reciprocal_close transfers this negligibility through
reciprocal inversion.

Finally, pareto2_fit_eq_inv identifies every successful maximizing
sequence with the plug-in reciprocal whenever the log mean is positive.
Consistency of the log mean and JumpMaximizes make the probability
of disagreement vanish. Two applications of jump_joint_transfer
give the requested endpoint/shape independent product law.
No unproved information, consistency, or remainder hypothesis enters
the theorem. The standard measurable maximizing-sequence assumption
is retained; a standalone measurable existence theorem for this
moving-endpoint fit is not claimed.

## Coverage by family and regime

Held means coefficients not estimated. Earlier completed marginal
and nonexistence results remain unchanged.

| Family | Held | Theorem / regime | Status |
|---|---|---|---|
| Generic | — | jump_score_joint | **Proved**, product with arbitrary finite-dimensional score CLT law |
| hnorm | none | hnorm_joint_limit | **Proved**, scale consistency and independent Exp($\sqrt{2/\pi}/\sigma$) / N($0,\sigma^2/2$) |
| hnorm | mu | hnorm_known_scale_limit; ExpFamily.Hnorm.mle_limit | Previously proved |
| hnorm | sigma | hnorm_endpoint_limit | Previously proved |
| pareto2 | scale | pareto2_held_scale_joint | **Proved**, shape consistency and independent Exp($\alpha/\sigma$) / N($0,\alpha^2$) |
| pareto2 | min + scale | pareto2_known_shape_limit; pareto2_known_shape_maximizer_ae | **Proved**, known-endpoint shape limit and expansion |
| pareto2 | shape | pareto2_held_shape_joint_open | Open; endpoint marginal already proved |
| pareto2 | scale + shape | pareto2_endpoint_limit | Previously proved |
| pareto2 | none | pareto2_free_unbounded | Previously proved nonexistence |
| hcauchy | none | hcauchy_joint_open | Open; endpoint marginal already proved |
| hcauchy | sigma | hcauchy_endpoint_limit | Previously proved |
| ht | nu | ht_held_shape_joint_open | Open; endpoint marginal already proved |
| ht | nu + sigma | ht_endpoint_limit | Previously proved |

The coverage CSV rows for half-normal all free and Pareto II held
scale are marked lean with the completed theorem evidence.
The separately proved Pareto II held threshold + scale row was also
promoted in the preceding work. No open row is promoted.

## Remaining open declarations

Exactly three named sorries remain, independent of the completed
results. Their exact statements are copied below.

### pareto2_held_shape_joint_open

```lean
theorem pareto2_held_shape_joint_open {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (α+1)*Real.log (1+y/s)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (σ^2*(α+2)/α).toNNReal))
```

### hcauchy_joint_open

```lean
theorem hcauchy_joint_open {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - Real.log (1+y^2/s^2)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (2/(Real.pi*σ))).prod (gaussianReal 0 (2*σ^2).toNNReal))
```

### ht_held_shape_joint_open

```lean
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
        ((expMeasure f).prod (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal))
```

The remaining obligations for these three are the known-endpoint
scale score moments/information, consistency and expansion of the
scale optimizer, and localization/transfer of the moving-endpoint
nuisance fit. The generic product-limit ingredient is now available.
High-probability attainment of the maximizing sequences for these
open regimes also remains separate. Half-t with estimated shape and
regular inverse-Pareto asymptotics were not addressed by this job.

## Checks and resources

All Lean commands from dev/lean/, under
/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1, with one Lean
process at a time and /usr/bin/time -f '%e s %M KB'. No cache
updates or Mathlib rebuilds, C++/R/JS builds or just commands.

| Check | Wall time | Peak RSS |
|---|---:|---:|
| First-round successful direct check (partial result) | 2.20 s | 1,973,696 KB |
| Previous successful final-source direct check | 3.19 s | 2,082,840 KB |
| Previous dependency audit, with temporary print axioms commands | 3.11 s | 2,067,196 KB |
| Slowest recorded direct attempt during continuation | 3.72 s | 2,053,712 KB |
| Largest recorded direct-check RSS during continuation | 3.19 s | 2,082,840 KB |
| Final aggregate build with temporary import | 6.37 s | 1,863,404 KB |
| Last confirmation direct check | 3.29 s | 2,072,020 KB |

The only new module is JumpJoint.lean. The final aggregate log
reports **Build completed successfully (8448 jobs)**, exit zero.
The temporary import was removed and
git diff --exit-code dev/lean/Asymptotics.lean passed.
The last confirmation run again checked the module with exit zero;
there were exactly three intentional sorry warnings, for the
open declarations listed above, and ordinary linter warnings.
No commits, board edits, or git-writing commands were made.

## Appendix: open statements (removed from Lean at merge)

The coordinator removed these `sorry` placeholders from `JumpJoint.lean` at merge so that the merged library stays `sorry`-free; nothing proved depends on them.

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

