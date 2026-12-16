module

public import Asymptotics.Families.TukeyWideMoments
public import Asymptotics.Families.TukeyWideRadial
public import Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-! # Global separation for Tukey lambda likelihoods below the uniform face

Either a lower shape bound is available, or the location is fixed. In the
second case a log-residual envelope first excludes the unbounded end of
the shape range. This leaves a single location-scale confinement argument
and compact Hellinger separation, including against the uniform candidate.

## Deviations

These are pointwise probability statements. The fitted shape ceiling is one
and the true shape is strictly below one. No rate of localization is claimed.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Lower cutoff on the *trial* shapes. The true shape need not lie in this set. -/
theorem cutoff_excludes {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1)
    (s : IIDSample P (law p)) {B : ℝ} (hB : 1 ≤ B) {r : ℝ} (hr : 0 < r) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (density x p)) logE)
      ({q ∈ wideDomain | -B ≤ q 2} \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,_,hN⟩ := wide_nuisance_excludes hp hl (wide_log_integrable hp hl) s hB
  let K : Set V := {q | |q 0| ≤ M ∧ exp (-H) ≤ q 1 ∧ q 1 ≤ exp H ∧ -B ≤ q 2 ∧ q 2 ≤ 1}
  have hK : K ⊆ wideDomain :=
    fun q hq ↦ ⟨(exp_pos (-H)).trans_le hq.2.1,hq.2.2.2.2⟩
  have hcl : IsClosed K :=
    (isClosed_le ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).abs) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const))))
  have hcompact : IsCompact K := by
    have hb : 0 ≤ B := by linarith
    apply (isCompact_closedBall (0 : V) (M + exp H + B)).of_isClosed_subset hcl
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hq.1 2
    have h1 := pow_le_pow_left₀ (hK hq).1.le hq.2.2.1 2
    have h2 := pow_le_pow_left₀ (abs_nonneg (q 2))
      (abs_le.mpr ⟨hq.2.2.2.1,hq.2.2.2.2.trans hB⟩) 2
    rw [sq_abs] at h0 h2
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity : 0 ≤ M + exp H + B)).mp
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    nlinarith only [h0,h1,h2,mul_nonneg hM (exp_pos H).le,mul_nonneg hM hb,
      mul_nonneg (exp_pos H).le hb]
  obtain ⟨G,hG,hi,_,hdom⟩ := wide_compact_envelope hcompact hK
  have hA : IsCompact (K \ Metric.ball p r) := hcompact.diff Metric.isOpen_ball
  obtain ⟨δ,hδ,hW⟩ := wide_compact_exclusion hp hl s hA sdiff_subset
    (fun h ↦ h.2 (Metric.mem_ball_self hr)) hK hG.measurable hi (fun x _ ↦ hdom x)
    (Filter.EventuallyEq.refl _ _)
  refine ⟨min (1/2) δ,lt_min (by norm_num) hδ,(hN.union hW).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |q 0| ≤ M ∧ |log (q 1)| ≤ H
  · right
    have hS : exp (-H) ≤ q 1 := by
      rw [← exp_log hq.1.1.1]
      exact exp_le_exp.mpr (abs_le.mp h.2).1
    have hT : q 1 ≤ exp H := by
      rw [← exp_log hq.1.1.1]
      exact exp_le_exp.mpr (abs_le.mp h.2).2
    exact ⟨⟨h.1,hS,hT,hq.1.2,hq.1.1.2⟩,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

/-- Separation for any set of competitors with a common lower bound on shape
or with location held at truth. -/
theorem wide_excludes {p : V} (hp : p ∈ wideDomain) (hl : p 2 < 1)
    (s : IIDSample P (law p)) {S : Set V} (hS : S ⊆ wideDomain)
    (h : BddBelow ((fun q : V ↦ q 2) '' S) ∨ ∀ q ∈ S, q 0 = p 0)
    (r : ℝ) (hr : 0 < r) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (density x p)) logE)
      (S \ Metric.ball p r) δ := by
  rcases h with ⟨b,hb⟩ | hloc
  · obtain ⟨δ,hδ,hE⟩ := cutoff_excludes hp hl s (le_max_left 1 (-b)) hr
    refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
    intro q hq
    have hq' : b ≤ q 2 := hb (mem_image_of_mem _ hq.1)
    exact ⟨⟨hS hq.1,by linarith [le_max_right (1 : ℝ) (-b)]⟩,hq.2⟩
  · let _ := boundedCap_probability hl (show p ∈ boundedCap (p 2) from ⟨hp,le_rfl⟩)
    obtain ⟨B,hB,η,hη,hF⟩ := extra_shape_excludes_of_moments s
      (Real.measurable_log.comp (fitted_density_measurable hp)) (wide_log_integrable hp hl)
      (wide_residual_log_integrable hp hl)
    obtain ⟨δ,hδ,hE⟩ := cutoff_excludes hp hl s hB hr
    refine ⟨min η δ,lt_min hη hδ,(hF.union hE).mono ?_ le_rfl⟩
    intro q hq
    rcases le_total (q 2) (-B) with hq' | hq'
    · exact Or.inl ⟨⟨hS hq.1,hloc q hq.1,by linarith⟩,hq'⟩
    · exact Or.inr ⟨⟨hS hq.1,hq'⟩,hq.2⟩

/-- Shape has the lower bound -1 exactly when both location and shape are fitted. -/
def trialDomain {k : ℕ} (e : Fin k ↪ Fin 3) : Set V := by
  classical
  exact if 0 ∈ range e ∧ 2 ∈ range e then fitDomain else wideDomain

theorem trialDomain_wide {k : ℕ} (e : Fin k ↪ Fin 3) : trialDomain e ⊆ wideDomain := by
  unfold trialDomain
  split
  · exact fun _ h ↦ fit_wide h
  · exact Subset.rfl

theorem trialDomain_excludes {p : V} {k : ℕ} (e : Fin k ↪ Fin 3)
    (hp : p ∈ trialDomain e) (hl : p 2 < 1) (s : IIDSample P (law p))
    (r : ℝ) (hr : 0 < r) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (density x p)) logE)
      ((trialDomain e ∩ range (slice e p)) \ Metric.ball p r) δ := by
  refine wide_excludes (S := trialDomain e ∩ range (slice e p)) (trialDomain_wide e hp) hl s
    (fun _ h ↦ trialDomain_wide e h.1) ?_ r hr
  by_cases hμ : 0 ∈ range e
  · left
    by_cases hshape : 2 ∈ range e
    · refine ⟨-1,?_⟩
      rintro _ ⟨q,hq,rfl⟩
      have hfit : q ∈ fitDomain := by simpa [trialDomain,hμ,hshape] using hq.1
      exact hfit.2.1
    · refine ⟨p 2,?_⟩
      rintro _ ⟨q,⟨_,z,rfl⟩,rfl⟩
      exact (Held.chart_held e p z hshape).ge
  · right
    rintro q ⟨_,z,rfl⟩
    exact Held.chart_held e p z hμ

end Asymptotics.TukeyLambdaRegular
