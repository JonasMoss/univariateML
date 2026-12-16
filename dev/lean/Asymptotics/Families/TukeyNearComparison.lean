module

public import Asymptotics.Families.TukeyStrongFits
public import Asymptotics.Families.TukeyStrongGap
public import Asymptotics.Families.TukeySliceMaximizer

set_option linter.style.header false

/-! # Equivalence of near and exact Tukey maximizers

On the common strong concavity event, the total likelihood gap controls
the squared root-n distance between any near fit and an exact fit. The
coordinate slice is isometric, so the comparison holds in the reported
coordinates even when the fitted shape constraint is active.

## Deviations

Both fits may fail on events of vanishing probability. Only convergence
in probability of the total likelihood slack to zero is required.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

theorem slice_near_comparison (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    (m a : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k))) (slack : ℕ → Ω → ℝ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m slack)
    (ha : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) a) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate (Held.freeTruth e p) n ω -
      rootNError a.estimate (Held.freeTruth e p) n ω) atTop (fun _ ↦ 0) := by
  obtain ⟨K, _, c, hc, hw⟩ := slice_strong_fits e hp hl s
  have hmax := slice_maximizes e s a ha
  have hp' : p ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hp, Held.freeTruth e p, by simp [slice, Held.chart]⟩
  have hi : Isometry (slice e p) :=
    Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let d := min 1 (c / 2 * ε ^ 2)
  have hd : 0 < d := lt_min zero_lt_one (by positivity)
  have hsl := tendstoInMeasure_iff_norm.mp hs d hd
  have hall := (hw.add hmax).add (hm.add hsl)
  simp only [zero_add] at hall
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hall
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply le_trans _ ((measure_union_le _ _).trans
    (add_le_add (measure_union_le _ _) (measure_union_le _ _)))
  apply measure_mono
  intro ω hbad
  by_contra hout
  obtain ⟨h₁, h₂⟩ := not_or.mp hout
  obtain ⟨hw', ha'⟩ := not_or.mp h₁
  obtain ⟨hm', hs'⟩ := not_or.mp h₂
  obtain ⟨hw'', _⟩ := not_not.mp hw'
  have hq := not_not.mp ha'
  obtain ⟨hz, hnear⟩ := not_not.mp hm'
  have hδ : slack n ω < d := by
    have h : ‖slack n ω - 0‖ < d := lt_of_not_ge hs'
    rw [sub_zero, Real.norm_eq_abs] at h
    exact (le_abs_self _).trans_lt h
  have hz' : slice e p (m.estimate n ω) ∈ trialDomain e ∩ range (slice e p) :=
    ⟨hz, mem_range_self _⟩
  have hg := hw''.gap hp' (trialSlice_convex e p) hq hz' hn
    (hδ.le.trans (min_le_left _ _)) (by
      rw [Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i ω) (slice e p (a.estimate n ω))),
        Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i ω) (slice e p (m.estimate n ω)))]
      exact hnear (a.estimate n ω) hq.1.1)
  have hdist := hi.dist_eq (m.estimate n ω) (a.estimate n ω)
  rw [dist_eq_norm, dist_eq_norm] at hdist
  rw [hdist] at hg
  change ε ≤ ‖rootNError m.estimate (Held.freeTruth e p) n ω -
    rootNError a.estimate (Held.freeTruth e p) n ω - 0‖ at hbad
  rw [sub_zero, rootNError, rootNError, ← smul_sub, sub_sub_sub_cancel_right,
    norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)] at hbad
  exact (hδ.trans_le (min_le_right _ _)).not_ge
    ((mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hε.le hbad 2) (half_pos hc).le).trans hg)

end Asymptotics.TukeyLambdaRegular.Seam
