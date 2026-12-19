module

public import Asymptotics.Families.GenBetaRidgeStrips

set_option linter.style.header false

/-! # Uniform control outside the central log-power window

A fourth-moment estimate on each unit interval gives the score
bounds needed by the intermediate likelihood comparison.

## Deviations

The proof takes the unit interval bound as input. It covers the
outer powers from a fixed lower cutoff up to the sparse cutoff.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem strip_zero (K : ℝ) :
    Tendsto (fun n ↦ ENNReal.ofReal
      (11 * radius n * (K / (outerRadius n / 2) ^ 4))) atTop (𝓝 0) := by
  have ht := ((tendsto_rpow_neg_atTop (show (0 : ℝ) < 1 / 4 by norm_num)).comp
    radius_atTop).const_mul (11 * K)
  rw [mul_zero] at ht
  rw [← ENNReal.ofReal_zero]
  apply ENNReal.tendsto_ofReal
  refine ht.congr' ?_
  filter_upwards [radius_atTop.eventually (eventually_gt_atTop 0)] with n hn
  change 11 * K * radius n ^ (-(1 / 4 : ℝ)) = _
  rw [outerRadius, mul_div_cancel_left₀ _ (by norm_num : (2:ℝ) ≠ 0),
    show -(1 / 4 : ℝ) = 1 - 5 / 16 * (4 : ℕ) by norm_num, Real.rpow_sub hn,
    Real.rpow_one, Real.rpow_mul_natCast hn.le]
  ring

private theorem strip_small {s : IIDSample P (expMeasure 1)} {K : ℝ} (hk : 0 < K)
    (h : StripBound P s K) (u v : ℕ → ℝ)
    (hu : ∀ᶠ n in atTop, log 2 ≤ u n ∧ v n ≤ log n ∧ v n - u n ≤ 10 * radius n) :
    ∀ᶠ i in highProbability P, ∀ t ∈ Icc (u i.1) (v i.1),
      |scan (fun j : Fin i.1 ↦ s.obs j i.2) (exp t)| ≤ outerRadius i.1 / 2 := by
  apply highProbability_iff.mpr
  refine tendsto_order.2 ⟨fun _ hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le, ?_⟩
  intro η hη
  filter_upwards [hu, radius_atTop.eventually (eventually_ge_atTop 1),
    outerRadius_atTop.eventually (eventually_gt_atTop 0),
    (strip_zero K).eventually (Iio_mem_nhds hη)] with n hn hr hp ht
  refine (measure_mono ?_).trans_lt ((strip_union hk h hn.1 hn.2.1 hn.2.2 hr
    (half_pos hp)).trans_lt ht)
  intro w hw
  change ¬∀ t ∈ Icc (u n) (v n),
    |scan (fun j : Fin n ↦ s.obs j w) (exp t)| ≤ outerRadius n / 2 at hw
  push Not at hw
  exact hw

theorem outer_scan {s : IIDSample P (expMeasure 1)} {K : ℝ} (hk : 0 < K)
    (h : StripBound P s K) :
    ∀ᶠ i in highProbability P, ∀ a : ℝ, 2 ≤ a → a ≤ (i.1 : ℝ) → a ∉ powers i.1 →
      |scan (fun j : Fin i.1 ↦ s.obs j i.2) a| ≤ outerRadius i.1 / 2 := by
  have hu : ∀ᶠ n : ℕ in atTop, log 2 ≤ 10 * radius n ∧ 20 * radius n ≤ log n := by
    filter_upwards [central_window info_pos, radius_atTop.eventually
      (eventually_ge_atTop (log 2))] with n hn hh
    obtain ⟨t, ht, ht'⟩ := hn.1
    unfold radius at *
    exact ⟨by linarith [hn.2.1], by linarith⟩
  have h₁ := strip_small hk h (fun _ ↦ log 2) (fun n ↦ 10 * radius n) (by
    filter_upwards [hu] with n hn
    have hp : 0 ≤ log 2 := log_nonneg (by norm_num)
    exact ⟨le_rfl, by linarith [hn.1, hn.2], by linarith⟩)
  have h₂ := strip_small hk h (fun n ↦ log n - 10 * radius n) (fun n ↦ log n) (by
    filter_upwards [hu] with n hn
    exact ⟨by linarith [hn.1, hn.2], le_rfl, by linarith⟩)
  filter_upwards [h₁, h₂] with i hlow hhigh a ha hu' hout
  have hp : 0 < a := by linarith
  have he : log a ∉ window i.1 := fun hl ↦ hout ⟨log a, hl, exp_log hp⟩
  rw [window, mem_Icc, not_and_or] at he
  rcases he with hl | hr
  · simpa only [exp_log hp] using hlow (log a)
      ⟨Real.log_le_log (by norm_num) ha, le_of_not_ge hl⟩
  · simpa only [exp_log hp] using hhigh (log a)
      ⟨le_of_not_ge hr, Real.log_le_log hp hu'⟩

variable [IsProbabilityMeasure P]

theorem intermediate_limit {s : IIDSample P (expMeasure 1)} {K : ℝ}
    (hk : 0 < K) (h : StripBound P s K) :
    ∃ A ≥ (2 : ℝ), ∀ᶠ i in highProbability P, let x := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ a l q : ℝ, A ≤ a → a ∉ powers i.1 → a ≤ sparseCutoff i.1 → 0 < l → 0 < q →
        gain x a l q - baseline x ≤ radius i.1 / 2 := by
  obtain ⟨A, ha, hm⟩ := intermediate
  refine ⟨A, ha, ?_⟩
  filter_upwards [outer_scan hk h, bulk_bound s outerRadius_atTop, highProbability_atTop P hm,
    highProbability_atTop P (radius_atTop.eventually (eventually_ge_atTop 1))]
    with i hi hz ht hr
  intro x a l q ha' ho hu hl hq
  have hn : a ≤ (i.1 : ℝ) := hu.trans (div_le_self (by positivity)
    (Real.one_le_rpow hr (by norm_num)))
  exact ht x a l q ha' hu hz (hi _ (ha.trans ha') hn ho) hl hq

end
end Asymptotics.GenBetaRidge
end
