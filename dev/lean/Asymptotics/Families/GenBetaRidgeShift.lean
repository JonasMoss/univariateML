module

public import Asymptotics.Families.GenBetaRidgeBaseline
public import Asymptotics.Families.GenBetaRidgeWindow
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Threshold.Exponential

set_option linter.style.header false

/-! # Shifted exponential competitors on the ridge

Fit the rate again after subtracting a feasible shift. The mean excess
above the minimum controls this fitted rate uniformly. The improvement
is bounded by a constant times the scaled minimum, which is tight.

## Deviations

The bound compares with the fitted exponential baseline. It allows
contact at the sample minimum and requires no choice of maximizer.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.GenBetaRidge
open Face

variable {n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Simultaneous comparison once the shifted empirical mean is at least one half. -/
theorem shift_bound (x : Fin n → ℝ) (hn : 0 < n) (a l c : ℝ) (hl : 0 < l)
    (hc : 0 ≤ c) (hx : (n : ℝ) / 2 ≤ (∑ j, x j) - n * c) :
    gain x a l 1 + n * l * c - baseline x ≤ 2 * (n * c) := by
  let y : Fin n → ℝ := fun j ↦ x j - c
  have he : (∑ j, y j) = (∑ j, x j) - n * c := by
    simp [y, Finset.sum_sub_distrib]
  have hp : 0 < (n : ℝ) := by exact_mod_cast hn
  have hy : 0 < ∑ j, y j := he.symm ▸ (half_pos hp).trans_le hx
  have hu : fittedRate y ≤ 2 := (div_le_iff₀ hy).mpr (by linarith)
  have hx' : 0 < ∑ j, x j := by linarith [mul_nonneg hp.le hc]
  have hg (b t : ℝ) : gain y b t 1 = gain x b t 1 + n * t * c - n * c := by
    rw [gain_one, gain_one, he]
    ring
  have hm := baseline_max y hy a l hl
  rw [hg, baseline, hg] at hm
  have hmax := baseline_max x hx' 1 (fittedRate y) (fittedRate_pos y hy)
  linarith only [hm, hmax, mul_le_mul_of_nonneg_right hu (mul_nonneg hp.le hc)]

private theorem tight_small {X : ℕ → Ω → ℝ} (h : BoundedInProbability P X)
    {r : ℕ → ℝ} (hr : Tendsto r atTop atTop) :
    ∀ᶠ i in highProbability P, |X i.1 i.2| ≤ r i.1 := by
  apply highProbability_iff.mpr
  refine tendsto_order.2 ⟨fun _ ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R, _, hR⟩ := h η hη
  filter_upwards [hR, hr.eventually (eventually_ge_atTop R)] with n hn hnr
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change ¬ |X n w| ≤ r n at hw
  change R < ‖X n w‖
  rw [Real.norm_eq_abs]
  exact hnr.trans_lt (not_le.mp hw)

variable [IsProbabilityMeasure P]

private theorem gap_lower (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P,
      (i.1 : ℝ) / 2 ≤ (∑ j : Fin i.1, s.obs j i.2) - i.1 * Threshold.sampleMin s i.1 i.2 := by
  have ht := boundedInProbability_of_limit (Threshold.exponential_gap_mean_limit one_pos s)
  have hr : Tendsto (fun n : ℕ ↦ sqrt n / 2) atTop atTop :=
    (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).atTop_div_const (by norm_num)
  filter_upwards [tight_small ht hr, highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with ⟨n, w⟩ h hn
  have hp : 0 < (n : ℝ) := by exact_mod_cast hn
  have hd : 0 < sqrt n := by positivity
  change |sqrt n * (Threshold.exponentialGapMean s n w - (1:ℝ)⁻¹)| ≤ sqrt n / 2 at h
  rw [inv_one] at h
  have hgap : 1 / 2 ≤ Threshold.exponentialGapMean s n w := by
    apply le_of_mul_le_mul_left _ hd
    linarith [(abs_le.mp h).1]
  rw [Threshold.exponentialGapMean, empiricalMean, smul_eq_mul, ← div_eq_inv_mul,
    le_sub_iff_add_le, le_div_iff₀ hp] at hgap
  change (n : ℝ) / 2 ≤ (∑ j : Fin n, s.obs j w) - n * Threshold.sampleMin s n w
  rw [Fin.sum_univ_eq_sum_range (fun j ↦ s.obs j w)]
  simp only [id_eq] at hgap
  linarith only [hgap]

/-- Every feasible shifted exponential has negligible excess on the scan scale. -/
theorem shift_limit (s : IIDSample P (expMeasure 1)) {η : ℝ} (hη : 0 < η) :
    ∀ᶠ i in highProbability P, ∀ a l c : ℝ, 0 < l → 0 ≤ c → (∀ j : Fin i.1, c ≤ s.obs j i.2) →
      gain (fun j : Fin i.1 ↦ s.obs j i.2) a l 1 + i.1 * l * c -
        baseline (fun j : Fin i.1 ↦ s.obs j i.2) ≤ η * radius i.1 := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have ht := boundedInProbability_of_limit (Threshold.exponential_min_limit one_pos s)
  have hr : Tendsto (fun n ↦ η * radius n / 2) atTop atTop :=
    (radius_atTop.const_mul_atTop hη).atTop_div_const (by norm_num)
  filter_upwards [gap_lower s, tight_small ht hr, highProbability_atTop P
    (eventually_gt_atTop (0 : ℕ))] with i hx hm hn a l c hl hc hf
  have hle : c ≤ Threshold.sampleMin s i.1 i.2 := by
    by_contra! h
    obtain ⟨t, ht, ht'⟩ := exists_between h
    exact ht.not_ge ((Threshold.lt_sampleMin_iff s hn i.2 t).mpr fun j hj ↦
      ht'.trans_le (hf ⟨j, hj⟩)).le
  have hmul := mul_le_mul_of_nonneg_left hle (Nat.cast_nonneg i.1 : (0 : ℝ) ≤ i.1)
  refine (shift_bound _ hn a l c hl hc (hx.trans (sub_le_sub_left hmul _))).trans ?_
  linarith only [hmul, (abs_le.mp hm).2]

end Asymptotics.GenBetaRidge
end
