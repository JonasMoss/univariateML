module

public import Asymptotics.Threshold.Avoidance
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-!
# Two uniform extremes and a square-integrable score

## Deviations

The score limit is an input. In particular the conclusion applies to
unbounded scores with a finite covariance matrix.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

theorem uniform_joint_score {a b : ℝ} (hab : a < b) (sample : IIDSample P (uniformLaw a b))
    {g : ℝ → E} (hg : Measurable g) (h2 : MemLp g 2 (uniformLaw a b))
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hc : TendstoInDistribution (normalizedScore sample g) atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    let R := expMeasure (1 / (b - a))
    TendstoInDistribution (fun (n : ℕ) ω ↦ (((n : ℝ) * (sampleMin sample n ω - a),
      (n : ℝ) * (b - sampleMax sample n ω)), normalizedScore sample g n ω))
      atTop id (fun _ ↦ P) ((R.prod R).prod Q) := by
  let := uniformLaw_probability hab
  let hwidth := sub_pos.mpr hab
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hwidth)
  apply pair_score_of_avoidance sample hg h2 hc
  · intro n
    exact (((aemeasurable_sampleMin sample n).sub_const a).const_mul _).prodMk
      ((aemeasurable_const.sub (aemeasurable_sampleMin (reflectedSample sample) n).neg).const_mul _)
  intro s t
  let B (n : ℕ) := (Ioo (a + s/n) (b - t/n))ᶜ
  refine ⟨B, (max s 0 + max t 0) / (b - a), fun _ ↦ measurableSet_Ioo.compl, ?_, ?_, ?_⟩
  · refine tendsto_const_nhds.congr' ?_
    obtain ⟨N, hN⟩ := exists_nat_gt ((max s 0 + max t 0) / (b - a))
    filter_upwards [eventually_gt_atTop (0 : ℕ), eventually_ge_atTop N] with n hn hnN
    have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    have hlarge : max s 0 + max t 0 < (n : ℝ) * (b - a) :=
      (div_lt_iff₀ hwidth).mp (hN.trans_le (Nat.cast_le.mpr hnN))
    have hlu : max (a + s/n) a ≤ min (b - t/n) b := by
      have hh := (div_lt_iff₀ hn').mpr (show max s 0 + max t 0 < (b - a) * (n : ℝ) by
        rwa [mul_comm])
      rw [add_div] at hh
      have h₁ := div_le_div_of_nonneg_right (le_max_left s 0) hn'.le
      have h₂ := div_le_div_of_nonneg_right (le_max_left t 0) hn'.le
      have h₃ := div_nonneg (le_max_right s 0) hn'.le
      have h₄ := div_nonneg (le_max_right t 0) hn'.le
      apply max_le <;> apply le_min <;> linarith
    unfold B
    rw [probReal_compl_eq_one_sub measurableSet_Ioo]
    rw [uniformLaw, measureReal_ennreal_smul_apply, measureReal_def,
      Measure.restrict_apply measurableSet_Ioo, Ioo_inter_Ioo, Real.volume_Ioo,
      ENNReal.toReal_inv, ENNReal.toReal_ofReal hwidth.le,
      ENNReal.toReal_ofReal (sub_nonneg.mpr hlu)]
    have he : max (a + s/n) a = a + max s 0 / n := by
      rw [← max_div_div_right hn'.le, zero_div, add_max, add_zero]
    have he' : min (b - t/n) b = b - max t 0 / n := by
      rw [← max_div_div_right hn'.le, zero_div]
      rcases le_total (t / (n : ℝ)) 0 with h | h
      · rw [max_eq_right h, sub_zero, min_eq_right (by linarith)]
      · rw [max_eq_left h, min_eq_left (by linarith)]
    rw [he, he']
    field_simp
    ring
  · rw [measureReal_prod_prod, exp_tail (one_div_pos.mpr hwidth), exp_tail (one_div_pos.mpr hwidth)]
    have htgt (v : ℝ) : (if 0 ≤ v then Real.exp (-(1 / (b - a) * v)) else 1) =
        Real.exp (-(1 / (b - a) * max v 0)) := by
      by_cases hv : 0 ≤ v
      · simp [hv]
      · simp [hv, max_eq_right (le_of_lt (lt_of_not_ge hv))]
    rw [htgt, htgt, ← Real.exp_add]
    congr 1
    ring
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    filter_upwards with ω
    simp only [mem_preimage, mem_prod, mem_Ioi, B, mem_compl_iff, not_not, mem_Ioo]
    rw [← div_lt_iff₀' hn', lt_sub_iff_add_lt, add_comm (s / (n : ℝ)), lt_sampleMin_iff _ hn,
      ← div_lt_iff₀' hn', lt_sub_iff_add_lt, add_comm (t / (n : ℝ)),
      ← lt_sub_iff_add_lt, sampleMax_lt_iff _ hn]
    exact forall_and.symm.trans (by simp [forall_and])

end Asymptotics.Threshold
end
end
