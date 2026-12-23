module

public import Asymptotics.Edge.Joint
public import Asymptotics.Face.BoundProbability
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Subquadratic moments for the fractional score remainder

A centered iid sum divided by n^b vanishes in probability when a moment
of order q between one and two exists and b q > 1.

## Deviations
Moment and centering conditions are on the one-observation summand.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Edge.Joint

namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {q b : ℝ}

private theorem phase_error (hq : q ∈ Icc (1 : ℝ) 2) (x : ℝ) :
    ‖phase x - 1 - Complex.I * x‖ ≤ 2 * |x| ^ q := by
  have he : ‖Complex.I * (x : ℂ)‖ = |x| := by simp
  by_cases hzero : x = 0
  · simp [hzero, phase, Real.zero_rpow (show q ≠ 0 by linarith [hq.1])]
  by_cases hx : |x| ≤ 1
  · have h := Complex.norm_exp_sub_one_sub_id_le (he.trans_le hx)
    rw [he, ← Real.rpow_natCast] at h
    have hh := Real.rpow_le_rpow_of_exponent_ge (abs_pos.mpr hzero) hx hq.2
    norm_num at h hh
    exact h.trans (by linarith [Real.rpow_nonneg (abs_nonneg x) q])
  · have hh := Real.rpow_le_rpow_of_exponent_le (le_of_not_ge hx) hq.1
    rw [Real.rpow_one] at hh
    exact (norm_sub_le _ _).trans (by linarith [phase_bound x])

private theorem phase_integral {f : ℝ → ℝ} (hq : q ∈ Icc (1 : ℝ) 2)
    (hm : Measurable f) (hi : Integrable f ν) (hz : (∫ x, f x ∂ν) = 0)
    (hp : Integrable (fun x ↦ |f x| ^ q) ν) (c : ℝ) :
    ‖(∫ x, phase (c * f x) ∂ν) - 1‖ ≤
      2 * |c| ^ q * ∫ x, |f x| ^ q ∂ν := by
  let L := fun x ↦ Complex.I * ((c * f x : ℝ) : ℂ)
  have hl : Integrable L ν := ((hi.const_mul c).ofReal).const_mul _
  have he : (∫ x, L x ∂ν) = 0 := by
    unfold L
    rw [integral_const_mul, integral_complex_ofReal, integral_const_mul, hz]
    simp
  have ht := phase_integrable (ν := ν) (hm.const_mul c)
  have hone : (1 : ℂ) = ∫ _ : ℝ, (1 : ℂ) ∂ν := by simp
  rw [← sub_zero ((∫ x, phase (c * f x) ∂ν) - 1), ← he, hone,
    ← integral_sub ht (integrable_const _),
    ← integral_sub (show Integrable (fun x ↦ phase (c * f x) - 1) ν
      from ht.sub (integrable_const 1)) hl,
    ← integral_const_mul]
  apply norm_integral_le_of_norm_le (hp.const_mul _)
  filter_upwards with x
  simpa [L, abs_mul, Real.mul_rpow (abs_nonneg c) (abs_nonneg (f x)), mul_assoc]
    using phase_error hq (c * f x)

def scaledSum (s : IIDSample P ν) (f : ℝ → ℝ) (b : ℝ) (n : ℕ) (w : Ω) :=
  (∑ i ∈ Finset.range n, f (s.obs i w)) / (n : ℝ) ^ b

theorem moment_small (s : IIDSample P ν) {f : ℝ → ℝ} (hq : q ∈ Icc (1 : ℝ) 2)
    (hb : 1 < b * q) (hm : Measurable f) (hi : Integrable f ν) (hz : (∫ x, f x ∂ν) = 0)
    (hp : Integrable (fun x ↦ |f x| ^ q) ν) :
    Tendsto (fun i ↦ scaledSum s f b i.1 i.2) (Face.highProbability P) (𝓝 0) := by
  have hm' (n : ℕ) : AEMeasurable (scaledSum s f b n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
      (s.law i).aemeasurable).div_const _
  have hd : TendstoInDistribution (scaledSum s f b) atTop (fun _ : Ω ↦ (0 : ℝ))
      (fun _ ↦ P) P := by
    refine TendstoInDistribution.of_tendsto_charFun hm' aemeasurable_const (fun u ↦ ?_)
    let C := 2 * |u| ^ q * ∫ x, |f x| ^ q ∂ν
    have ht : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ (1 - b * q) * C) atTop (𝓝 0) := by
      simpa [neg_sub] using ((tendsto_rpow_neg_atTop (sub_pos.mpr hb)).comp
        (tendsto_natCast_atTop_atTop (R := ℝ))).mul_const C
    rw [charFun_apply_real, integral_map aemeasurable_const (by fun_prop)]
    simp only [Complex.ofReal_zero, mul_zero, zero_mul, Complex.exp_zero, integral_const,
      probReal_univ, one_smul]
    rw [tendsto_iff_norm_sub_tendsto_zero]
    refine squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_ ht
    filter_upwards [eventually_gt_atTop 0] with n hn
    let c := u / (n : ℝ) ^ b
    have hchar : charFun (P.map (scaledSum s f b n)) u =
        (∫ x, phase (c * f x) ∂ν)^n := by
      rw [charFun_apply_real, integral_map (hm' n) (by fun_prop),
        ← iid_phase_power s (hm.const_mul c)]
      apply integral_congr_ae
      filter_upwards with w
      unfold phase scaledSum c
      rw [← Finset.mul_sum]
      push_cast
      ring_nf
    rw [hchar]
    have h := pow_close _ 1 (phase_mean_norm_le (ν := ν) (hm.const_mul c)) (by simp) n
    rw [one_pow] at h
    refine h.trans ((mul_le_mul_of_nonneg_left (phase_integral hq hm hi hz hp c)
      (Nat.cast_nonneg n)).trans_eq ?_)
    have hn' : (0 : ℝ) < n := by exact_mod_cast hn
    unfold c C
    rw [abs_div, abs_of_pos (Real.rpow_pos_of_pos hn' b),
      Real.div_rpow (abs_nonneg _) (by positivity), ← Real.rpow_mul hn'.le,
      Real.rpow_sub hn', Real.rpow_one]
    ring
  apply Face.highProbability_tendsto
  unfold Consistent
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let S := {x : ℝ | ε ≤ ‖x‖}
  have hs : IsClosed S := isClosed_le continuous_const continuous_norm
  have he : P.map (fun _ ↦ (0 : ℝ)) S = 0 := by
    rw [Measure.map_apply measurable_const hs.measurableSet]
    simp [S, not_le.mpr hε]
  have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hd.tendsto hs
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have h := eventually_lt_of_limsup_lt (hlim.trans_lt (he.trans_lt hη))
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (scaledSum s f b n)) S) from
      ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [h] with n hn
  change (P.map (scaledSum s f b n)) S < η at hn
  rw [Measure.map_apply_of_aemeasurable (hm' n) hs.measurableSet] at hn
  simpa [S] using hn

end Asymptotics.FKMLFractional
