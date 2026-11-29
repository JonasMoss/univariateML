module

public import UnivariateML.Generic.W1Bounds
public import Mathlib.Analysis.SpecialFunctions.BinaryEntropy

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Real Set Finset

namespace UnivariateML.BW1Bounds

/-- A finite rational log enclosure with power-of-two range reduction.
The caller supplies the signed exponent and a mantissa in `[1,2]`. -/
theorem log_reduced {x y : ℝ} {e : ℤ} (hy : y ∈ Icc (1 : ℝ) 2)
    (he : x = (2 : ℝ)^e * y) :
    log x = (e : ℝ) * log 2 + log y := by
  have hy0 : 0 < y := zero_lt_one.trans_le hy.1
  rw [he, log_mul (by positivity) hy0.ne', log_zpow]

noncomputable def logSum (x : ℝ) : ℝ :=
  let t := (x - 1) / (x + 1)
  2 * (t + t^3/3 + t^5/5 + t^7/7 + t^9/9 + t^11/11 + t^13/13 + t^15/15 +
    t^17/17 + t^19/19 + t^21/21)

noncomputable def logError (x : ℝ) : ℝ :=
  let t := (x - 1)/(x + 1)
  2 * t^23 / (1-t^2)

private theorem log_bounds {x : ℝ} (hx : 1 ≤ x) :
    logSum x ≤ log x ∧ log x ≤ logSum x + logError x := by
  have h := W1Bounds.log_mem_Icc hx 11
  constructor
  · convert h.1 using 1
    simp [logSum, Finset.sum_range_succ]
    ring
  · convert h.2 using 1
    simp [logSum, logError, Finset.sum_range_succ]
    ring

private theorem log_two_bounds :
    (6931471805 / 10000000000 : ℝ) ≤ log 2 ∧ log 2 ≤ 6931471806 / 10000000000 := by
  have h := log_bounds (x := 2) (by norm_num)
  norm_num [logSum, logError] at h
  exact ⟨(by norm_num : (6931471805 / 10000000000 : ℝ) ≤ _).trans h.1,
    h.2.trans (by norm_num)⟩

/-- The bounds at the two endpoints are rational arithmetic after substitution.
The sign-sensitive term accounts for the uncertainty in `log 2`. -/
theorem log_enclosure {x y l h : ℝ} {e : ℤ} (hy : y ∈ Icc (1 : ℝ) 2)
    (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) -
      |(e : ℝ)| / 20000000000 + logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) +
      |(e : ℝ)| / 20000000000 + logSum y + logError y ≤ h) :
    log x ∈ Icc l h := by
  have h₂ : |log 2 - 69314718055/100000000000| ≤ (1/20000000000 : ℝ) := by
    rw [abs_le]
    constructor <;> linarith [log_two_bounds.1, log_two_bounds.2]
  have hm : |(e : ℝ) * (log 2 - 69314718055/100000000000)| ≤ |(e : ℝ)| / 20000000000 := by
    rw [abs_mul]
    convert mul_le_mul_of_nonneg_left h₂ (abs_nonneg (e : ℝ)) using 1
    ring
  obtain ⟨h₁, h₂⟩ := abs_le.mp hm
  obtain ⟨h₃, h₄⟩ := log_bounds hy.1
  rw [log_reduced hy he]
  exact ⟨by linarith, by linarith⟩

/-- Fixed-order Taylor enclosure for a rational exponent of magnitude at
most eight. Both comparisons in the premises are rational arithmetic. -/
theorem exp_upper {x h : ℝ} (hx : |x/8| ≤ 1)
    (hh : ((∑ i ∈ range 12, (x/8)^i / i.factorial) +
      |x/8|^12 * (13 / ((12 : ℕ).factorial * (12 : ℝ))))^8 ≤ h) :
    exp x ≤ h := by
  have H := W1Bounds.exp_mem_Icc_scaled (m := 8) (n := 12)
    (show x ∈ Icc x x from ⟨le_rfl,le_rfl⟩) (by decide) hx hx (by decide)
  exact H.2.trans hh

/-- Lower counterpart of the fixed-order Taylor bound. -/
theorem exp_lower {x l : ℝ} (hx : |x/8| ≤ 1)
    (hl : l ≤ (max 0 ((∑ i ∈ range 12, (x/8)^i / i.factorial) -
      |x/8|^12 * (13 / ((12 : ℕ).factorial * (12 : ℝ)))))^8) :
    l ≤ exp x := by
  have H := W1Bounds.exp_mem_Icc_scaled (m := 8) (n := 12)
    (show x ∈ Icc x x from ⟨le_rfl,le_rfl⟩) (by decide) hx hx (by decide)
  exact hl.trans H.1

/-- The entropy supporting line of the softplus, including both extreme slopes. -/
theorem softplus_entropy {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) (z : ℝ) :
    a * z + binEntropy a ≤ log (1 + exp z) := by
  have ha0 : 0 ≤ a := ha.1
  have ha1 : a ≤ 1 := ha.2
  by_cases h0 : a = 0
  · subst a
    simpa using (log_pos (lt_add_of_pos_right 1 (exp_pos z))).le
  by_cases h1 : a = 1
  · subst a
    simpa using (show z ≤ log (1 + exp z) from
      (log_exp z).symm.trans_le (log_le_log (exp_pos _) (by linarith)))
  have hp : 0 < a := ha0.lt_of_ne (Ne.symm h0)
  have hq : 0 < 1 - a := sub_pos.mpr (ha1.lt_of_ne h1)
  let v := exp z / (1 + exp z)
  have hd : 0 < 1 + exp z := add_pos one_pos (exp_pos z)
  have hv : 0 < v := div_pos (exp_pos _) hd
  have hw : 0 < 1 - v := sub_pos.mpr ((div_lt_one hd).mpr (lt_add_of_pos_left _ one_pos))
  have H₁ := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (div_pos hv hp)) hp.le
  have H₂ := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (div_pos hw hq)) hq.le
  have hc₁ : a * (v / a - 1) = v - a := by field_simp [hp.ne']
  have hc₂ : (1 - a) * ((1 - v) / (1 - a) - 1) = (1 - v) - (1 - a) := by
    field_simp [hq.ne']
  rw [log_div hv.ne' hp.ne', hc₁] at H₁
  rw [log_div hw.ne' hq.ne', hc₂] at H₂
  have he : 1 - v = 1 / (1 + exp z) := by
    dsimp [v]
    field_simp [hd.ne']
    ring
  have hlogv : log v = z - log (1 + exp z) := by
    dsimp [v]
    rw [log_div (exp_pos z).ne' hd.ne', log_exp]
  have hlogw : log (1 - v) = -log (1 + exp z) := by rw [he, one_div, log_inv]
  rw [hlogv] at H₁
  rw [hlogw] at H₂
  rw [binEntropy_eq_negMulLog_add_negMulLog_one_sub]
  unfold negMulLog
  linarith only [H₁, H₂]



end UnivariateML.BW1Bounds

end
