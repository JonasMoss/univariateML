module

public import UnivariateML.Family.BW1Burr

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Real Set
open UnivariateML.BW1Burr (bulk)

namespace UnivariateML.BW1Bulk

noncomputable section

private def weight (k : ℝ) : Fin 7 → ℝ :=
  Fin.cons ((1 - 6*k)/(1+k)) (fun _ ↦ 1)

private theorem entropy_lower {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) :
    2 * a * (1 - a) ≤ binEntropy a := by
  have ha0 : 0 ≤ a := ha.1
  have ha1 : a ≤ 1 := ha.2
  by_cases h0 : a = 0
  · simp [h0]
  by_cases h1 : a = 1
  · simp [h1]
  have h := mul_le_mul_of_nonneg_left
    (log_le_sub_one_of_pos (ha0.lt_of_ne (Ne.symm h0))) ha0
  have h' := mul_le_mul_of_nonneg_left
    (log_le_sub_one_of_pos (sub_pos.mpr (ha1.lt_of_ne h1))) (sub_nonneg.mpr ha1)
  rw [binEntropy_eq_negMulLog_add_negMulLog_one_sub]
  unfold negMulLog
  nlinarith only [h, h']

private theorem bulk_mean_pos {u : ℝ} (hu : 0 ≤ u) :
    0 < BurrHeld.avg (bulk u) := by
  norm_num [BurrHeld.avg, bulk, Fin.sum_univ_succ]
  linarith


private theorem lower_shape_dual {u k c b : ℝ} (hu : 0 ≤ u)
    (hk0 : 0 < k) (hk1 : k ≤ 1/8) (hc : 0 < c) :
    BW1Burr.objective u (k,c,b) ≤ BurrFree.paretoValue (bulk u) -
      (1+k)* (binEntropy ((1-6*k)/(1+k)) / 7) + 1/100000000 := by
  let a := (1 - 6*k)/(1+k)
  have h1k : 0 < 1+k := by positivity
  have ha : a ∈ Icc (0 : ℝ) 1 :=
    ⟨div_nonneg (by linarith) h1k.le, (div_le_one h1k).mpr (by linarith)⟩
  have hw (i : Fin 7) : weight k i ∈ Icc (0 : ℝ) 1 := by
    refine Fin.cases ha (fun j ↦ ?_) i
    simp [weight]
  have hmean : BurrHeld.avg (weight k) = 1 / (1+k) := by
    norm_num [weight, BurrHeld.avg, Fin.sum_univ_succ]
    field_simp
    ring
  have hR : k * BurrHeld.avg (bulk u) =
      BurrHeld.avg (fun i ↦ ((1+k)*weight k i-1)*bulk u i) := by
    norm_num [BurrHeld.avg, weight, bulk, Fin.sum_univ_succ]
    ring
  have hE : BurrHeld.avg (fun i ↦ binEntropy (weight k i)) = binEntropy a / 7 := by
    norm_num [weight, BurrHeld.avg, Fin.sum_univ_succ, a]
  have hD := bulk_mean_pos hu
  have hU := BW1Burr.bulk_dual_uniform hk0 (by linarith) hc (weight k) hw hmean
    hR (mul_pos hk0 hD) (b := b)
  rw [hE, show k / (k * BurrHeld.avg (bulk u)) = (BurrHeld.avg (bulk u))⁻¹ by
    field_simp, log_inv] at hU
  exact hU

/-- The whole lower band is bounded by the bulk Pareto height plus the
rational allowance for the outlier. -/
theorem lower_shape_upper {u k c b : ℝ} (hu : 0 ≤ u)
    (hk₀ : 0 < k) (hk₁ : k ≤ 1/8) (hc : 0 < c) :
    BW1Burr.objective u (k,c,b) ≤
      BurrFree.paretoValue (bulk u) + 1/100000000 := by
  have hplus : 0 < 1+k := by positivity
  have h₀ : 0 ≤ (1-6*k)/(1+k) := div_nonneg (by linarith) hplus.le
  have h₁ : (1-6*k)/(1+k) ≤ 1 := (div_le_one hplus).mpr (by linarith)
  have hE := mul_nonneg hplus.le (div_nonneg (binEntropy_nonneg h₀ h₁) (by norm_num : (0:ℝ) ≤ 7))
  linarith only [lower_shape_dual (b := b) hu hk₀ hk₁ hc, hE]

/-- One explicit dual vector gives a uniform strict separator bound for
the full weighted sample. -/
theorem separator_upper {u k c b : ℝ} (hu : 0 ≤ u)
    (hk : k ∈ Icc ((2 : ℝ)^20)⁻¹ (1/8)) (hc : 0 < c) :
    BW1Burr.objective u (k,c,b) <
      BurrFree.paretoValue (bulk u) - (1/1000000) := by
  let a := (1 - 6*k)/(1+k)
  have hk0 : 0 < k := (by norm_num : 0 < ((2 : ℝ)^20)⁻¹).trans_le hk.1
  have hk1 : k ≤ 1/8 := hk.2
  have h1k : 0 < 1+k := by positivity
  have ha : a ∈ Icc (0 : ℝ) 1 :=
    ⟨div_nonneg (by linarith) h1k.le, (div_le_one h1k).mpr (by linarith)⟩
  have hU := lower_shape_dual (b := b) hu hk0 hk1 hc
  have hp : (1 + k) * (binEntropy a / 7) ≥ 2 * a * k := by
    have h := mul_le_mul_of_nonneg_left (entropy_lower ha) (show 0 ≤ (1+k)/7 by positivity)
    have he : (1-a) * (1+k) = 7*k := by
      dsimp [a]
      field_simp
      ring
    nlinarith only [h, congrArg (fun s : ℝ ↦ 2*a*s) he]
  have hgap : 101/100000000 < 2*a*k := by
    by_cases h : k ≤ 1/32
    · have ha' : (3 : ℝ)/4 ≤ a := (le_div_iff₀ h1k).mpr (by linarith)
      have hm := mul_le_mul_of_nonneg_right ha' hk0.le
      have hl := hk.1
      norm_num at hl
      linarith
    · have ha' : (2 : ℝ)/9 ≤ a := (le_div_iff₀ h1k).mpr (by linarith)
      have hm := mul_le_mul_of_nonneg_right ha' hk0.le
      have hl : (1 : ℝ)/32 < k := lt_of_not_ge h
      linarith
  change BW1Burr.objective u (k,c,b) ≤ BurrFree.paretoValue (bulk u) -
    (1+k)*(binEntropy a/7) + 1/100000000 at hU
  linarith only [hU, hp, hgap]

end

end UnivariateML.BW1Bulk

end
