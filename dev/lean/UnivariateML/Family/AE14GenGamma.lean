module

public import UnivariateML.Family.AE8GenGamma
public import UnivariateML.Family.GT3GeneralizedGamma
public import UnivariateML.Generic.AE6Counts

import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.IntervalCases
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! Ordinary-sample almost-everywhere uniqueness for generalized gamma.

## Deviations

The ordinary-sample and fixed-count statements are joined with
two-level nonattainment and the reflected witness. Finiteness of the
signed stationary lists is `GG4GeneralizedGamma.finite_signed_candidates`. -/

@[expose] public section

open Set MeasureTheory Real Filter
open scoped Topology

namespace UnivariateML.AE14GenGamma

noncomputable section

private theorem ae_distinct {n : ℕ} {i j : Fin n} (hij : i ≠ j) :
    ∀ᵐ x : Fin n → ℝ ∂volume, x i ≠ x j := by
  classical
  let f : (Fin n → ℝ) →L[ℝ] ℝ :=
    (ContinuousLinearMap.proj i : (Fin n → ℝ) →L[ℝ] ℝ) - ContinuousLinearMap.proj j
  have hker : LinearMap.ker f.toLinearMap ≠ ⊤ := by
    intro he
    let e : Fin n → ℝ := Pi.single i 1
    have hm : e ∈ LinearMap.ker f.toLinearMap := by simp [he]
    have hz := LinearMap.mem_ker.mp hm
    change e i - e j = 0 at hz
    simp [e, Pi.single_eq_of_ne hij.symm] at hz
  rw [ae_iff]
  have hs : {x : Fin n → ℝ | ¬ x i ≠ x j} = (LinearMap.ker f.toLinearMap : Set _) := by
    ext x
    simp [f, sub_eq_zero]
  rw [hs]
  exact Measure.addHaar_submodule volume _ hker

private theorem ordinary_three_levels {n : ℕ} (hn : 3 ≤ n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∃ i j k, x i < x j ∧ x j < x k := by
  let i : Fin n := ⟨0, by omega⟩
  let j : Fin n := ⟨1, by omega⟩
  let k : Fin n := ⟨2, by omega⟩
  have hij : i ≠ j := by intro h; have := congrArg Fin.val h; simp [i, j] at this
  have hik : i ≠ k := by intro h; have := congrArg Fin.val h; simp [i, k] at this
  have hjk : j ≠ k := by intro h; have := congrArg Fin.val h; simp [j, k] at this
  filter_upwards [ae_distinct hij, ae_distinct hik, ae_distinct hjk] with x h₁ h₂ h₃
  rcases lt_or_gt_of_ne h₁ with h₁ | h₁ <;>
    rcases lt_or_gt_of_ne h₂ with h₂ | h₂ <;>
    rcases lt_or_gt_of_ne h₃ with h₃ | h₃
  all_goals first
    | exact ⟨i, j, k, h₁, h₃⟩
    | exact ⟨i, k, j, h₂, h₃⟩
    | exact ⟨j, i, k, h₁, h₂⟩
    | exact ⟨j, k, i, h₃, h₂⟩
    | exact ⟨k, i, j, h₂, h₁⟩
    | exact ⟨k, j, i, h₃, h₁⟩

private theorem at_most_two_levels {n : ℕ} (hn : 0 < n) (h2 : n ≤ 2) (x : Fin n → ℝ) :
    ∃ a b : ℝ, ∀ i, x i = a ∨ x i = b := by
  interval_cases n
  · exact ⟨x 0, x 0, fun i ↦ Or.inl (congrArg x (Subsingleton.elim i 0))⟩
  · refine ⟨x 0, x 1, fun i ↦ ?_⟩
    fin_cases i <;> simp

private theorem weighted_normal_lt_face {w μ σ : ℝ}
    (hw : 0 < w) (hw₁ : w < 1) (hσ : 0 < σ) :
    w * GenGammaTwoPoint.logDensity μ σ 0 1 +
      (1 - w) * GenGammaTwoPoint.logDensity μ σ 0 (-1) <
      -1 - log (2 * min w (1 - w)) := by
  let c := 2 * min w (1 - w)
  have hc : 0 < c := mul_pos (by norm_num) (lt_min hw (sub_pos.mpr hw₁))
  have hcw : c ≤ 2 * w := mul_le_mul_of_nonneg_left (min_le_left _ _) (by norm_num)
  have hc₁w : c ≤ 2 * (1 - w) :=
    mul_le_mul_of_nonneg_left (min_le_right _ _) (by norm_num)
  have hvar : c ^ 2 ≤ 4 * w * (1 - w) := by
    have h := mul_le_mul hcw hc₁w hc.le (by positivity : 0 ≤ 2 * w)
    nlinarith only [h]
  have hquad : c ^ 2 ≤ w * (1 - μ)^2 + (1 - w) * (-1 - μ)^2 := by
    nlinarith only [hvar, sq_nonneg (μ - (2 * w - 1))]
  have hr : 0 < (c / σ)^2 := sq_pos_of_pos (div_pos hc hσ)
  have hlog := log_le_sub_one_of_pos hr
  rw [log_pow, log_div hc.ne' hσ.ne'] at hlog
  norm_num at hlog
  have hπ : 1 < log (2 * π) := by
    have h : exp 1 < 2 * π := by linarith [exp_one_lt_three, pi_gt_three]
    simpa using log_lt_log (exp_pos 1) h
  have hs := div_le_div_of_nonneg_right hquad (by positivity : 0 ≤ σ^2)
  simp only [GenGammaTwoPoint.logDensity, ite_true, div_pow]
  change _ < -1 - log c
  calc
    _ = -log σ - log (2 * π) / 2 -
        (w * (1 - μ)^2 + (1 - w) * (-1 - μ)^2) / σ^2 / 2 := by ring
    _ ≤ -log σ - log (2 * π) / 2 - (c / σ)^2 / 2 := by
      rw [div_pow]
      linarith
    _ < _ := by linarith

private theorem weighted_positive_lt_face {w μ σ Q : ℝ}
    (hw : 0 < w) (hw₁ : w < 1) (hσ : 0 < σ) (hQ : 0 < Q) :
    w * GenGammaTwoPoint.logDensity μ σ Q 1 +
      (1 - w) * GenGammaTwoPoint.logDensity μ σ Q (-1) <
      -1 - log (2 * min w (1 - w)) := by
  let t := Q / σ
  let k := 1 / Q ^ 2
  let A := w * exp t + (1 - w) * exp (-t)
  let u := log A - t * μ
  have hA : 0 < A := add_pos (mul_pos hw (exp_pos _))
    (mul_pos (sub_pos.mpr hw₁) (exp_pos _))
  have hk : 0 < k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have ht : 0 < t := div_pos hQ hσ
  have he : w * exp (t * (1 - μ)) + (1 - w) * exp (t * (-1 - μ)) = exp u := by
    rw [show t * (1 - μ) = t - t * μ by ring, show t * (-1 - μ) = -t - t * μ by ring]
    dsimp [u]
    rw [exp_sub, exp_sub, exp_sub, exp_log hA]
    unfold A
    ring
  let B := log t + (k * log k - k - log (Gamma k)) - k * (log A - (2 * w - 1) * t)
  have hEq : w * GenGammaTwoPoint.logDensity μ σ Q 1 +
      (1 - w) * GenGammaTwoPoint.logDensity μ σ Q (-1) =
      B + k * (u + 1 - exp u) := by
    simp only [GenGammaTwoPoint.logDensity, ite_eq_right hQ.ne', abs_of_pos hQ]
    change w * (log t + (k * log k - k - log (Gamma k)) -
        k * (exp (t * (1 - μ)) - 1 - t * (1 - μ))) +
      (1 - w) * (log t + (k * log k - k - log (Gamma k)) -
        k * (exp (t * (-1 - μ)) - 1 - t * (-1 - μ))) = _
    rw [← he]
    dsimp only [B, u]
    ring
  rw [hEq]
  have h := add_one_le_exp u
  exact (add_le_of_nonpos_right (mul_nonpos_of_nonneg_of_nonpos hk.le (by linarith))).trans_lt
    (Shape3GenGamma.weighted_two_level_signed_profile_lt_face hw hw₁ ht hk)

private theorem density_reflect (μ σ Q z : ℝ) :
    GenGammaTwoPoint.logDensity μ σ Q z =
      GenGammaTwoPoint.logDensity (-μ) σ (-Q) (-z) := by
  by_cases hQ : Q = 0
  · subst Q
    simp only [GenGammaTwoPoint.logDensity, neg_zero, ite_true]
    rw [show -z - (-μ) = -(z - μ) by ring, neg_div, neg_sq]
  · simp only [GenGammaTwoPoint.logDensity, ite_eq_right hQ, ite_eq_right (neg_ne_zero.mpr hQ),
      abs_neg, neg_sq]
    rw [show (-Q) / σ * (-z - (-μ)) = Q / σ * (z - μ) by ring]

/-- Each finite fit in standardized log units loses strictly to the better
cutoff at two levels, including the normal seam and either signed shape. -/
private theorem weighted_lt_face {w μ σ Q : ℝ}
    (hw : 0 < w) (hw₁ : w < 1) (hσ : 0 < σ) :
    w * GenGammaTwoPoint.logDensity μ σ Q 1 +
      (1 - w) * GenGammaTwoPoint.logDensity μ σ Q (-1) <
      -1 - log (2 * min w (1 - w)) := by
  rcases lt_trichotomy Q 0 with hQ | rfl | hQ
  · rw [density_reflect μ σ Q 1, density_reflect μ σ Q (-1)]
    norm_num only [neg_neg]
    have h := weighted_positive_lt_face
      (w := 1 - w) (μ := -μ) (sub_pos.mpr hw₁) (by linarith) hσ (neg_pos.mpr hQ)
    rw [show 1 - (1 - w) = w by ring, min_comm (1 - w) w, add_comm] at h
    exact h
  · exact weighted_normal_lt_face hw hw₁ hσ
  · exact weighted_positive_lt_face hw hw₁ hσ hQ

private theorem density_standardize {μ σ Q y m d : ℝ} (hσ : 0 < σ) (hd : 0 < d) :
    GenGammaTwoPoint.logDensity μ σ Q y =
      GenGammaTwoPoint.logDensity ((μ - m) / d) (σ / d) Q ((y - m) / d) - log d := by
  have harg : (((y - m) / d) - ((μ - m) / d)) / (σ / d) = (y - μ) / σ := by
    field_simp
    ring
  by_cases hQ : Q = 0
  · simp only [GenGammaTwoPoint.logDensity, ite_eq_left hQ, harg]
    rw [log_div hσ.ne' hd.ne']
    ring
  · have he : Q / (σ / d) * (((y - m) / d) - ((μ - m) / d)) = Q / σ * (y - μ) := by
      calc
        _ = Q * ((((y - m) / d) - ((μ - m) / d)) / (σ / d)) := by ring
        _ = _ := by rw [harg]; ring
    have hlog : log (|Q| / (σ / d)) = log (|Q| / σ) + log d := by
      rw [div_div_eq_mul_div, mul_div_assoc, log_mul (abs_ne_zero.mpr hQ)
        (div_ne_zero hd.ne' hσ.ne'), log_div hd.ne' hσ.ne',
        log_div (abs_ne_zero.mpr hQ) hσ.ne']
      ring
    simp only [GenGammaTwoPoint.logDensity, ite_eq_right hQ, he, hlog]
    ring

private theorem two_level_no_max {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℝ) (a b : ℝ) (ha : 0 < a) (hab : a < b)
    (hx : ∀ i, x i = a ∨ x i = b) (hA : ∃ i, x i = a) (hB : ∃ i, x i = b) :
    ¬ ∃ p ∈ GenGammaTwoPoint.domain,
      IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p := by
  classical
  let S := Finset.univ.filter (fun i : Fin n ↦ x i = b)
  let T := Finset.univ.filter (fun i : Fin n ↦ x i ≠ b)
  let w : ℝ := S.card / (n : ℝ)
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  have hab' := log_lt_log ha hab
  obtain ⟨i, hi⟩ := hA
  obtain ⟨j, hj⟩ := hB
  have hS : 0 < S.card := Finset.card_pos.mpr ⟨j, by simp [S, hj]⟩
  have hT : 0 < T.card := Finset.card_pos.mpr ⟨i, by simp [T, hi, hab.ne]⟩
  have hST : S.card + T.card = n := by
    simpa only [Finset.card_univ, Fintype.card_fin] using
      (Finset.card_filter_add_card_filter_not (s := Finset.univ) (fun i : Fin n ↦ x i = b))
  have hSTR : (S.card : ℝ) + T.card = n := by exact_mod_cast hST
  have hw : 0 < w := div_pos (by exact_mod_cast hS) hnR
  have hw₁ : w < 1 := (div_lt_one hnR).mpr (by
    have : (0 : ℝ) < T.card := by exact_mod_cast hT
    linarith)
  have hmean (f : ℝ → ℝ) : (∑ k, f (log (x k))) / (n : ℝ) =
      w * f (log b) + (1 - w) * f (log a) := by
    rw [← Finset.sum_filter_add_sum_filter_not Finset.univ (fun i ↦ x i = b)
      (fun k ↦ f (log (x k)))]
    change ((∑ k ∈ S, f (log (x k))) + ∑ k ∈ T, f (log (x k))) / (n : ℝ) = _
    have hUpper : (∑ k ∈ S, f (log (x k))) = S.card * f (log b) := by
      calc
        _ = ∑ _k ∈ S, f (log b) := Finset.sum_congr rfl (fun k hk ↦ by
          rw [(Finset.mem_filter.mp hk).2])
        _ = _ := by simp
    have hLower : (∑ k ∈ T, f (log (x k))) = T.card * f (log a) := by
      calc
        _ = ∑ _k ∈ T, f (log a) := Finset.sum_congr rfl (fun k hk ↦ by
          rw [(hx k).resolve_right (Finset.mem_filter.mp hk).2])
        _ = _ := by simp
    rw [hUpper, hLower, show (T.card : ℝ) = n - S.card by linarith]
    unfold w
    field_simp
  let m := (log a + log b) / 2
  let d := (log b - log a) / 2
  have hd : 0 < d := by dsimp [d]; linarith
  have ⟨hl, hu⟩ := GenGammaTwoPoint.standardize_pair ha hab
  change (log a - m) / d = -1 at hl
  change (log b - m) / d = 1 at hu
  rintro ⟨⟨μ, σ, Q⟩, hp, hm⟩
  have hσ : 0 < σ := hp
  have hfinite := weighted_lt_face (μ := (μ - m) / d) (Q := Q) hw hw₁ (div_pos hσ hd)
  have hJ : Gamma.avgLog x = w * log b + (1 - w) * log a := hmean id
  have hL : GenGammaTwoPoint.sampleLogLik x (μ, σ, Q) <
      -1 - log (2 * d * min w (1 - w)) - Gamma.avgLog x := by
    unfold GenGammaTwoPoint.sampleLogLik
    rw [hmean (fun z ↦ GenGammaTwoPoint.logDensity μ σ Q z - z),
      density_standardize hσ hd (y := log a) (m := m),
      density_standardize hσ hd (y := log b) (m := m), hl, hu,
      log_mul (by positivity : 2 * d ≠ 0) (lt_min hw (sub_pos.mpr hw₁)).ne',
      log_mul two_ne_zero hd.ne', hJ]
    rw [log_mul two_ne_zero (lt_min hw (sub_pos.mpr hw₁)).ne'] at hfinite
    linarith only [hfinite]
  have hpos (k) : 0 < x k := by
    rcases hx k with h | h
    · exact h.symm ▸ ha
    · exact h.symm ▸ ha.trans hab
  have hne : ∃ i j, x i ≠ x j := ⟨i, j, by simpa [hi, hj] using hab.ne⟩
  rcases le_total w (1 - w) with h | h
  · have hs (k) : (-1 : ℝ) * (log (x k) - log a) ≤ 0 := by
      have hk := (hx k).elim (fun hk ↦ hk ▸ le_rfl) (fun hk ↦ hk ▸ hab'.le)
      linarith
    have hface := GT3GeneralizedGamma.face_bound_of_max hn hpos hne hm
      (log a) (-1) (by norm_num) hs
    change -1 - log (-(∑ k, (-1 : ℝ) * (log (x k) - log a)) / (n : ℝ)) -
      Gamma.avgLog x ≤ _ at hface
    rw [neg_div, hmean (fun z ↦ (-1 : ℝ) * (z - log a))] at hface
    have he : -(w * ((-1 : ℝ) * (log b - log a)) +
        (1 - w) * (-1 * (log a - log a))) = 2 * d * w := by unfold d; ring
    rw [he] at hface
    rw [min_eq_left h] at hL
    exact hL.not_ge hface
  · have hs (k) : (1 : ℝ) * (log (x k) - log b) ≤ 0 := by
      have hk := (hx k).elim (fun hk ↦ hk ▸ hab'.le) (fun hk ↦ hk ▸ le_rfl)
      linarith
    have hface := GT3GeneralizedGamma.face_bound_of_max hn hpos hne hm
      (log b) 1 (by norm_num) hs
    change -1 - log (-(∑ k, (1 : ℝ) * (log (x k) - log b)) / (n : ℝ)) -
      Gamma.avgLog x ≤ _ at hface
    rw [neg_div, hmean (fun z ↦ (1 : ℝ) * (z - log b))] at hface
    have he : -(w * ((1 : ℝ) * (log b - log b)) +
        (1 - w) * (1 * (log a - log b))) = 2 * d * (1 - w) := by unfold d; ring
    rw [he] at hface
    rw [min_eq_right h] at hL
    exact hL.not_ge hface

private def witnessCounts : Fin 4 → ℕ := ![1, 10000, 10000, 1]

private def witnessLevels : Fin 4 → ℝ := ![1/4, 1/2, 2, 4]

private def witnessSample := AE5Lomax.expanded witnessCounts witnessLevels

private theorem witness_mean (f : ℝ → ℝ) :
    Gamma.avg (fun i ↦ f (witnessSample i)) =
      (f (1/4) + 10000 * f (1/2) + 10000 * f 2 + f 4) / 20002 := by
  have hN : Fintype.card (Σ i, Fin (witnessCounts i)) = 20002 := by
    norm_num [Fintype.card_sigma, Fintype.card_fin, Fin.sum_univ_four, witnessCounts]
  unfold Gamma.avg witnessSample
  rw [AE6Counts.sum_expanded, hN]
  norm_num [Fin.sum_univ_four, witnessCounts, witnessLevels]

private theorem witness_mean_log : Gamma.avgLog witnessSample = 0 := by
  change Gamma.avg (fun i ↦ log (witnessSample i)) = _
  rw [witness_mean, show (1 / 4 : ℝ) = 4⁻¹ by norm_num,
    show (1 / 2 : ℝ) = 2⁻¹ by norm_num, log_inv, log_inv]
  ring

private theorem witness_variance :
    Gamma.avg (fun i ↦ (log (witnessSample i) - Gamma.avgLog witnessSample)^2) =
      (10004 / 10001 : ℝ) * (log 2)^2 := by
  simp only [witness_mean_log, sub_zero]
  rw [witness_mean (fun t ↦ (log t)^2), show (1 / 4 : ℝ) = 4⁻¹ by norm_num,
    show (1 / 2 : ℝ) = 2⁻¹ by norm_num, log_inv, log_inv, log_four_eq]
  ring

private theorem witness_exp_mean :
    Gamma.avg (fun i ↦ exp ((log 3 / log 2) * log (witnessSample i))) =
      (10000 * (5 / 3) + 41 / 9) / 10001 := by
  have hlog : log (2 : ℝ) ≠ 0 := (log_pos (by norm_num)).ne'
  rw [witness_mean (fun t ↦ exp ((log 3 / log 2) * log t)),
    show (1 / 4 : ℝ) = 4⁻¹ by norm_num,
    show (1 / 2 : ℝ) = 2⁻¹ by norm_num, log_inv, log_inv, log_four_eq]
  have hl : log 3 / log 2 * log 2 = log (3 : ℝ) := div_mul_cancel₀ _ hlog
  rw [show log 3 / log 2 * -(2 * log 2) = -(log 3 + log 3) by
      linear_combination -2 * hl,
    show log 3 / log 2 * -log 2 = -log 3 by linear_combination -hl, hl,
    show log 3 / log 2 * (2 * log 2) = log 3 + log 3 by linear_combination 2 * hl,
    exp_neg, exp_neg, exp_add, exp_log (by norm_num : (0 : ℝ) < 3)]
  norm_num

private theorem witness_height_order :
    let V := (10004 / 10001 : ℝ) * (log 2)^2
    let A : ℝ := (10000 * (5 / 3) + 41 / 9) / 10001
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2
    (-1 - log (2 * log 2) < N) ∧ N < log (log 3 / log 2) - 1 - log A := by
  intro V A N
  have hd : 0 < log (2 : ℝ) := log_pos (by norm_num)
  have ht : 0 < log (3 : ℝ) := log_pos (by norm_num)
  have hV : 0 < V := by dsimp [V]; positivity
  have hA : 0 < A := by norm_num [A]
  have hπ : 0 < 2 * π := by positivity
  constructor
  · have hnum : 2 * π * V < (2 * log 2)^2 * exp 1 := by
      have h : 2 * π * (10004 / 10001 : ℝ) < 4 * exp 1 := by
        have hmult := mul_lt_mul_of_pos_right pi_lt_d2
          (by norm_num : (0 : ℝ) < 2 * (10004 / 10001))
        nlinarith only [hmult, exp_one_gt_two]
      dsimp [V]
      calc
        _ = (2 * π * (10004 / 10001)) * (log 2)^2 := by ring
        _ < (4 * exp 1) * (log 2)^2 := mul_lt_mul_of_pos_right h (sq_pos_of_pos hd)
        _ = _ := by ring
    have h := log_lt_log (mul_pos hπ hV) hnum
    rw [log_mul hπ.ne' hV.ne', log_mul (by positivity) (exp_pos _).ne', log_pow, log_exp] at h
    dsimp [N]
    norm_num at h
    linarith only [h]
  · have hnum : A^2 * exp 1 < 2 * π * V * (log 3 / log 2)^2 := by
      have hπ' : 3.14 < π := pi_gt_d2
      have hlog : 1.098 < log (3 : ℝ) := by linarith [log_three_gt_d9]
      have hsq : (1.098 : ℝ)^2 < (log 3)^2 :=
        sq_lt_sq' (by linarith) hlog
      have hmix := (mul_lt_mul_of_pos_right hπ'
        (by norm_num : (0 : ℝ) < 1.098^2)).trans (mul_lt_mul_of_pos_left hsq pi_pos)
      have hcoef := mul_lt_mul_of_pos_left hmix
        (by norm_num : (0 : ℝ) < 2 * (10004 / 10001))
      have hE := mul_lt_mul_of_pos_left exp_one_lt_d9 (sq_pos_of_pos hA)
      have hrhs : 2 * π * V * (log 3 / log 2)^2 =
          (2 * (10004 / 10001)) * (π * (log 3)^2) := by
        dsimp [V]
        field_simp [hd.ne']
      rw [hrhs]
      dsimp [A] at hE ⊢
      linarith only [hcoef, hE]
    have h := log_lt_log (mul_pos (sq_pos_of_pos hA) (exp_pos _)) hnum
    rw [log_mul (sq_pos_of_pos hA).ne' (exp_pos _).ne', log_pow, log_exp,
      log_mul (mul_pos hπ hV).ne' (sq_pos_of_pos (div_pos ht hd)).ne',
      log_mul hπ.ne' hV.ne', log_pow] at h
    dsimp [N]
    norm_num at h
    linarith only [h]

private theorem witness_levels (i : Fin 4) :
    1 / 4 ≤ witnessLevels i ∧ witnessLevels i ≤ 4 := by
  fin_cases i <;> norm_num [witnessLevels]

private theorem witness_supported (i : Fin (Fintype.card (Σ i, Fin (witnessCounts i)))) :
    1 / 4 ≤ witnessSample i ∧ witnessSample i ≤ 4 :=
  witness_levels _

private theorem witness_has_level (i : Fin 4) :
    ∃ j, witnessSample j = witnessLevels i := by
  have hw (i : Fin 4) : 0 < witnessCounts i := by
    fin_cases i <;> norm_num [witnessCounts]
  exact (AE6Counts.exists_expanded_iff hw witnessLevels (· = witnessLevels i)).mpr ⟨i, rfl⟩

private theorem witness_normal_formula (μ σ : ℝ) :
    GenGammaTwoPoint.sampleLogLik witnessSample (μ, σ, 0) =
      -log σ - log (2 * π) / 2 - ((10004 / 10001) * (log 2)^2 + μ^2) / σ^2 / 2 := by
  change Gamma.avg (fun i ↦ GenGammaTwoPoint.logDensity μ σ 0 (log (witnessSample i)) -
    log (witnessSample i)) = _
  rw [witness_mean (fun z ↦ GenGammaTwoPoint.logDensity μ σ 0 (log z) - log z)]
  simp only [GenGammaTwoPoint.logDensity, ite_true, div_pow]
  rw [show (1 / 4 : ℝ) = 4⁻¹ by norm_num, show (1 / 2 : ℝ) = 2⁻¹ by norm_num,
    log_inv, log_inv, log_four_eq]
  ring

private theorem witness_signed_formula :
    let t := log 3 / log 2
    let A : ℝ := (10000 * (5 / 3) + 41 / 9) / 10001
    GenGammaTwoPoint.sampleLogLik witnessSample (log A / t, 1 / t, 1) =
      log t - 1 - log A := by
  intro t A
  have ht : 0 < t := div_pos (log_pos (by norm_num)) (log_pos (by norm_num))
  have hA : 0 < A := by norm_num [A]
  have hd (z : ℝ) : GenGammaTwoPoint.logDensity (log A / t) (1 / t) 1 z =
      log t - log A + t * z - exp (t * z) / A := by
    have harg : 1 / (1 / t) * (z - log A / t) = t * z - log A := by
      rw [one_div_one_div]
      field_simp
    simp only [GenGammaTwoPoint.logDensity, ite_eq_right one_ne_zero, one_pow, div_one, log_one,
      mul_zero, Gamma_one, abs_one, one_mul, one_div_one_div, sub_zero, zero_sub]
    have harg' : t * (z - log A / t) = t * z - log A := by
      simpa only [one_div_one_div] using harg
    rw [harg', exp_sub, exp_log hA]
    ring
  change Gamma.avg (fun i ↦ GenGammaTwoPoint.logDensity (log A / t) (1 / t) 1
    (log (witnessSample i)) - log (witnessSample i)) = _
  simp only [hd]
  rw [witness_mean (fun z ↦ log t - log A + t * log z - exp (t * log z) / A - log z)]
  have hE := witness_exp_mean
  change Gamma.avg (fun i ↦ exp (t * log (witnessSample i))) = A at hE
  rw [witness_mean (fun v ↦ exp (t * log v))] at hE
  have hM := witness_mean_log
  change Gamma.avg (fun i ↦ log (witnessSample i)) = 0 at hM
  rw [witness_mean log] at hM
  have hquot : A / A = 1 := div_self hA.ne'
  linear_combination (t - 1) * hM - hE / A - hquot

private theorem witness_reflect (p : ℝ × ℝ × ℝ) :
    GenGammaTwoPoint.sampleLogLik witnessSample (-p.1, p.2.1, -p.2.2) =
      GenGammaTwoPoint.sampleLogLik witnessSample p := by
  change Gamma.avg (fun i ↦ GenGammaTwoPoint.logDensity (-p.1) p.2.1 (-p.2.2)
    (log (witnessSample i)) - log (witnessSample i)) =
    Gamma.avg (fun i ↦ GenGammaTwoPoint.logDensity p.1 p.2.1 p.2.2
      (log (witnessSample i)) - log (witnessSample i))
  rw [witness_mean (fun z ↦ GenGammaTwoPoint.logDensity (-p.1) p.2.1 (-p.2.2) (log z) - log z),
    witness_mean (fun z ↦ GenGammaTwoPoint.logDensity p.1 p.2.1 p.2.2 (log z) - log z), show (1 / 4 : ℝ) = 4⁻¹ by norm_num,
    show (1 / 2 : ℝ) = 2⁻¹ by norm_num, log_inv, log_inv]
  rw [density_reflect p.1 p.2.1 p.2.2 (log 4),
    density_reflect p.1 p.2.1 p.2.2 (log 2),
    density_reflect p.1 p.2.1 p.2.2 (-log 2),
    density_reflect p.1 p.2.1 p.2.2 (-log 4)]
  simp only [neg_neg]
  ring

private theorem witness_reflected_pair :
    let D := GenGammaTwoPoint.domain
    let F := GenGammaTwoPoint.sampleLogLik witnessSample
    ∃ p ∈ D, p.2.2 ≠ 0 ∧ IsMaxOn F D p ∧ IsMaxOn F D (-p.1, p.2.1, -p.2.2) := by
  intro D F
  let t := log 3 / log 2
  let A : ℝ := (10000 * (5 / 3) + 41 / 9) / 10001
  let V := (10004 / 10001 : ℝ) * (log 2)^2
  let N := -log (2 * π) / 2 - log V / 2 - 1 / 2
  have ht : 0 < t := div_pos (log_pos (by norm_num)) (log_pos (by norm_num))
  have hV : 0 < V := mul_pos (by norm_num) (sq_pos_of_pos (log_pos (by norm_num)))
  have hs : 0 < sqrt V := sqrt_pos.mpr hV
  obtain ⟨lo, hlo⟩ := witness_has_level 0
  obtain ⟨hi, hhi⟩ := witness_has_level 3
  change witnessSample lo = (1 : ℝ) / 4 at hlo
  change witnessSample hi = 4 at hhi
  have hpos (i) : 0 < witnessSample i := lt_of_lt_of_le (by norm_num) (witness_supported i).1
  have hn : 0 < Fintype.card (Σ i, Fin (witnessCounts i)) := Nat.zero_lt_of_lt hi.isLt
  have hne : ∃ i j, witnessSample i ≠ witnessSample j := ⟨lo, hi, by rw [hlo, hhi]; norm_num⟩
  have hcrit := (GT3GeneralizedGamma.stationary_criterion hn hpos lo hi
    (fun i ↦ hlo.symm ▸ (witness_supported i).1)
    (fun i ↦ hhi.symm ▸ (witness_supported i).2)).2 hne
  have hval : F (0, sqrt V, 0) = N := by
    unfold F
    rw [witness_normal_formula, log_sqrt hV.le, sq_sqrt hV.le]
    change - (log V / 2) - log (2 * π) / 2 - (V + 0^2) / V / 2 = N
    rw [zero_pow (by decide : 2 ≠ 0), add_zero, div_self hV.ne']
    unfold N
    ring
  have ⟨hN, hW⟩ := witness_height_order
  change -1 - log (2 * log 2) < N at hN
  change N < log t - 1 - log A at hW
  obtain ⟨p, hp, hm⟩ := hcrit.mpr (by
    rw [witness_variance, witness_mean_log, hlo, hhi]
    simp only [sub_zero, zero_sub, show (1 / 4 : ℝ) = 4⁻¹ by norm_num,
      log_inv, neg_neg, log_four_eq, max_self, log_inv]
    refine ⟨(0, sqrt V, 0), hs, ?_, Or.inl rfl⟩
    change -log (2 * log 2) - 1 ≤ F (0, sqrt V, 0)
    rw [hval]
    linarith only [hN])
  refine ⟨p, hp, ?_, hm, ?_⟩
  · intro hQ
    rcases p with ⟨m, s, q⟩
    change q = 0 at hQ
    subst q
    have hs' : 0 < s := hp
    have hNR : F (m, s, 0) ≤ N := by
      unfold F
      rw [witness_normal_formula]
      change -log s - log (2 * π) / 2 - (V + m^2) / s^2 / 2 ≤ N
      have h := log_le_sub_one_of_pos (div_pos hV (sq_pos_of_pos hs'))
      rw [log_div hV.ne' (sq_pos_of_pos hs').ne', log_pow] at h
      have hm' : 0 ≤ m^2 / s^2 := by positivity
      rw [add_div]
      unfold N
      norm_num at h
      linarith only [h, hm']
    have hW' : N < F (log A / t, 1 / t, 1) := hW.trans_eq witness_signed_formula.symm
    exact (hW'.trans_le (hm (show 0 < 1 / t from one_div_pos.mpr ht))).not_ge hNR
  · intro q hq
    unfold F
    rw [witness_reflect]
    exact hm hq

/-- The physical fit is a singleton when attained almost everywhere, both at
every positive ordinary sample size and on fixed-count strata with at least
three distinct positive observed levels. -/
theorem all_free_ordinary_and_strata :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) ∧
    (∀ n : ℕ, 0 < n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D := GenGammaTwoPoint.domain
      let L := GenGammaTwoPoint.sampleLogLik x
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
        let D := GenGammaTwoPoint.domain
        let L := GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (let x := AE5Lomax.expanded (![1, 10000, 10000, 1] : Fin 4 → ℕ)
       (![1/4, 1/2, 2, 4] : Fin 4 → ℝ)
     let D := GenGammaTwoPoint.domain
     let F := GenGammaTwoPoint.sampleLogLik x
     ∃ p ∈ D, p.2.2 ≠ 0 ∧ IsMaxOn F D p ∧ IsMaxOn F D (-p.1, p.2.1, -p.2.2)) := by
  have small {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (hx : ∀ i, 0 < x i)
      (h : ∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) : ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p := by
    by_cases hc : ∀ i j, x i = x j
    · exact AE8GenGamma.all_free.1 x hn hx hc
    · push Not at hc
      obtain ⟨i, j, hij⟩ := hc
      obtain ⟨a, b, h⟩ := h
      have both : (∃ i, x i = a) ∧ (∃ i, x i = b) := by
        rcases h i with hi | hi <;> rcases h j with hj | hj
        · exact (hij (hi.trans hj.symm)).elim
        · exact ⟨⟨i, hi⟩, j, hj⟩
        · exact ⟨⟨j, hj⟩, i, hi⟩
        · exact (hij (hi.trans hj.symm)).elim
      obtain ⟨⟨l, hl⟩, ⟨u, hu⟩⟩ := both
      rcases lt_trichotomy a b with hab | hab | hab
      · exact two_level_no_max hn x a b (hl ▸ hx l) hab h ⟨l, hl⟩ ⟨u, hu⟩
      · have hxi : x i = a := (h i).elim id (fun h ↦ h.trans hab.symm)
        have hxj : x j = a := (h j).elim id (fun h ↦ h.trans hab.symm)
        exact (hij (hxi.trans hxj.symm)).elim
      · exact two_level_no_max hn x b a (hu ▸ hx u) hab
          (fun k ↦ (h k).symm) ⟨u, hu⟩ ⟨l, hl⟩
  refine ⟨small, ?_, AE8GenGamma.all_free.2.2, witness_reflected_pair⟩
  intro n hn
  by_cases hlarge : 3 ≤ n
  · let w : Fin n → ℕ := fun _ ↦ 1
    filter_upwards [AE8GenGamma.all_free.2.2 w (fun _ ↦ Nat.zero_lt_one),
      ordinary_three_levels hlarge] with x hx hlevels hpos
    have hL : GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x) =
        GenGammaTwoPoint.sampleLogLik x := by
      funext p
      unfold GenGammaTwoPoint.sampleLogLik
      rw [AE6Counts.sum_expanded w x
        (fun t ↦ GenGammaTwoPoint.logDensity p.1 p.2.1 p.2.2 (log t) - log t)]
      simp [w, Fintype.card_sigma]
    simpa only [hL, GenGammaTwoPoint.domain] using hx hpos hlevels
  · filter_upwards with x hpos
    change (∃ p ∈ GenGammaTwoPoint.domain,
      IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) → _
    intro ha
    exfalso
    exact small x hn hpos (at_most_two_levels hn (by omega) x) ha

private def pairCenter (x : Fin 2 → ℝ) : ℝ := (log (x 0) + log (x 1)) / 2
private def pairRadius (x : Fin 2 → ℝ) : ℝ := (log (x 1) - log (x 0)) / 2

private def pairLik (x : Fin 2 → ℝ) (p : ℝ × ℝ) : ℝ :=
  GenGammaTwoPoint.sampleLogLik x (p.1, 1, p.2)

private def normalHeight (d : ℝ) : ℝ := -log (2 * π) / 2 - d^2 / 2
private def signedHeight (d : ℝ) : ℝ := -1 - log (cosh d)

private theorem pair_normal (x : Fin 2 → ℝ) (μ : ℝ) :
    pairLik x (μ, 0) =
      normalHeight (pairRadius x) - pairCenter x - (μ - pairCenter x)^2 / 2 := by
  simp only [pairLik, GenGammaTwoPoint.sampleLogLik, GenGammaTwoPoint.logDensity, ite_true,
    Fin.sum_univ_two, Nat.cast_ofNat, div_one, log_one]
  unfold normalHeight pairRadius pairCenter
  ring

private theorem pair_signed (x : Fin 2 → ℝ) :
    pairLik x (pairCenter x + log (cosh (pairRadius x)), 1) =
      signedHeight (pairRadius x) - pairCenter x := by
  let d := pairRadius x
  let m := pairCenter x
  have h₀ : log (x 0) - (m + log (cosh d)) = -d - log (cosh d) := by
    dsimp [m, d, pairCenter, pairRadius]
    ring
  have h₁ : log (x 1) - (m + log (cosh d)) = d - log (cosh d) := by
    dsimp [m, d, pairCenter, pairRadius]
    ring
  have he : (exp (-d) + exp d) / cosh d = 2 := by
    rw [cosh_eq]
    have hp := (cosh_pos d).ne'
    rw [cosh_eq] at hp
    field_simp [hp]
    ring
  have hmean : log (x 0) + log (x 1) = 2 * m := by dsimp [m, pairCenter]; ring
  change pairLik x (m + log (cosh d), 1) = signedHeight d - m
  simp only [pairLik, GenGammaTwoPoint.sampleLogLik, GenGammaTwoPoint.logDensity,
    ite_eq_right one_ne_zero, Fin.sum_univ_two, Nat.cast_ofNat, one_pow, div_one, log_one,
    abs_one, one_mul, sub_zero, mul_zero, zero_sub, Gamma_one, h₀, h₁]
  simp only [exp_sub, exp_log (cosh_pos d)]
  unfold signedHeight
  linear_combination -he / 2 - hmean / 2

private theorem pair_reflect (x : Fin 2 → ℝ) (p : ℝ × ℝ) :
    pairLik x (2 * pairCenter x - p.1, -p.2) = pairLik x p := by
  let m := pairCenter x
  have hr (z : ℝ) : GenGammaTwoPoint.logDensity (2 * m - p.1) 1 (-p.2) (2 * m - z) =
      GenGammaTwoPoint.logDensity p.1 1 p.2 z := by
    rw [density_reflect p.1 1 p.2 z]
    simp only [GenGammaTwoPoint.logDensity,
      show 2 * m - z - (2 * m - p.1) = -z - (-p.1) by ring]
  have h₀ : 2 * m - log (x 0) = log (x 1) := by dsimp [m, pairCenter]; ring
  have h₁ : 2 * m - log (x 1) = log (x 0) := by dsimp [m, pairCenter]; ring
  change pairLik x (2 * m - p.1, -p.2) = pairLik x p
  unfold pairLik GenGammaTwoPoint.sampleLogLik
  rw [Fin.sum_univ_two, Fin.sum_univ_two]
  dsimp only
  have e₀ := hr (log (x 0))
  have e₁ := hr (log (x 1))
  rw [h₀] at e₀
  rw [h₁] at e₁
  rw [e₀, e₁]
  ring

private theorem pair_gap : normalHeight (log 4) < signedHeight (log 4) := by
  have hcosh : cosh (log 4) = 17 / 8 := by
    rw [cosh_eq, exp_neg, exp_log (by norm_num : (0 : ℝ) < 4)]
    norm_num
  have hC : log (17 / 8 : ℝ) < 4 / 5 := by
    rw [show (17 / 8 : ℝ) = 2 * (17 / 16) by norm_num,
      log_mul two_ne_zero (by norm_num)]
    have h := log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 17 / 16)
    linarith only [h, log_two_lt_d9]
  have hπ : 7 / 4 < log (2 * π) := by
    have h := log_lt_log (by norm_num : (0 : ℝ) < 6)
      (show (6 : ℝ) < 2 * π by linarith [pi_gt_three])
    rw [show (6 : ℝ) = 2 * 3 by norm_num, log_mul two_ne_zero (by norm_num)] at h
    linarith only [h, log_two_gt_d9, log_three_gt_d9]
  have hd : (11 / 8 : ℝ) < log 4 := by rw [log_four_eq]; linarith [log_two_gt_d9]
  have hD : (11 / 8 : ℝ)^2 < (log 4)^2 := sq_lt_sq' (by linarith) hd
  unfold normalHeight signedHeight
  rw [hcosh]
  linarith only [hπ, hD, hC]

private theorem pair_open_gap :
    ∃ U : Set (Fin 2 → ℝ), IsOpen U ∧ (![1 / 4, 4] : Fin 2 → ℝ) ∈ U ∧
      ∀ x ∈ U, (∀ i, 0 < x i) ∧ normalHeight (pairRadius x) < signedHeight (pairRadius x) := by
  let x₀ : Fin 2 → ℝ := ![1 / 4, 4]
  have h₀ : x₀ 0 = 1 / 4 := rfl
  have h₁ : x₀ 1 = 4 := rfl
  have hr : pairRadius x₀ = log 4 := by
    unfold pairRadius
    rw [h₀, h₁, show (1 / 4 : ℝ) = 4⁻¹ by norm_num, log_inv]
    ring
  have hpos (i : Fin 2) : 0 < x₀ i := by
    fin_cases i <;> norm_num [x₀]
  have hlog (i : Fin 2) : ContinuousAt (fun x : Fin 2 → ℝ ↦ log (x i)) x₀ :=
    (continuousAt_log (hpos i).ne').comp (f := fun x : Fin 2 → ℝ ↦ x i)
      (continuous_apply i).continuousAt
  have hc : ContinuousAt pairRadius x₀ := ((hlog 1).sub (hlog 0)).div_const 2
  have hs : ContinuousAt signedHeight (pairRadius x₀) :=
    ((continuous_cosh.continuousAt).log (cosh_pos _).ne').const_sub (-1)
  have hn : ContinuousAt normalHeight (pairRadius x₀) :=
    ((continuousAt_id.pow 2).div_const 2).const_sub (-log (2 * π) / 2)
  have hgap : ∀ᶠ x in 𝓝 x₀, normalHeight (pairRadius x) < signedHeight (pairRadius x) :=
    (hn.comp hc).eventually_lt (hs.comp hc) (by
      change normalHeight (pairRadius x₀) < signedHeight (pairRadius x₀)
      rw [hr]
      exact pair_gap)
  have hp : ∀ᶠ x in 𝓝 x₀, ∀ i, 0 < x i :=
    (eventually_all).mpr (fun i ↦ continuousAt_const.eventually_lt
      (continuous_apply i).continuousAt (hpos i))
  obtain ⟨U, hU, ho, hm⟩ := mem_nhds_iff.mp (hp.and hgap)
  exact ⟨U, ho, hm, hU⟩

/-- At positive held scale the fit is almost everywhere unique on the
three-level strata. A positive open neighborhood of the named pair at
scale one has two distinct, reflected global maximizers. -/
theorem held_sigma :
    (∀ σ : ℝ, 0 < σ → ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        ∃! p : ℝ × ℝ, IsMaxOn
          (fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
            (q.1, σ, q.2)) univ p) ∧
    (∃ U : Set (Fin 2 → ℝ), IsOpen U ∧ (![1 / 4, 4] : Fin 2 → ℝ) ∈ U ∧
      ∀ x ∈ U, (∀ i, 0 < x i) ∧
        let L := fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (q.1, 1, q.2)
        let m := (log (x 0) + log (x 1)) / 2
        ∃ p : ℝ × ℝ, p.2 ≠ 0 ∧ IsMaxOn L univ p ∧ IsMaxOn L univ (2 * m - p.1, -p.2)) := by
  refine ⟨fun σ hσ ↦ (AE8GenGamma.held_sigma σ hσ).2, ?_⟩
  obtain ⟨U, ho, hU, hGap⟩ := pair_open_gap
  refine ⟨U, ho, hU, fun x hx ↦ ⟨(hGap x hx).1, ?_⟩⟩
  obtain ⟨p, hp⟩ := (AE8GenGamma.held_sigma 1 one_pos).1 x (by decide)
  change IsMaxOn (pairLik x) univ p at hp
  have hQ : p.2 ≠ 0 := by
    intro hQ
    have h := hp (mem_univ (pairCenter x + log (cosh (pairRadius x)), (1 : ℝ)))
    change pairLik x (pairCenter x + log (cosh (pairRadius x)), 1) ≤ pairLik x p at h
    rw [pair_signed, show p = (p.1, 0) from Prod.ext rfl hQ, pair_normal] at h
    linarith only [h, (hGap x hx).2, sq_nonneg (p.1 - pairCenter x)]
  refine ⟨p, hQ, hp, ?_⟩
  intro q hq
  change pairLik x q ≤ pairLik x (2 * pairCenter x - p.1, -p.2)
  rw [pair_reflect]
  exact hp hq

end

end UnivariateML.AE14GenGamma

end
