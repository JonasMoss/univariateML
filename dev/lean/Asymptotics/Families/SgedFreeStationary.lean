module

public import Asymptotics.Families.Twopiece3SgedUniformChart
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # Interior score equations for SGED with free skew

Vary the two kernel widths independently, then vary the join. The
positive-part powers are differentiable even at observations on the join.

## Deviations

The shape is strictly greater than one. The fit maximizes at this fixed
shape over all joins and both strictly positive widths.
-/

@[expose] public section

open Real Filter Set Topology
namespace Asymptotics.SgedFreeStationary
open Twopiece3SgedUniformChart
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {n : ℕ} {ν c a b w W : ℝ}

private theorem pos_deriv (hν : 1 < ν) (z : ℝ) :
    HasDerivAt (fun u : ℝ ↦ (max u 0) ^ ν) (ν * (max z 0) ^ (ν - 1)) z := by
  have hv := sub_pos.mpr hν
  rcases lt_trichotomy z 0 with hz | rfl | hz
  · rw [max_eq_right hz.le, zero_rpow hv.ne', mul_zero]
    apply (hasDerivAt_const z ((0 : ℝ) ^ ν)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hz] with y hy
    rw [max_eq_right (le_of_lt (show y < 0 from hy))]
  · rw [max_self, zero_rpow hv.ne', mul_zero]
    have h₁ : HasDerivWithinAt (fun u : ℝ ↦ (max u 0) ^ ν) 0 (Iic 0) 0 := by
      apply (hasDerivAt_const (0 : ℝ) ((0 : ℝ) ^ ν)).hasDerivWithinAt.congr
      · exact fun u hu ↦ by rw [max_eq_right (show u ≤ 0 from hu)]
      · rw [max_self]
    have h₂ : HasDerivWithinAt (fun u : ℝ ↦ (max u 0) ^ ν) 0 (Ici 0) 0 := by
      have hu : HasDerivAt (fun u : ℝ ↦ u ^ ν) 0 0 := by
        simpa [zero_rpow hv.ne'] using
          (hasDerivAt_id' (0 : ℝ)).rpow_const (Or.inr hν.le)
      apply hu.hasDerivWithinAt.congr
      · exact fun u hu ↦ by rw [max_eq_left (show 0 ≤ u from hu)]
      · rw [max_self]
    exact (h₁.union h₂).hasDerivAt (by rw [Iic_union_Ici]; exact univ_mem)
  · rw [max_eq_left hz.le]
    have h : HasDerivAt (fun u : ℝ ↦ u ^ ν) (ν * z ^ (ν - 1)) z := by
      simpa using (hasDerivAt_id' z).rpow_const (Or.inr hν.le)
    apply h.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hz] with y hy
    rw [max_eq_left (le_of_lt (show 0 < y from hy))]

private theorem width_deriv (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i) (hν : 1 < ν)
    (ha : 0 < a) :
    HasDerivAt (fun s ↦ ∑ i, (x i / s) ^ ν)
      ((-ν / a) * ∑ i, (x i / a) ^ ν) a := by
  rw [Finset.mul_sum]
  refine HasDerivAt.fun_sum fun i _ ↦ ?_
  have h : HasDerivAt (fun s ↦ x i / s) ((0 * a - x i * 1) / a ^ 2) a :=
    (hasDerivAt_const a (x i)).div (hasDerivAt_id' a) ha.ne'
  apply (h.rpow_const (Or.inr hν.le)).congr_deriv
  have ht := Real.rpow_add_one' (div_nonneg (hx i) ha.le)
    (show ν - 1 + 1 ≠ 0 by linarith)
  rw [sub_add_cancel] at ht
  rw [ht]
  field_simp
  ring

private theorem join_deriv (x : Fin n → ℝ → ℝ) (k : ℝ)
    (hx : ∀ i, HasDerivAt (x i) k c) (hν : 1 < ν) (ha : 0 < a) :
    HasDerivAt (fun s ↦ ∑ i, (max (x i s) 0 / a) ^ ν)
      ((k * ν / a) * ∑ i, (max (x i c) 0 / a) ^ (ν - 1)) c := by
  rw [Finset.mul_sum]
  refine HasDerivAt.fun_sum fun i _ ↦ ?_
  have e (s : ℝ) : max (x i s) 0 / a = max (x i s / a) 0 := by
    rcases le_total (x i s) 0 with h|h
    · rw [max_eq_right h, max_eq_right (div_nonpos_of_nonpos_of_nonneg h ha.le), zero_div]
    · rw [max_eq_left h, max_eq_left (div_nonneg h ha.le)]
  simp_rw [e]
  apply ((pos_deriv hν (x i c / a)).comp c ((hx i).div_const a)).congr_deriv
  ring

private noncomputable def score (x : Fin n → ℝ) (ν c a b : ℝ) :=
  -(n : ℝ) * log (a + b) - (∑ i, (max (c - x i) 0 / a) ^ ν) -
    ∑ i, (max (x i - c) 0 / b) ^ ν

private theorem score_eq (x : Fin n → ℝ) (c : ℝ) (hν : 1 < ν)
    (hw : w ∈ Ioo (0 : ℝ) 1) (hW : 0 < W) :
    freeShapeLogLik x w ν c W =
      score x ν c (w * W) ((1 - w) * W) - n * log (Gamma (1 + 1 / ν)) := by
  have hp : 0 < ν := by linarith
  have hw₁ := hw.1
  have hw₂ := sub_pos.mpr hw.2
  rw [as_ged_eq x hp hw hW]
  unfold UnivariateML.TwoPieceGED.kernelLogLik score
  have hγ := Gamma_pos_of_pos (show 0 < 1 + 1 / ν by positivity)
  rw [log_mul (by positivity) hγ.ne', log_mul (by norm_num) hW.ne',
    show w * W + (1 - w) * W = W by ring]
  have rows (i : Fin n) :
      (|distance w (x i - c) - 0| / W) ^ ν =
      (max (c - x i) 0 / (w * W)) ^ ν + (max (x i - c) 0 / ((1 - w) * W)) ^ ν := by
    unfold distance
    rw [sub_zero, neg_sub, abs_of_nonneg (add_nonneg
      (div_nonneg (le_max_right _ _) hw₁.le)
      (div_nonneg (le_max_right _ _) hw₂.le)), add_div, div_div,
      div_div]
    rcases le_total c (x i) with hi|hi
    · simp [max_eq_right (sub_nonpos.mpr hi), zero_rpow hp.ne']
    · simp [max_eq_right (sub_nonpos.mpr hi), zero_rpow hp.ne']
  simp_rw [rows]
  rw [Finset.sum_add_distrib]
  ring

private theorem width_eq (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    (hν : 1 < ν) (ha : 0 < a) (hb : 0 < b)
    (hm : ∀ s : ℝ, 0 < s →
      -(n : ℝ) * log (s + b) - (∑ i, (x i / s) ^ ν) ≤
      -(n : ℝ) * log (a + b) - (∑ i, (x i / a) ^ ν)) :
    (∑ i, (x i / a) ^ ν) = a / (a + b) * (n / ν) := by
  have h : IsLocalMax (fun s ↦ -(n : ℝ) * log (s + b) - (∑ i, (x i / s) ^ ν)) a := by
    filter_upwards [Ioi_mem_nhds ha] with s hs using hm s hs
  have hz := h.hasDerivAt_eq_zero
    (((((hasDerivAt_id' a).add_const b).log (add_pos ha hb).ne').const_mul (-(n : ℝ))).sub
      (width_deriv x hx hν ha))
  have hp : 0 < ν := by linarith
  field_simp at hz ⊢
  linarith

private theorem join_eq (x : Fin n → ℝ) (hν : 1 < ν) (ha : 0 < a) (hb : 0 < b)
    (hm : ∀ u, score x ν u a b ≤ score x ν c a b) :
    (∑ i, (max (c - x i) 0 / a) ^ (ν - 1)) / a =
    (∑ i, (max (x i - c) 0 / b) ^ (ν - 1)) / b := by
  have h : IsLocalMax (fun u ↦ score x ν u a b) c := Eventually.of_forall hm
  have hL := join_deriv (c := c) (fun i u ↦ u - x i) 1
    (fun i ↦ (hasDerivAt_id' c).sub_const (x i)) hν ha
  have hR := join_deriv (c := c) (fun i u ↦ x i - u) (-1)
    (fun i ↦ (hasDerivAt_id' c).const_sub (x i)) hν hb
  have hz := h.hasDerivAt_eq_zero
    (((hasDerivAt_const c (-(n : ℝ) * log (a + b))).sub hL).sub hR)
  have hp : 0 < ν := by linarith
  apply mul_left_cancel₀ hp.ne'
  simp only [div_eq_mul_inv] at hz ⊢
  linarith only [hz]

/-- Scores for the two widths and the join at an interior optimizer.
The ratio identity also holds when some observations equal the join. -/
theorem stationary (x : Fin n → ℝ) (hν : 1 < ν) (hw : w ∈ Ioo (0 : ℝ) 1)
    (hW : 0 < W)
    (hmax : ∀ w' ∈ Ioo (0 : ℝ) 1, ∀ c' W', 0 < W' →
      freeShapeLogLik x w' ν c' W' ≤ freeShapeLogLik x w ν c W) :
    let l := fun i ↦ max (c - x i) 0 / (w * W)
    let r := fun i ↦ max (x i - c) 0 / ((1 - w) * W)
    let p := w * (n / ν)
    let q := (1 - w) * (n / ν)
    (∑ i, l i ^ ν) = p ∧ (∑ i, r i ^ ν) = q ∧
      (∑ i, l i ^ (ν - 1)) / p = (∑ i, r i ^ (ν - 1)) / q := by
  have ha := mul_pos hw.1 hW
  have hb := mul_pos (sub_pos.mpr hw.2) hW
  have hm (u s t : ℝ) (hs : 0 < s) (ht : 0 < t) :
      score x ν u s t ≤ score x ν c (w * W) ((1 - w) * W) := by
    have hst := add_pos hs ht
    have hr : s / (s + t) ∈ Ioo (0 : ℝ) 1 :=
      ⟨div_pos hs hst, (div_lt_one hst).mpr (by linarith)⟩
    have h := hmax _ hr u _ hst
    rw [score_eq x u hν hr hst, score_eq x c hν hw hW, sub_le_sub_iff_right,
      sub_mul, div_mul_cancel₀ _ hst.ne', one_mul, add_sub_cancel_left] at h
    exact h
  have hsum : w * W + (1 - w) * W = W := by ring
  refine ⟨?_, ?_, ?_⟩
  · have H := width_eq (fun i ↦ max (c - x i) 0) (fun _ ↦ le_max_right _ _) hν ha hb
      (fun s hs ↦ (sub_le_sub_iff_right _).mp (hm c s _ hs hb))
    rwa [hsum, mul_div_cancel_right₀ _ hW.ne'] at H
  · have H := width_eq (fun i ↦ max (x i - c) 0) (fun _ ↦ le_max_right _ _) hν hb ha
      (by
        intro s hs
        have h := hm c _ s ha hs
        unfold score at h
        rw [add_comm s, add_comm ((1 - w) * W)]
        linarith only [h])
    rwa [add_comm ((1 - w) * W), hsum, mul_div_cancel_right₀ _ hW.ne'] at H
  · have h := join_eq x hν ha hb (fun u ↦ hm u _ _ ha hb)
    rw [div_mul_eq_div_div, div_mul_eq_div_div] at h
    dsimp only
    rw [div_mul_eq_div_div, div_mul_eq_div_div, (div_left_inj₀ hW.ne').mp h]

end Asymptotics.SgedFreeStationary
