module

public import Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-! # Polynomial continuity bounds on FKML quantile subintervals

Issue #142. Keeping the probability above a positive cutoff gives
uniform estimates across the whole fitted shape interval.
-/

public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Strip

variable {d p v a b : ℝ}

private theorem mvt {f g : ℝ → ℝ} {l r x y K : ℝ}
    (hx : x ∈ Icc l r) (hy : y ∈ Icc l r)
    (h : ∀ z ∈ Icc l r, HasDerivAt f (g z) z)
    (hg : ∀ z ∈ Icc l r, |g z| ≤ K) : |f x - f y| ≤ K * |x-y| :=
  Convex.norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun z hz ↦ (h z hz).hasDerivWithinAt) hg (convex_Icc _ _) hy hx

theorem power_bound (hd : 0 < d) (hp : p ∈ Icc d 1) (ha : a ∈ Icc (-1:ℝ) 1) :
    p^(a-1) ≤ (d^2)⁻¹ := by
  have hx := hd.trans_le hp.1
  have h := rpow_le_rpow_of_exponent_ge hx hp.2 (show -(2:ℝ) ≤ a-1 by linarith [ha.1])
  rw [rpow_neg hx.le,rpow_two] at h
  exact h.trans (inv_anti₀ (by positivity) (pow_le_pow_left₀ hd.le hp.1 _))

private theorem log_bound (hd : 0 < d) (hp : p ∈ Icc d 1) : |log p| ≤ d⁻¹ := by
  have hx := hd.trans_le hp.1
  rw [abs_of_nonpos (log_nonpos hx.le hp.2),← log_inv]
  exact (log_le_sub_one_of_pos (by positivity)).trans
    ((sub_le_self _ zero_le_one).trans (inv_anti₀ hd hp.1))

theorem tail_bound (hd : 0 < d) (hp : p ∈ Icc d 1) (ha : a ∈ Icc (-1:ℝ) 1) :
    |tail a p| ≤ (d^2)⁻¹ := by
  have h := mvt (f:=tail a) (g:=fun u ↦ -(u^(a-1))) hp
    (right_mem_Icc.mpr (hp.1.trans hp.2))
    (fun z hz ↦ tail_deriv a (hd.trans_le hz.1))
    (fun z hz ↦ by
      rw [abs_neg,abs_of_pos (rpow_pos_of_pos (hd.trans_le hz.1) _)]
      exact power_bound hd hz ha)
  rw [show tail a 1 = 0 by simp [tail],sub_zero] at h
  exact h.trans (mul_le_of_le_one_right (by positivity) (abs_le.mpr
    ⟨by linarith [hp.1],by linarith [hp.2]⟩))

theorem tail_diff (hd : 0 < d) (hp : p ∈ Ico d 1)
    (ha : a ∈ Icc (-1:ℝ) 1) (hb : b ∈ Icc (-1:ℝ) 1) :
    |tail a p - tail b p| ≤ (d^3)⁻¹ * |a-b| := by
  have hu : p ∈ Ioo (0:ℝ) 1 := ⟨hd.trans_le hp.1,hp.2⟩
  have h := mvt (f:=fun c ↦ -tail c p) (g:=fun c ↦ velocity c p) (K:=(d^3)⁻¹) ha hb
    (fun c _ ↦ shape_deriv ⟨hu.1,hu.2.le⟩ c) (by
      intro c hc
      have hx : p ∈ Icc d 1 := ⟨hp.1,hp.2.le⟩
      apply (velocity_bound hu c).trans
      apply (mul_le_mul_of_nonneg_left ((le_abs_self _).trans (tail_bound hd hx hc))
        (abs_nonneg _)).trans
      apply (mul_le_mul_of_nonneg_right (log_bound hd hx) (by positivity : 0 ≤ (d^2)⁻¹)).trans
      exact le_of_eq (by rw [← mul_inv]; ring_nf))
  simpa only [neg_sub_neg,abs_sub_comm (tail b p)] using h

theorem power_diff (hd : 0 < d) (hp : p ∈ Icc d 1) (hv : v ∈ Icc d 1)
    (ha : a ∈ Icc (-1:ℝ) 1) (hb : b ∈ Icc (-1:ℝ) 1) :
    |p^(a-1) - v^(b-1)| ≤ (d^3)⁻¹ * (|a-b| + 2*|p-v|) := by
  have hx := hd.trans_le hp.1
  have h₁ := mvt (f:=fun c ↦ p^(c-1)) (g:=fun c ↦ p^(c-1)*log p) (K:=(d^3)⁻¹)
    ha hb (by
      intro c _
      convert ((hasDerivAt_id' c).sub_const 1).const_rpow hx using 1
      ring) (by
      intro c hc
      rw [abs_mul,abs_of_pos (rpow_pos_of_pos hx _)]
      apply (mul_le_mul (power_bound hd hp hc) (log_bound hd hp) (abs_nonneg _) (by positivity)).trans
      exact le_of_eq (by rw [← mul_inv]; ring_nf))
  have h₂ := mvt (f:=fun z ↦ z^(b-1)) (g:=fun z ↦ (b-1)*z^(b-1-1)) (K:=2*(d^3)⁻¹)
    hp hv (fun z hz ↦ Real.hasDerivAt_rpow_const (.inl (hd.trans_le hz.1).ne')) (by
      intro z hz
      have hz0 := hd.trans_le hz.1
      rw [abs_mul,abs_of_pos (rpow_pos_of_pos hz0 _),rpow_sub_one hz0.ne',div_eq_mul_inv]
      apply mul_le_mul (show |b-1| ≤ 2 from abs_le.mpr
        ⟨by linarith [hb.1],by linarith [hb.2]⟩) _ (by positivity) (by norm_num)
      apply (mul_le_mul (power_bound hd hz hb) (inv_anti₀ hd hz.1) (by positivity)
        (by positivity)).trans
      exact le_of_eq (by rw [← mul_inv]; ring_nf))
  apply (abs_sub_le _ (p^(b-1)) _).trans
  exact (add_le_add h₁ h₂).trans_eq (by ring)

end Asymptotics.FKMLContact.Strip
