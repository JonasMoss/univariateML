module

public import Asymptotics.Families.FKMLContactFastGap
import Mathlib.Tactic

set_option linter.style.header false

/-! # Change in normalized distance under endpoint fitting, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

variable {b t x y p v H m σ : ℝ}

theorem log_change (hx : 0 < x) (hy : 0 < y) :
    |log y-log x| ≤ |y-x| *(x⁻¹+y⁻¹) := by
  have h := log_le_sub_one_of_pos (div_pos hy hx)
  have h' := log_le_sub_one_of_pos (div_pos hx hy)
  rw [log_div hy.ne' hx.ne'] at h
  rw [log_div hx.ne' hy.ne'] at h'
  rw [show y/x-1=(y-x)*x⁻¹ by field_simp] at h
  rw [show x/y-1=-(y-x)*y⁻¹ by field_simp; ring] at h'
  rw [abs_le,mul_add]
  constructor
  · linarith only [h',mul_le_mul_of_nonneg_right (neg_le_abs (y-x)) (inv_pos.mpr hy).le,
      mul_nonneg (abs_nonneg (y-x)) (inv_pos.mpr hx).le]
  linarith only [h,mul_le_mul_of_nonneg_right (le_abs_self (y-x)) (inv_pos.mpr hx).le,
    mul_nonneg (abs_nonneg (y-x)) (inv_pos.mpr hy).le]

theorem gap_change (ht : t ∈ Ico (1/2:ℝ) 1) (hb : 0 < b) (hs : 0 < σ)
    (hm : 0 ≤ m) (hp : 0 < p) (hv : 0 < v)
    (hH : H = t*m+t*σ*(1+1/b)-(1+t)) (hsmall : |H|+m ≤ 1/2)
    (he : gap t 1 p + H = t*σ/b*gap b 1 v) :
    |G b (log v)-G t (log p)| ≤
      (|H|+m)*((gap t 1 p)⁻¹ + (gap t 1 p+H)⁻¹ + 2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx := gap_pos ht0 hp
  have hy : 0 < gap t 1 p+H := by rw [he];exact mul_pos (by positivity) (gap_pos hb hv)
  have hL : 1+t+(H-t*m) = t*σ/b*(1+b) := by rw [hH];field_simp; ring
  have h₁ : 1 ≤ 1+t := by linarith
  have h₂ : 1 ≤ 1+t+(H-t*m) := by
    linarith [ht.1,neg_le_abs H,mul_le_of_le_one_left hm ht.2.le]
  have h₃ := log_change hx hy
  have h₄ := log_change (zero_lt_one.trans_le h₁) (zero_lt_one.trans_le h₂)
  rw [add_sub_cancel_left] at h₃ h₄
  have h₅ := h₄.trans (mul_le_mul
    ((abs_sub H (t*m)).trans (add_le_add le_rfl (show |t*m| ≤ m by
      rw [abs_of_nonneg (by positivity)]; exact mul_le_of_le_one_left hm ht.2.le)))
    (show (1+t)⁻¹ + (1+t+(H-t*m))⁻¹ ≤ 2 by
      linarith [inv_le_one_of_one_le₀ h₁,inv_le_one_of_one_le₀ h₂]) (by
        have := zero_lt_one.trans_le h₂
        positivity) (by positivity))
  rw [G_eq hb hv,G_eq ht0 hp]
  have h₆ : log (gap b 1 v)-log (1+b) - (log (gap t 1 p)-log (1+t)) =
      (log (gap t 1 p+H)-log (gap t 1 p)) - (log (1+t+(H-t*m))-log (1+t)) := by
    rw [he,hL,log_mul (by positivity) (gap_pos hb hv).ne',log_mul (by positivity) (by positivity)]
    ring
  rw [h₆,mul_add _ _ 2]
  exact (abs_sub _ _).trans (add_le_add
    (h₃.trans (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right hm) (by positivity))) h₅)

theorem flux_eq (ht : 0 < t) (hp : 0 < p) :
    FKMLJoint.flux t 1 p = p * (-Gb t (log p) / Gx t (log p)) := by
  have he : exp ((1-t)*log p) = p / p^t := by
    rw [mul_comm,← rpow_def_of_pos hp,rpow_sub hp,rpow_one]
  have hp' : 0 < p^t := by positivity
  unfold FKMLJoint.flux FKMLJoint.numerator jac Gb Gx
  rw [he,sub_self,rpow_zero,rpow_one,rpow_sub hp,rpow_one]
  have h : t + (1-t)*(t*(p/p^t))/(1+t*(p/p^t)) =
      t*(1+p/p^t)/(1+t*(p/p^t)) := by field_simp; ring
  rw [h]
  field_simp
  ring

end Asymptotics.FKMLContact.Fast
