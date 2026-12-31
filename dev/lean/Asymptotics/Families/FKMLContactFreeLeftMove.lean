module

public import Asymptotics.Families.FKMLContactFastDistance
public import Asymptotics.Families.FKMLContactRegularLocScaleSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Log probability changes at a free FKML contact

Issue #142. The unit-shape gap has logarithmic derivative at least
one third that of the probability. Isolate the change of shape as
a multiplicative error in that gap.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t a σ p v e : ℝ}

private theorem gap_linear (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    p ≤ gap 1 t p ∧ gap 1 t p ≤ 3*p := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hy := sub_pos.mpr hp.2
  constructor
  · simpa using power_le_gap one_pos (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith,ht.2.le⟩)
      ⟨hp.1.le,hp.2⟩
  rw [contact_gap_eq,tail,ite_eq_right ht0.ne']
  have h := self_le_rpow_of_le_one hy.le (sub_le_self _ hp.1.le) ht.2.le
  have hl : (1-(1-p)^t)/t ≤ 2*p := (div_le_iff₀ ht0).mpr
    (by nlinarith [mul_le_mul_of_nonneg_left ht.1 hp.1.le])
  linarith

private theorem log_gap (ht : t ∈ Ico (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) :
    |log v-log p| ≤ 3*|log (gap 1 t v)-log (gap 1 t p)| := by
  let f := fun x ↦ 3*log (gap 1 t x)-log x
  have hd (x) (hx : x ∈ Ioo (0:ℝ) 1) :
      HasDerivAt f (3*(jac 1 t x/gap 1 t x)-x⁻¹) x :=
    (((gap_deriv one_pos hx).log (hx.1.trans_le (gap_linear ht hx).1).ne').const_mul 3).sub
      (hasDerivAt_log hx.1.ne')
  have hf : DifferentiableOn ℝ f (Ioo 0 1) :=
    fun x hx ↦ (hd x hx).differentiableAt.differentiableWithinAt
  have hm : MonotoneOn f (Ioo 0 1) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ioo _ _) hf.continuousOn (hf.mono interior_subset)
    intro x hx
    have hx' : x ∈ Ioo (0:ℝ) 1 := interior_subset hx
    have hg := gap_linear ht hx'
    rw [(hd x hx').deriv,sub_nonneg,← mul_div_assoc,← one_div,
      div_le_div_iff₀ hx'.1 (hx'.1.trans_le hg.1),one_mul]
    have hj : 1 ≤ jac 1 t x := by
      simp [jac,rpow_nonneg (sub_pos.mpr hx'.2).le]
    nlinarith [mul_le_mul_of_nonneg_right hj hx'.1.le]
  rcases le_total p v with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr (log_le_log hp.1 h))]
    have hh := hm hp hv h
    unfold f at hh
    linarith [le_abs_self (log (gap 1 t v)-log (gap 1 t p))]
  rw [abs_of_nonpos (sub_nonpos.mpr (log_le_log hv.1 h))]
  have hh := hm hv hp h
  unfold f at hh
  linarith [neg_le_abs (log (gap 1 t v)-log (gap 1 t p))]

private theorem log_unit {x : ℝ} (hx : x ∈ Icc (1/2:ℝ) 2) :
    |log x| ≤ 3*|x-1| := by
  have hx' : 0 < x := by linarith [hx.1]
  have h := Fast.log_change one_pos hx'
  rw [log_one,sub_zero,inv_one] at h
  have hi : x⁻¹ ≤ 2 := (inv_le_iff_one_le_mul₀ hx').mpr (by linarith [hx.1])
  exact h.trans (by nlinarith [mul_le_mul_of_nonneg_left hi (abs_nonneg (x-1))])

private theorem shape_log (ht : t ∈ Ico (1/2:ℝ) 1)
    (ha : a ∈ Icc (1/2:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) :
    |log (v^a/a+tail t (1-v))-log (gap 1 t v)| ≤ (1-a)*(|log v|+3) := by
  have h₀ : 0 < a := by linarith [ha.1]
  have hv₀ := hv.1
  have h := gap_linear ht hv
  have hg := hv.1.trans_le h.1
  have hr : 1 ≤ v^(a-1)/a := (le_div_iff₀ h₀).mpr (by
    rw [one_mul]
    exact ha.2.trans (one_le_rpow_of_pos_of_le_one_of_nonpos hv.1 hv.2.le
      (sub_nonpos.mpr ha.2)))
  have he : v^a/a = v^(a-1)/a*v := by rw [rpow_sub_one hv.1.ne'];field_simp
  have hl : gap 1 t v ≤ v^a/a+tail t (1-v) := by
    rw [contact_gap_eq,he]
    exact add_le_add (le_mul_of_one_le_left hv.1.le hr) le_rfl
  have hu : v^a/a+tail t (1-v) ≤ v^(a-1)/a*gap 1 t v := by
    rw [contact_gap_eq,he,mul_add]
    rw [contact_gap_eq] at h
    exact add_le_add le_rfl (le_mul_of_one_le_left (by linarith [h.1]) hr)
  have hu' := log_le_log (hg.trans_le hl) hu
  rw [log_mul (by positivity) hg.ne',log_div (by positivity) h₀.ne',log_rpow hv.1] at hu'
  have ha' := log_unit (x:=a) ⟨ha.1,by linarith [ha.2]⟩
  rw [abs_of_nonpos (sub_nonpos.mpr ha.2)] at ha'
  rw [abs_of_nonneg (sub_nonneg.mpr (log_le_log hg hl)),
    abs_of_nonpos (log_nonpos hv.1.le hv.2.le)]
  linarith [neg_le_abs (log a)]

theorem left_log_move (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hs : σ ∈ Icc (1/2:ℝ) 2) (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (he : gap 1 t p-e = σ*(v^a/a+tail t (1-v))) :
    |log v-log p| ≤ 9*((|σ-1|+(1-a))*(1+|log v|) +
      |e|/p*(1+|log v|+|log p|)) := by
  have hn := sub_nonneg.mpr ha.2
  have hp₀ := hp.1
  have hm : 0 ≤ (|σ-1|+(1-a))*(1+|log v|) := by positivity
  rcases le_total (1/2) (|e|/p) with h|h
  · have hh := mul_le_mul_of_nonneg_right h
      (show 0 ≤ 1+|log v|+|log p| by positivity)
    linarith [abs_sub (log v) (log p),abs_nonneg (log v),abs_nonneg (log p)]
  let x := gap 1 t p
  have hx : p ≤ x := (gap_linear ht hp).1
  have hx' : 0 < x := hp₀.trans_le hx
  have hy : p/2 ≤ x-e := by linarith [(div_le_iff₀ hp₀).mp h,le_abs_self e]
  have hy' := (half_pos hp₀).trans_le hy
  have hl : |log (x-e)-log x| ≤ 3*(|e|/p) := by
    have hh := Fast.log_change hx' hy'
    rw [show x-e-x = -e by ring,abs_neg] at hh
    apply hh.trans
    rw [div_eq_mul_inv,mul_left_comm]
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    have h₁ := inv_anti₀ hp₀ hx
    have h₂ := inv_anti₀ (half_pos hp₀) hy
    rw [inv_div,div_eq_mul_inv] at h₂
    linarith
  have hs₀ : 0 < σ := by linarith [hs.1]
  have hv₀ : 0 < v^a/a+tail t (1-v) := pos_of_mul_pos_right
    (show 0 < σ*(v^a/a+tail t (1-v)) from he ▸ hy') hs₀.le
  unfold x at hl
  rw [he,log_mul hs₀.ne' hv₀.ne'] at hl
  apply (log_gap ht hp hv).trans
  have hh := abs_le.mp hl
  have hh' := abs_le.mp (shape_log ht ha hv)
  have hh'' := abs_le.mp (log_unit hs)
  have h₁ := mul_nonneg (abs_nonneg (σ-1)) (abs_nonneg (log v))
  have h₂ := mul_nonneg hn (abs_nonneg (log v))
  have h₃ := mul_nonneg (show 0 ≤ |e|/p by positivity)
    (add_nonneg (abs_nonneg (log v)) (abs_nonneg (log p)))
  rw [mul_comm 3,← abs_of_pos (show (0:ℝ)<3 by norm_num),← abs_mul,abs_le]
  constructor <;> linarith only [hh,hh',hh'',h₁,h₂,h₃]

end Asymptotics.FKMLContact
