module

public import Asymptotics.Families.FKMLContactFastDistance
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quantile displacement controlled by a right FKML gap, issue #142 -/

public section
noncomputable section
open Real Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {t p v η x y : ℝ}

private theorem gap_ordered (ht : t ∈ Ico (1/2:ℝ) 1) (hx : 0 < x) (hxy : x ≤ y) :
    y-x ≤ 2*(gap t 1 y-gap t 1 x) ∧
    log y-log x ≤ 2*(log (gap t 1 y)-log (gap t 1 x)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hy := hx.trans_le hxy
  constructor
  · rw [Fast.gap_one,Fast.gap_one]
    nlinarith [rpow_le_rpow hx.le hxy ht0.le,ht.1]
  have hl := log_le_log hx hxy
  have he := exp_le_exp.mpr (mul_le_mul_of_nonneg_left hl (sub_nonneg.mpr ht.2.le))
  have hh := log_le_log (by positivity : 0 < 1+t*exp ((1-t)*log x))
    (add_le_add_right (mul_le_mul_of_nonneg_left he ht0.le) 1)
  have h₁ := Fast.G_eq ht0 hx
  have h₂ := Fast.G_eq ht0 hy
  unfold Fast.G at h₁ h₂
  nlinarith [ht.1]

theorem gap_move (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) :
    |v-p| ≤ 2*|gap t 1 (1-v)-gap t 1 (1-p)| := by
  rcases le_total p v with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr h)]
    have hh := (gap_ordered ht (sub_pos.mpr hv.2) (sub_le_sub_left h 1)).1
    linarith only [hh,neg_le_abs (gap t 1 (1-v)-gap t 1 (1-p))]
  rw [abs_of_nonpos (sub_nonpos.mpr h)]
  have hh := (gap_ordered ht (sub_pos.mpr hp.2) (sub_le_sub_left h 1)).1
  linarith only [hh,le_abs_self (gap t 1 (1-v)-gap t 1 (1-p))]

private theorem relative_log (hx : 0 < x) (hy : 0 < y) (hη : 0 ≤ η)
    (hsmall : η ≤ 1/2) (hrel : |y-x| ≤ η*x) : |log y-log x| ≤ 3*η := by
  have h : x/2 ≤ y := by nlinarith [(abs_le.mp hrel).1]
  have hh := inv_anti₀ (by positivity : 0 < x/2) h
  apply (Fast.log_change hx hy).trans
  apply (mul_le_mul hrel (add_le_add_right hh x⁻¹) (by positivity) (by positivity)).trans_eq
  field_simp
  ring

theorem gap_log_move (ht : t ∈ Ico (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) (hη : 0 ≤ η) (hsmall : η ≤ 1/2)
    (hrel : |gap t 1 (1-v)-gap t 1 (1-p)| ≤ η*gap t 1 (1-p)) :
    |log (1-v)-log (1-p)| ≤ 8*η := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx := sub_pos.mpr hp.2
  have hy := sub_pos.mpr hv.2
  have hl := abs_le.mp (relative_log (Fast.gap_pos ht0 hx) (Fast.gap_pos ht0 hy) hη hsmall hrel)
  rcases le_total (1-p) (1-v) with h|h
  · rw [abs_of_nonneg (sub_nonneg.mpr (log_le_log hx h))]
    linarith [(gap_ordered ht hx h).2]
  rw [abs_of_nonpos (sub_nonpos.mpr (log_le_log hy h))]
  linarith [(gap_ordered ht hy h).2]

end Asymptotics.FKMLContact
