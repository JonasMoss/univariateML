module

public import Asymptotics.Families.FKMLContactGapProfile
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite endpoint gaps along FKML location and scale profiles, issue #142 -/

public section
noncomputable section
open Real Set Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {L : Bool} {t a p e H x : ℝ}

private theorem tail_bounds (ha : a ∈ Icc (1/2:ℝ) 1) (hp : p ∈ Ioo (0:ℝ) 1) :
    1-p ≤ tail a p ∧ tail a p ≤ (1+2*(1-a))*(1-p) := by
  have ha0 : 0 < a := by linarith [ha.1]
  constructor
  · have h := (FKMLWindows.opposite_bounds (by linarith : -1 ≤ a) ha.2
      (sub_nonneg.mpr hp.2.le) (sub_lt_self 1 hp.1)).1
    simpa only [FKMLWindows.opposite,sub_sub_cancel,tail] using h
  rw [tail,ite_eq_right ha0.ne']
  apply (div_le_div_of_nonneg_right
    (sub_le_sub_left (self_le_rpow_of_le_one hp.1.le hp.2.le ha.2) 1) ha0.le).trans
  rw [div_le_iff₀ ha0]
  have hs : 1 ≤ (1+2*(1-a))*a := by nlinarith [ha.1,ha.2]
  nlinarith [mul_le_mul_of_nonneg_right hs (sub_nonneg.mpr hp.2.le)]

theorem opposite_gap_compare (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    gap t 1 (1-p) ≤ gap t a (1-p) ∧
      gap t a (1-p) ≤ (1+2*(1-a))*gap t 1 (1-p) := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨hl,hu⟩ := tail_bounds ha hp
  rw [show gap t 1 (1-p) = (1-p)^t+t*(1-p) by simp [gap,FKMLWindows.opposite]]
  change (1-p)^t+t*(1-p) ≤ (1-p)^t+t*tail a (1-(1-p)) ∧
    (1-p)^t+t*tail a (1-(1-p)) ≤ _
  rw [sub_sub_cancel]
  refine ⟨add_le_add_right (mul_le_mul_of_nonneg_left hl ht0.le) _,?_⟩
  nlinarith only [mul_le_mul_of_nonneg_left hu ht0.le,
    mul_nonneg (sub_nonneg.mpr ha.2) (rpow_pos_of_pos (sub_pos.mpr hp.2) t).le]

theorem opposite_gap_upper (ht : t ∈ Ico (1/2:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) : gap t a (1-p) ≤ 3*(1-p)^t := by
  have hy := sub_pos.mpr hp.2
  have h₁ := self_le_rpow_of_le_one hy.le (sub_le_self _ hp.1.le) ht.2.le
  have h₂ : tail a p ≤ 2*(1-p) := (tail_bounds ha hp).2.trans
    (mul_le_mul_of_nonneg_right (by linarith [ha.1]) hy.le)
  have h₃ : t*tail a p ≤ tail a p :=
    mul_le_of_le_one_left (hy.le.trans (tail_bounds ha hp).1) ht.2.le
  change (1-p)^t+t*tail a (1-(1-p)) ≤ _
  rw [sub_sub_cancel]
  linarith

theorem path_gap (ht : 0 < t) (hx : physical (path L t e H) p = x) :
    let q := path L t e H
    q.1.2 * gap t q.2.1 (1-p) = 1+H-t*(x-1) := by
  intro q
  change physical q p = x at hx
  have hb : q.2.2 = t := rfl
  have he : t*(q.1.1-1)+q.1.2 = 1+H := by
    cases L <;> simp [q,path]
    rw [mul_div_cancel₀ _ ht.ne',add_comm]
  rw [physical,hb,show tail t (1-p) = (1-(1-p)^t)/t by rw [tail,ite_eq_right ht.ne']] at hx
  change q.1.2*((1-p)^t+t*tail q.2.1 (1-(1-p))) = _
  rw [sub_sub_cancel,← hx,← he]
  field_simp
  ring

end Asymptotics.FKMLContact
