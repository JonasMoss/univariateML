module

public import Asymptotics.Families.FKMLUniqueScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Classical Tukey with common shape above one

The two finite endpoints carry the limiting height of the density.
The special shape two gives a uniform law with half-width equal to half the scale.
-/

@[expose] public section
noncomputable section
open Real Set Asymptotics.FKMLGlobal Asymptotics.FKMLFractional

namespace Asymptotics.FKMLUnique

def high (x : ℝ) (q : Chart) :=
  if x = q.1.1 - q.1.2 / q.2.1 ∨ x = q.1.1 + q.1.2 / q.2.1 then q.1.2⁻¹ else density x q

variable {q : Chart} {x : ℝ}

theorem inside_high_iff (hd : q.2.1 = q.2.2) (ha : 1 < q.2.1) (hs : 0 < q.1.2) :
    (q,x) ∈ inside ↔ x ∈ Ioo (q.1.1 - q.1.2 / q.2.1) (q.1.1 + q.1.2 / q.2.1) := by
  have hp : 0 < q.2.1 := by linarith
  have ht : Continuous (tail q.2.1) := by
    unfold tail
    simp only [hp.ne', ↓reduceIte]
    exact (continuous_const.sub (Real.continuous_rpow_const hp.le)).div_const _
  have hc : Continuous (physical q) := by
    unfold physical
    rw [← hd]
    exact continuous_const.add (continuous_const.mul
      ((ht.comp (continuous_const.sub continuous_id')).sub ht))
  have hm : StrictMonoOn (physical q) (Icc 0 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _) hc.continuousOn
    intro u hu
    rw [interior_Icc] at hu
    rw [(physical_deriv q hu).deriv]
    exact mul_pos hs (add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _))
  have h0 : physical q 0 = q.1.1 - q.1.2 / q.2.1 := by
    simp only [physical, ← hd, tail, hp.ne', ↓reduceIte, sub_zero, Real.one_rpow,
      Real.zero_rpow hp.ne']
    ring
  have h1 : physical q 1 = q.1.1 + q.1.2 / q.2.1 := by
    simp only [physical, ← hd, tail, hp.ne', ↓reduceIte, sub_self, Real.one_rpow,
      Real.zero_rpow hp.ne']
    ring
  rw [← h0, ← h1]
  constructor
  · rintro ⟨_, u, hu, e⟩
    change physical q u = x at e
    rw [← e]
    have hm' := Ioo_subset_Icc_self hu
    exact ⟨hm (left_mem_Icc.mpr zero_le_one) hm' hu.1,hm hm' (right_mem_Icc.mpr zero_le_one) hu.2⟩
  · intro hx
    exact ⟨hs,intermediate_value_Ioo zero_le_one hc.continuousOn hx⟩

theorem high_inside (hd : q.2.1 = q.2.2) (ha : 1 < q.2.1) (hx : (q,x) ∈ inside) :
    high x q = density x q := by
  have hh := (inside_high_iff hd ha hx.1).mp hx
  exact ite_eq_right (not_or.mpr ⟨hh.1.ne',hh.2.ne⟩)

theorem high_off (hd : q.2.1 = q.2.2) (ha : 1 < q.2.1) (hs : 0 < q.1.2)
    (hx : (q,x) ∉ inside)
    (hl : x ≠ q.1.1 - q.1.2 / q.2.1) (hr : x ≠ q.1.1 + q.1.2 / q.2.1) :
    high x q = 0 := by
  have hn : ¬∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x := fun h ↦ hx ⟨hs,h⟩
  rw [high, ite_eq_right (not_or.mpr ⟨hl,hr⟩), density, dite_eq_right hn]
  simp [contact, ← hd, ha.ne']

theorem high_pos_iff (hd : q.2.1 = q.2.2) (ha : 1 < q.2.1) (hs : 0 < q.1.2) :
    0 < high x q ↔ (q,x) ∈ inside ∨ x = q.1.1 - q.1.2 / q.2.1 ∨ x = q.1.1 + q.1.2 / q.2.1 := by
  by_cases hx : (q,x) ∈ inside
  · exact iff_of_true (by rw [high_inside hd ha hx]; exact density_pos hx) (.inl hx)
  by_cases he : x = q.1.1 - q.1.2 / q.2.1 ∨ x = q.1.1 + q.1.2 / q.2.1
  · exact iff_of_true (by rw [high, ite_eq_left he]; exact inv_pos.mpr hs) (.inr he)
  rw [high_off hd ha hs hx (not_or.mp he).1 (not_or.mp he).2]
  simp [hx,he]

theorem high_nonneg (hd : q.2.1 = q.2.2) (ha : 1 < q.2.1) (hs : 0 < q.1.2) :
    0 ≤ high x q := by
  by_cases hx : 0 < high x q
  · exact hx.le
  rw [high_pos_iff hd ha hs,not_or,not_or] at hx
  exact (high_off hd ha hs hx.1 hx.2.1 hx.2.2).ge

theorem high_eq_uniform (hd : q.2.1 = q.2.2) (ha : q.2.1 = 2) (hs : 0 < q.1.2) :
    high x q = if |x - q.1.1| ≤ q.1.2 / 2 then q.1.2⁻¹ else 0 := by
  have ha' : 1 < q.2.1 := by linarith
  have hh : 0 < high x q ↔ |x - q.1.1| ≤ q.1.2 / 2 := by
    rw [high_pos_iff hd ha' hs, inside_high_iff hd ha' hs, ha, mem_Ioo, abs_le]
    grind
  split
  next hx =>
    have h := (high_pos_iff hd ha' hs).mp (hh.mpr hx)
    rcases h with hin | hend
    · rw [high_inside hd ha' hin]
      obtain ⟨_,u,hu,e⟩ := hin
      change physical q u = x at e
      rw [← e, density_physical hs hu, weight, ← hd, ha]
      norm_num
    · exact ite_eq_left hend
  next hx => exact le_antisymm (le_of_not_gt (mt hh.mp hx)) (high_nonneg hd ha' hs)

end Asymptotics.FKMLUnique
