module

public import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Real enclosures for coefficient rounding

## Deviations
The caller supplies the exact rounding cuts and ownership of each cut.
This module does not encode IEEE bits or prove floating-point evaluation bounds.
-/

@[expose] public section

open Set

namespace UnivariateML.Generic.Rounding

variable {D : Set ℝ} {f : ℝ → ℝ} {a b r : ℝ}

/-- Non-strict endpoint signs allow a root on either endpoint. -/
theorem bracket (hf : StrictAntiOn f D) (ha : a ∈ D) (hb : b ∈ D)
    (hr : r ∈ D) (hz : f r = 0) (hl : 0 ≤ f a) (hu : f b ≤ 0) :
    r ∈ Icc a b := by
  constructor
  · exact le_of_not_gt fun h ↦ (hf hr ha h).not_ge (by simpa only [hz] using hl)
  · exact le_of_not_gt fun h ↦ (hf hb hr h).not_ge (by simpa only [hz] using hu)

/-- A positive lower derivative bound controls the correction from one probe.
The two endpoints are ordered even when the residual is negative. -/
theorem residual (hD : Convex ℝ D) (hc : ContinuousOn f D)
    (hd : DifferentiableOn ℝ f (interior D)) {m : ℝ} (hm : 0 < m)
    (hl : ∀ x ∈ interior D, m ≤ deriv f x) (hr : r ∈ D) (hz : f r = 0)
    (ha : a ∈ D) :
    r ∈ Icc (min a (a - f a / m)) (max a (a - f a / m)) := by
  have h := hD.mul_sub_le_image_sub_of_le_deriv hc hd hl
  rcases le_total r a with hle | hle
  · have H := h r hr a ha hle
    rw [hz, sub_zero, mul_comm] at H
    exact ⟨min_le_of_right_le (by linarith [(le_div_iff₀ hm).mpr H]), le_max_of_le_left hle⟩
  · have H := h a ha r hr hle
    rw [hz, zero_sub] at H
    have hdiv : f a / m ≤ a - r := (div_le_iff₀ hm).mpr (by linarith)
    exact ⟨min_le_of_left_le hle, le_max_of_le_right (by linarith)⟩

theorem increasing (hf : MonotoneOn f (Icc a b)) (hr : r ∈ Icc a b) :
    f r ∈ Icc (f a) (f b) :=
  ⟨hf (left_mem_Icc.mpr (hr.1.trans hr.2)) hr hr.1,
   hf hr (right_mem_Icc.mpr (hr.1.trans hr.2)) hr.2⟩

theorem decreasing (hf : AntitoneOn f (Icc a b)) (hr : r ∈ Icc a b) :
    f r ∈ Icc (f b) (f a) :=
  ⟨hf hr (right_mem_Icc.mpr (hr.1.trans hr.2)) hr.2,
   hf (left_mem_Icc.mpr (hr.1.trans hr.2)) hr hr.1⟩

/-- Distinct ownership flags also cover the split at signed zero. -/
def cell (l u : ℝ) (left right : Prop) : Set ℝ :=
  {x | (l < x ∨ l = x ∧ left) ∧ (x < u ∨ x = u ∧ right)}

theorem in_cell {l u : ℝ} {left right : Prop}
    (ha : a ∈ cell l u left right) (hb : b ∈ cell l u left right)
    (hr : r ∈ Icc a b) : r ∈ cell l u left right := by
  constructor
  · rcases hr.1.eq_or_lt with h | h
    · exact h ▸ ha.1
    · exact Or.inl (lt_of_le_of_lt (ha.1.elim le_of_lt fun e ↦ e.1.le) h)
  · rcases hr.2.eq_or_lt with h | h
    · exact h.symm ▸ hb.2
    · exact Or.inl (lt_of_lt_of_le h (hb.2.elim le_of_lt fun e ↦ e.1.le))

end UnivariateML.Generic.Rounding
