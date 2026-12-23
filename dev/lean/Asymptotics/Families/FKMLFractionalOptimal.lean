module

public import Asymptotics.Edge.FractionalLikelihood
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The score zero maximizes the fractional endpoint log experiment

The strict log tangent holds throughout the feasible half-line. Summing
gives strict optimality for a feasible score zero, with the centering
integral left arbitrary.

## Deviations
The finite sample criterion here is the canonical compensated edge term.
Existence of a score zero and transfer to the original likelihood are separate.
-/

public section

open MeasureTheory

namespace Asymptotics.FKMLFractional

open Edge

private theorem mark_tangent {y v z : ℝ} (hy : 0 < y)
    (hv : 0 < y + v) (hz : 0 < y + z) (hne : v ≠ z) :
    Window.logMark v y - Window.logMark z y < (v - z) * (y + z)⁻¹ := by
  have ha : 1 + v / y = (y + v) / y := by field_simp
  have hb : 1 + z / y = (y + z) / y := by field_simp
  have hc : (y + v) / (y + z) ≠ 1 := by
    rw [Ne, div_eq_one_iff_eq hz.ne']
    exact fun h ↦ hne (add_left_cancel h)
  have hd := Real.log_lt_sub_one_of_pos (div_pos hv hz) hc
  rw [Real.log_div hv.ne' hz.ne', show (y + v) / (y + z) - 1 =
    (v - z) * (y + z)⁻¹ by field_simp; ring] at hd
  unfold Window.logMark
  rw [ha, hb, Real.log_div hv.ne' hy.ne', Real.log_div hz.ne' hy.ne']
  linarith

/-- Strict global optimality against every other feasible shift. -/
theorem score_strict {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    {α : ℝ} (hα : 1 < α) (s : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {w : Ω} (hw : ∀ i < n, 0 < s.obs i w) {z : ℝ}
    (hz : feasible (scale 1 α n) n (fun i ↦ s.obs i w) z)
    (hzero : score ν α (scale 1 α n) n (fun i ↦ s.obs i w) z = 0) {v : ℝ}
    (hv : feasible (scale 1 α n) n (fun i ↦ s.obs i w) v) (hne : v ≠ z) :
    Window.sampleLog 1 α s v n w < Window.sampleLog 1 α s z n w := by
  have hr : 0 < scale 1 α n :=
    Real.rpow_pos_of_pos (mul_pos one_pos (Nat.cast_pos.mpr hn)) _
  have hs := Finset.sum_lt_sum_of_nonempty
    (show (Finset.range n).Nonempty from ⟨0, Finset.mem_range.mpr hn⟩)
    (fun i hi ↦ mark_tangent (mul_pos hr (hw i (Finset.mem_range.mp hi)))
      (hv i (Finset.mem_range.mp hi)) (hz i (Finset.mem_range.mp hi)) hne)
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum] at hs
  have hb := mul_lt_mul_of_pos_left hs (sub_pos.mpr hα)
  unfold Window.sampleLog Window.sampleDistance
  unfold score at hzero
  linear_combination hb + (v - z) * hzero

/-- Global maximum of the canonical sample log at the feasible score zero. -/
theorem score_optimal {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    {α : ℝ} (hα : 1 < α) (s : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {w : Ω} (hw : ∀ i < n, 0 < s.obs i w) {z : ℝ}
    (hz : feasible (scale 1 α n) n (fun i ↦ s.obs i w) z)
    (hzero : score ν α (scale 1 α n) n (fun i ↦ s.obs i w) z = 0) :
    IsMaxOn (fun v ↦ Window.sampleLog 1 α s v n w)
      {v | feasible (scale 1 α n) n (fun i ↦ s.obs i w) v} z := by
  intro v hv
  by_cases he : v = z
  · subst v; exact le_rfl
  · exact (score_strict hα s hn hw hz hzero hv he).le

end Asymptotics.FKMLFractional
