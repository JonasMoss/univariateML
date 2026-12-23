module

public import Asymptotics.Edge.FractionalLikelihood
import all Asymptotics.Edge.General
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Concavity of the canonical fractional FKML endpoint criterion

Each feasible logarithm is concave in the common outward shift. The
compensating term is linear and hence preserves the inequality.

## Deviations
The criterion is the canonical compensated finite-sample approximation.
This result does not bound the remainder in the actual FKML likelihood.
-/

public section

open MeasureTheory Set
namespace Asymptotics.FKMLFractional

theorem canonical_concave {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} {α : ℝ} (hα : 1 < α) (s : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {w : Ω} (hw : ∀ i < n, 0 < s.obs i w) :
    ConcaveOn ℝ {v | Edge.feasible (Edge.scale 1 α n) n (fun i ↦ s.obs i w) v}
      (fun v ↦ Edge.Window.sampleLog 1 α s v n w) := by
  let d := fun i ↦ Edge.Window.sampleDistance 1 α s n i w
  have hd (i : ℕ) (hi : i < n) : 0 < d i :=
    mul_pos (Real.rpow_pos_of_pos (mul_pos one_pos (Nat.cast_pos.mpr hn)) _) (hw i hi)
  constructor
  · intro x hx y hy a b ha hb hab i hi
    change 0 < d i + (a • x + b • y)
    have hx' : 0 < d i + x := hx i hi
    have hy' : 0 < d i + y := hy i hi
    rw [smul_eq_mul, smul_eq_mul, show d i + (a * x + b * y) =
      a * (d i + x) + b * (d i + y) by linear_combination -(d i) * hab]
    rcases ha.eq_or_lt with rfl | ha'
    · simpa [show b = 1 by linarith] using hy'
    · exact add_pos_of_pos_of_nonneg (mul_pos ha' hx') (mul_nonneg hb hy'.le)
  · intro x hx y hy a b ha hb hab
    have hl (i : ℕ) (hi : i ∈ Finset.range n) :
        a * Edge.Window.logMark x (d i) + b * Edge.Window.logMark y (d i) ≤
          Edge.Window.logMark (a * x + b * y) (d i) := by
      have hi' := Finset.mem_range.mp hi
      have he (v : ℝ) (hv : 0 < d i + v) : 1 + v / d i ∈ Ioi (0 : ℝ) := by
        rw [add_div' _ _ _ (hd i hi').ne', one_mul]
        exact div_pos hv (hd i hi')
      have h := strictConcaveOn_log_Ioi.concaveOn.2 (he x (hx i hi')) (he y (hy i hi')) ha hb hab
      have heq : a * (1 + x / d i) + b * (1 + y / d i) =
          1 + (a * x + b * y) / d i := by
        rw [add_div, mul_div_assoc, mul_div_assoc]
        linear_combination hab
      simpa only [smul_eq_mul, heq, Edge.Window.logMark] using h
    have hsum := Finset.sum_le_sum (s := Finset.range n) hl
    rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum] at hsum
    dsimp only [Edge.Window.sampleLog, smul_eq_mul]
    unfold d at hsum
    linarith only [mul_le_mul_of_nonneg_left hsum (sub_nonneg.mpr hα.le)]

end Asymptotics.FKMLFractional
