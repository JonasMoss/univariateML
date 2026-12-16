module

public import Asymptotics.Families.ParetoScaleRegular
public import Asymptotics.Families.ParetoShapeBasic

set_option linter.style.header false

/-!
# Physical threshold and upper shape in the joint information matrix

The held-coordinate map keeps the threshold and the third GB2 coordinate.
The general compact-slice transfer only requires consistency and agreement
of the two likelihoods on the chart.

## Deviations

The lower exponent exceeds two. Scale, power and lower shape are held.
The full global result supplies the consistency hypothesis separately.
-/

public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoShapeGlobal

open ParetoClanJoint
open ParetoScaleGlobal (jointVector jointVector_continuous)

local notation "V" => GB2.Parameter
local notation "U" => EuclideanSpace ℝ (Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Threshold and upper shape in the full joint information matrix. -/
@[expose] def jointCoords : Fin 2 ↪ Fin 5 :=
  ⟨![0, 3], by intro i j; fin_cases i <;> fin_cases j <;> decide⟩

private theorem jointVector_truth (t : ℝ) (p : V) :
    jointVector (t, p 2) = Held.freeTruth jointCoords (report t p) := by
  ext i
  fin_cases i <;> rfl

private theorem param_joint (t : ℝ) (p : V) (z : U) :
    param (freeChart t p jointCoords z) = (z 0, params p (z 1)) := by
  apply Prod.ext
  · exact Held.chart_free jointCoords (report t p) z 0
  · ext i
    fin_cases i
    · exact Held.chart_held jointCoords (report t p) z (i := 1)
        (by rintro ⟨j, hj⟩; fin_cases j <;> contradiction)
    · exact Held.chart_held jointCoords (report t p) z (i := 2)
        (by rintro ⟨j, hj⟩; fin_cases j <;> contradiction)
    · exact Held.chart_free jointCoords (report t p) z 1
    · exact Held.chart_held jointCoords (report t p) z (i := 4)
        (by rintro ⟨j, hj⟩; fin_cases j <;> contradiction)

private theorem fitLog_joint (t y : ℝ) (p : V) (z : ℝ × ℝ) :
    fitLog t y (freeChart t p jointCoords (jointVector z)) =
      criterion p (t + exp y) z := by
  rw [fitLog_eq, param_joint]
  rfl

private theorem regular_slice_region {p : V} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1)
    (t : ℝ) : Metric.closedBall (Held.freeTruth jointCoords (report t p)) (regularRadius hp ha t)
      ⊆ jointVector '' region := by
  intro z hz
  have h : freeChart t p jointCoords z ∈ domain := by
    apply (regularRadius_spec hp ha t).2.1
    rw [Metric.mem_closedBall, ← freeChart_truth t p jointCoords,
      (freeChart_isometry t p jointCoords).dist_eq]
    exact Metric.mem_closedBall.mp hz
  have hd := param_domain h
  rw [param_joint] at hd
  exact ⟨(z 0, z 1), hd.1.2.2.1, by ext i; fin_cases i <;> rfl⟩

/-- Regular joint asymptotics in the two physical free coordinates.
Any consistent global near maximizer has the inverse-information limit. -/
theorem regular_near_of_consistent [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ GB2.domain) (ha : 2 < p 0 * p 1) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) region m slack)
    (hc : Consistent P m.estimate (t, p 2)) :
    Efficient P (fun n ω ↦ jointVector (m.estimate n ω)) (jointVector (t, p 2))
      ((information p).submatrix jointCoords jointCoords) :=
  regular_slice_of_consistent hp ha t jointCoords jointVector jointVector_continuous
    (jointVector_truth t p) (regular_slice_region hp ha t) (fun y ↦ fitLog_joint t y p)
    s m slack hs0 hs hm hc

end Asymptotics.ParetoShapeGlobal
end
