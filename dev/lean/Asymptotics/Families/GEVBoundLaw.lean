module

public import Asymptotics.Families.GEVPositiveBound
public import Asymptotics.Families.FrechetBoundSelection
public import Asymptotics.Families.FrechetBoundLimit

set_option linter.style.header false

/-!
# Exact GEV fits at the upper shape bound

The fitted GEV domain allows all shapes between −1 and 1. At true
shape 1 a measurable global fit exists with probability tending to one.
Every such fitting sequence has a joint law for the reported coordinates
and the exact decision to fit shape 1.

## Deviations

These are fixed-truth results for exact maximization with vanishing
failure probability. The sample follows the Fréchet representation and
the GEV criterion uses reflected observations. A held coefficient must
equal its true value. No finite-sample uniqueness claim is needed.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Frechet

open Asymptotics.GEVRegular

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : EuclideanSpace ℝ (Fin 3)}

/-- Supply all Fréchet planes through the true parameter at shape one. -/
theorem boundary_slice_laws (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) : BoundarySliceLaws p s := by
  intro k A ha t hv m hm
  exact slice_bound_limit hp h1 s A ha t hv m hm

/-- The full GEV fit at shape one. The limiting displacement is the
Jacobian image of the Fréchet information projection. -/
theorem gev_all_bound_law (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) :
    (∃ m, ExtendedMaximizes s gevVectorLog gevVectorDomain m) ∧
      ∀ m, ExtendedMaximizes s gevVectorLog gevVectorDomain m →
        ReportedBoundLimit P m.estimate (gevReport p) (fun z ↦ 1 - z 2)
          (op (gevJacobian p)) (EuclideanSpace.single 0 1) (information (p 0) (p 2)) :=
  ⟨gev_fit_exists hp s, gev_all_bound_transfer hp h1 s (boundary_slice_laws hp h1 s)⟩

/-- Hold location or scale. A common basis represents the limit for
every measurable exact fit on the reported slice. -/
theorem gev_held_bound_law (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3) (j : Fin 2) (hj : e j = 2) :
    let g := Held.chart (Held.includeCoordinates e) (gevReport p) (Held.freeTruth e (gevReport p))
    let fit := ExtendedMaximizes s (fun x z ↦ gevVectorLog x (g z)) (g ⁻¹' gevVectorDomain)
    (∃ m, fit m) ∧
      ∃ A : U →L[ℝ] V, Isometry A ∧
        range A = range ((op (gevJacobian p)⁻¹).comp (Held.includeCoordinates e)) ∧
        ∀ m, fit m →
          ReportedBoundLimit P m.estimate (Held.freeTruth e (gevReport p)) (fun z ↦ 1 - z j)
            (op (sliceJacobian e (gevJacobian p) A)) (A.adjoint (EuclideanSpace.single 0 1))
            (Held.information A (information (p 0) (p 2))) := by
  refine ⟨gev_slice_fit_exists hp s _ (Held.includeCoordinates_isometry e) _, ?_⟩
  exact gev_held_bound_basis hp h1 s (boundary_slice_laws hp h1 s) e j hj

/-- Exact upper-bound frequency in the original fitted GEV shape coordinate. -/
theorem gev_all_shape_selection (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s gevVectorLog gevVectorDomain m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 1}) atTop (𝓝 (1 / 2)) := by
  have h := ((gev_all_bound_law hp h1 s).2 m hm).2.2
  simpa only [sub_eq_zero, eq_comm (a := (1 : ℝ))] using h

/-- The same frequency with location or scale held at truth. -/
theorem gev_held_shape_selection (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3) (j : Fin 2) (hj : e j = 2)
    (m : EstimatorSequence Ω U)
    (hm : ExtendedMaximizes s
      (fun x z ↦ gevVectorLog x (Held.chart (Held.includeCoordinates e)
        (gevReport p) (Held.freeTruth e (gevReport p)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p)
        (Held.freeTruth e (gevReport p)) ⁻¹' gevVectorDomain) m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω j = 1}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨A, ha, hr, h⟩ := (gev_held_bound_law hp h1 s e j hj).2
  simpa only [sub_eq_zero, eq_comm (a := (1 : ℝ))] using (h m hm).2.2

end Asymptotics.Frechet

end
