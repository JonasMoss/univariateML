module

public import Asymptotics.Families.FrechetBoundLimit
public import Asymptotics.Families.FrechetBoundSelection

set_option linter.style.header false

/-!
# Global Fréchet laws with free shape and threshold

In coordinate order shape, threshold, scale, the constraint normal is
the first coordinate vector. A coordinate restriction uses the principal
information submatrix before projection.

## Deviations

The fitted domain is shape at least one, scale positive. This is the
free-shape, free-threshold convention. The laws are pointwise and
allow exceptional samples of probability tending to zero.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}
  {p : EuclideanSpace ℝ (Fin 3)}

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin d)

/-- Attainment, uniqueness and the joint law for every coordinate mask
retaining the shape on this fitted domain. -/
theorem held_bound_law (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3) (j : Fin d) (hj : e j = 0) :
    let t := Held.freeTruth e p
    let f := Held.chart (Held.includeCoordinates e) p t
    let D := f ⁻¹' vectorDomain
    let fit := ExtendedMaximizes s (fun x z ↦ VLogE x (f z)) D
    (∃ m, fit m) ∧
    Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ D ∧ IsMaxOn
      (fun x ↦ ∑ i ∈ Finset.range n, VLogE (s.obs i w) (f x)) D a}) atTop (𝓝 0) ∧
    ∀ m, fit m → OneBoundLimit P m.estimate t (EuclideanSpace.single j 1)
      ((information (p 0) (p 2)).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w j = 1}) atTop (𝓝 (1 / 2)) := by
  intro t f D fit
  have ha := Held.includeCoordinates_isometry e
  refine ⟨slice_fit_exists hp s _ ha t, slice_unique hp s _ ha t, ?_⟩
  have hv : (Held.includeCoordinates e).adjoint (EuclideanSpace.single 0 1) =
      EuclideanSpace.single j (1 : ℝ) := by
    ext i
    rw [Held.includeCoordinates_adjoint_apply, ← hj]
    simp [e.injective.eq_iff]
  have hn : (Held.includeCoordinates e).adjoint (EuclideanSpace.single 0 1) ≠ 0 := by
    rw [hv]
    intro he
    simpa using congrArg (fun u : U ↦ u j) he
  intro m hm
  have hl := slice_bound_limit hp h1 s _ ha t hn m hm
  rw [hv, Held.includeCoordinates_information] at hl
  have ht : t j = 1 := by change p (e j) = 1; rw [hj, h1]
  refine ⟨hl, ?_⟩
  simpa [EuclideanSpace.inner_single_left, PiLp.sub_apply, ht, sub_eq_zero] using hl.2.2.2

/-- All three free, in the original Fréchet coordinates. -/
theorem all_bound_law (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) :
    (∃ m, ExtendedMaximizes s VLogE vectorDomain m) ∧
    Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ vectorDomain ∧ IsMaxOn
      (fun x ↦ ∑ i ∈ Finset.range n, VLogE (s.obs i w) x) vectorDomain a}) atTop (𝓝 0) ∧
    ∀ m, ExtendedMaximizes s VLogE vectorDomain m →
      OneBoundLimit P m.estimate p (EuclideanSpace.single 0 1) (information (p 0) (p 2)) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w 0 = 1}) atTop (𝓝 (1 / 2)) := by
  let e := Function.Embedding.refl (Fin 3)
  have hc : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) = id := by
    funext z
    ext i
    exact Held.chart_free e p z i
  have h := held_bound_law hp h1 s e 0 rfl
  simp only [hc, id_eq, preimage_id] at h
  exact h

/-- Fixing shape at one removes the constraint in the free coordinates. -/
theorem held_unit_shape_limit (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3) (he : (0 : Fin 3) ∉ range e)
    (m : EstimatorSequence Ω U)
    (hm : ExtendedMaximizes s
      (fun x z ↦ VLogE x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧ Efficient P m.estimate
      (Held.freeTruth e p) ((information (p 0) (p 2)).submatrix e e) := by
  have hv : (Held.includeCoordinates e).adjoint (EuclideanSpace.single 0 1) = 0 := by
    ext i
    rw [Held.includeCoordinates_adjoint_apply]
    have hi : e i ≠ 0 := fun h ↦ he ⟨i, h⟩
    simp [hi]
  have h := slice_fixed_unit_shape hp h1 s _ (Held.includeCoordinates_isometry e)
    (Held.freeTruth e p) hv m hm
  rwa [Held.includeCoordinates_information] at h

end Asymptotics.Frechet

end
