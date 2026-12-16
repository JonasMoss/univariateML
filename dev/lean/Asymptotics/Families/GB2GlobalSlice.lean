module

public import Asymptotics.Families.GB2GlobalSlicePhysical
public import Asymptotics.Families.GB2Regular
public import Asymptotics.Confine.Slice

set_option linter.style.header false

/-!
# Global GB2 and fixed-minimum Feller–Pareto fits on every coordinate slice

The full four-dimensional GB2 exterior gap holds simultaneously for all
competitors, so it restricts to every slice through truth. Applying the
compact likelihood theorem on that slice gives the inverse of the free
information block. The log-excess transformation leaves the free coefficients
unchanged, including their order.

## Deviations

The parameters are finite and strictly positive. The Feller–Pareto minimum
is held at truth. Attainment and exact maximization hold on events of
probability tending to one. Approximate maximizers may lose a total log
likelihood tending to zero in probability. These limit laws do not require
finite-sample uniqueness.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GB2.GlobalSlice

open Held

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Parameter}

local notation "F" => EuclideanSpace ℝ (Fin k)

/-- The slice is fitted over its entire positive domain. -/
theorem global_limit (hp : p ∈ domain) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p)) :
    (∃ m, MaximizesInProbability s (criterion p e) (region p e) m) ∧
    ∀ m, FiniteNear.NearMaximizes s (criterion p e) (region p e) m →
      Consistent P m.estimate (freeTruth e p) ∧
        Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨hex, K, hK, hKD, ht, hnear⟩ :=
    FiniteSlice.restrict s isOpen_domain hp joint_continuity (embed_isometry p e)
      (embed_truth p e) (confines hp s)
  refine ⟨hex, ?_⟩
  intro m hm
  obtain ⟨hc, he, _⟩ := CompactSlice.compact_slice_limit hp s e hK hKD ht m (hnear m hm)
  exact ⟨hc, he⟩

/-- Physical likelihood on the original sample, with a fixed threshold and
an arbitrary block of free GB2 coordinates. -/
theorem fellerPareto_limit (hp : p ∈ domain) (e : Fin k ↪ Fin 4) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2))) :
    (∃ m, MaximizesInProbability s (physicalLog t p e) (region p e) m) ∧
    ∀ m, FiniteNear.NearMaximizes s (physicalLog t p e) (region p e) m →
      Consistent P m.estimate (freeTruth e p) ∧
        Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨v, hv⟩ := lift_physical p e t s
  obtain ⟨⟨m, hm⟩, h⟩ := global_limit hp e v
  exact ⟨⟨m, (physical_exact_iff hv m).mpr hm⟩, fun a ha ↦ h a (physical_near hv a ha)⟩

/-- GB2 is the same physical law with threshold zero. -/
theorem gb2_limit (hp : p ∈ domain) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2))) :
    (∃ m, MaximizesInProbability s (physicalLog 0 p e) (region p e) m) ∧
    ∀ m, FiniteNear.NearMaximizes s (physicalLog 0 p e) (region p e) m →
      Consistent P m.estimate (freeTruth e p) ∧
        Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) :=
  fellerPareto_limit hp e 0 s

/-- Every measurable exact selection has the efficient law. -/
theorem exact_limit (hp : p ∈ domain) (e : Fin k ↪ Fin 4) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability s (physicalLog t p e) (region p e) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) :=
  (fellerPareto_limit hp e t s).2 m (LocalRoot.near_of_exact s m hm)

end Asymptotics.GB2.GlobalSlice
end
