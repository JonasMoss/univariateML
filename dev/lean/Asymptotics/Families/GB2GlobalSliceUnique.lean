module

public import Asymptotics.Families.GB2GlobalSlice
public import Asymptotics.Held.StrictConcavity

set_option linter.style.header false

/-!
# Global uniqueness on GB2 slices

The common exterior gap and compact exclusion localize every maximizer.
The negative expected Hessian gives strict concavity there, including
when some coordinates are held.

## Deviations

Uniqueness holds with probability tending to one for each fixed truth.
The physical threshold is fixed. Threshold zero gives ordinary GB2.
-/

public section

open Set Filter Topology MeasureTheory
namespace Asymptotics.GB2.GlobalSlice

open Held

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Parameter}

/-- The entire argmax set is a singleton with probability tending to one. -/
theorem global_unique (hp : p ∈ domain) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region p e ∧
      IsMaxOn (sampleLogLikelihood s (criterion p e) n ω) (region p e) q}) atTop (𝓝 0) := by
  let := law_isProbabilityMeasure hp
  exact (localLikelihood hp).global_unique_restrict (scoreMoments hp).posDef (mean_hessian hp) s
    (includeCoordinates e) (includeCoordinates_isometry e) (freeTruth e p) (D := domain)
    Subset.rfl (global_limit hp e s).1
    (LocalLikelihood.gap_of_compact s (confines hp s) (compact_excludes hp s))

/-- Selection is asymptotically unambiguous on the original scale. -/
theorem fellerPareto_unique (hp : p ∈ domain) (e : Fin k ↪ Fin 4) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region p e ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog t p e) n ω) (region p e) q}) atTop (𝓝 0) := by
  obtain ⟨v,hv⟩ := lift_physical p e t s
  apply (global_unique hp e v).congr'
  refine Eventually.of_forall fun n ↦ ?_
  apply measure_congr
  filter_upwards [hv] with ω hw
  simp only [IsMaxOn, IsMaxFilter, eventually_principal, hw, sub_le_sub_iff_right]

/-- Specialize to threshold zero for the GB2 law. -/
theorem gb2_unique (hp : p ∈ domain) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region p e ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog 0 p e) n ω) (region p e) q}) atTop (𝓝 0) :=
  fellerPareto_unique hp e 0 s

end Asymptotics.GB2.GlobalSlice
end
