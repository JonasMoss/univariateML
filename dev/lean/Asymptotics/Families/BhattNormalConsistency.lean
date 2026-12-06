module

public import Asymptotics.Families.BhattLimit
public import Asymptotics.Held.Consistency

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.BhattNormalConsistency
open Bhatt
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Confinement at the singular normal member restricts to every held slice. -/
theorem held_consistent {k : ℕ} {p : V} (hp : p ∈ vectorDomain) (_ha : p 0=0)
    (s : IIDSample P (law (physical p))) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) := by
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A (Held.includeCoordinates_isometry e) p t
  have hft : f t = p := by simp [f,Held.chart]
  apply Held.consistent_of_excludes s hf (by rw [hft]; exact hp) (K:=vectorDomain) ?_ ?_ m hm
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    rw [hft]
    exact full_domain_excludes_vector hp s hε

end Asymptotics.BhattNormalConsistency
end
