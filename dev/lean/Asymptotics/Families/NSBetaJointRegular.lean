module

public import Asymptotics.Families.GenBetaJointRegularGlobal

set_option linter.style.header false

/-!
# Regular joint laws at either nonstandard beta endpoint

Use a single width chart for the two orientations. Reflecting about the
held endpoint exchanges the roles of the two shapes and changes the sign
of the derivative of the reported endpoint.

## Deviations

The moving edge shape is held above two and the opposite endpoint is
fixed. The power is one. The result concerns the global log likelihood
with attainment on events of probability tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.NSBetaJointRegular

open GenBetaPowerLocal GenBetaMoving GenBetaJointRegular

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V}

theorem held_power (hpow : p 0 = 1) (t : ℝ) (e : Fin k ↪ Fin 4) (hheld : (1 : Fin 4) ∉ range e)
    (z : EuclideanSpace ℝ (Fin k)) : (chart t p e z).2 0 = 1 :=
  (Held.chart_held e (report t p) z hheld).trans hpow

theorem physical_regular (hp : p ∈ positiveDomain) (hreg : 2 < p 2) (hpow : p 0 = 1)
    (h t : ℝ) (reflect : Bool) (e : Fin k ↪ Fin 4)
    (hheld : (1 : Fin 4) ∉ range e) (he : (3 : Fin 4) ∉ range e)
    (s : IIDSample P ((betaMeasure (p 1) (p 2)).map
      (fun x ↦ if reflect then h - exp (-t) * x else h + exp (-t) * x))) :
    let φ := chart t p e
    let L := extendedTotal s (GenBetaJoint.nsPhysicalLog h t reflect φ)
    let D := GenBetaJoint.region φ
    let u := Held.freeTruth e (report t p)
    (∃ m, ExactMaximum P L D m) ∧
    ∀ m, ExactMaximum P L D m →
      Efficient P (fun n ↦ NSBetaOneEdge.reportedMap h reflect e ∘ m.estimate n)
        (NSBetaOneEdge.reportedMap h reflect e u)
        (Reparam.targetInformation (NSBetaOneEdge.reportedJacobian reflect e u)
          ((jointInformation p).submatrix e e)) := by
  intro φ L D u
  obtain ⟨v, hv⟩ := GenBetaJoint.lift_nsPhysical hp hpow h t reflect φ (held_power hpow t e hheld) s
  obtain ⟨⟨m, hm⟩, hlim⟩ := global_limit hp hreg t e he v
  refine ⟨⟨m, (hv m).mpr hm⟩, ?_⟩
  intro a ha
  exact Reparam.efficient_map (NSBetaOneEdge.reportedMap_deriv h reflect e _)
    (NSBetaOneEdge.reportedMap_continuous h reflect e).measurable
    (NSBetaOneEdge.reportedJacobian_isUnit reflect e _) (hlim a ((hv a).mp ha))

end Asymptotics.NSBetaJointRegular
end
