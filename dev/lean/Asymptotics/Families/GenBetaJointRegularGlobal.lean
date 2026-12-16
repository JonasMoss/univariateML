module

public import Asymptotics.Families.GenBetaJointRegular
public import Asymptotics.Families.GenBetaJointPhysical
public import Asymptotics.Families.GenBetaJointGlobal
public import Asymptotics.Families.GenBetaJointUnique

set_option linter.style.header false

/-!
# Regular global laws for a generalized beta endpoint and nuisance fits

The comparison on the full held-shape domain supplies a compact
restriction for every coordinate slice. Returning to physical scale
transforms the joint information, including all cross entries.

## Deviations

The moving edge shape is held above one for uniqueness and above two
for the regular limit. The endpoint coordinate is negative log scale.
A global fit needs to maximize on events of probability tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.GenBetaJointRegular

open GenBetaPowerLocal GenBetaMoving

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V}

local notation "F" => EuclideanSpace ℝ (Fin k)

theorem criterion_eq (t : ℝ) (p : V) (e : Fin k ↪ Fin 4) :
    criterion t p e = GenBetaJoint.criterion (chart t p e) :=
  funext fun y ↦ funext fun z ↦ criterion_chart t p e y z

theorem exterior (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (he : (3 : Fin 4) ∉ range e) (s : IIDSample P (law p)) :
    ∀ K ∈ 𝓝 (Held.freeTruth e (report t p)), ∃ δ > 0,
      ExteriorGap P (extendedTotal s (criterion t p e)) (region t p e) K δ := by
  rw [criterion_eq]
  exact GenBetaJoint.exterior hp hq (chart_truth t p e) (held_shape t p e he)
    (left_inverse t p e) (recover_continuous t e) s

theorem global_near_limit (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (he : (3 : Fin 4) ∉ range e) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n ω, 0 ≤ slack n ω) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion t p e)) (region t p e) m slack) :
    Efficient P m.estimate (Held.freeTruth e (report t p))
      ((jointInformation p).submatrix e e) :=
  regular_near_limit hp hreg t e s (exterior hp (one_lt_two.trans hreg) t e he s)
    m slack hs0 hs hm

/-- Localization and strict concavity give uniqueness at every fixed
superunit edge shape, including those with infinite endpoint information. -/
theorem global_unique (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (he : (3 : Fin 4) ∉ range e) (s : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ region t p e ∧
      IsMaxOn (extendedTotal s (criterion t p e) n ω) (region t p e) q}) atTop (𝓝 0) := by
  have hg := exterior hp hq t e he s
  rw [criterion_eq] at hg ⊢
  exact GenBetaJointUnique.global_unique hp hq (chart_continuous t p e) (chart_truth t p e)
    (held_shape t p e he) (left_inverse t p e).injective (GenBetaJointUnique.regular_segment t p e)
    s hg (GenBetaJoint.exists_global_fit hp hq (chart_truth t p e) (held_shape t p e he)
      (left_inverse t p e) (recover_continuous t e) (chart_continuous t p e) s)

theorem global_limit (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (he : (3 : Fin 4) ∉ range e) (s : IIDSample P (law p)) :
    let φ := chart t p e
    let L := extendedTotal s (GenBetaJoint.criterion φ)
    let D := GenBetaJoint.region φ
    (∃ m, ExactMaximum P L D m) ∧
    ∀ m, ExactMaximum P L D m → Efficient P m.estimate (Held.freeTruth e (report t p))
      ((jointInformation p).submatrix e e) := by
  intro φ L D
  have hq := one_lt_two.trans hreg
  refine ⟨GenBetaJoint.exists_global_fit hp hq (chart_truth t p e) (held_shape t p e he)
    (left_inverse t p e) (recover_continuous t e) (chart_continuous t p e) s, ?_⟩
  intro m hm
  apply regular_limit hp hreg t e s (exterior hp hq t e he s) m
  rw [criterion_eq]
  exact hm

/-- The physical sample has the law of a powered beta variable times
the true scale. The likelihood is the unrestricted dossier likelihood
in the free coordinates. -/
theorem physical_regular (hp : p ∈ positiveDomain) (hreg : 2 < p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (he : (3 : Fin 4) ∉ range e)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p)) :
    let φ := chart t p e
    let L := extendedTotal s (GenBetaJoint.physicalLog t φ)
    let D := GenBetaJoint.region φ
    let u := Held.freeTruth e (report t p)
    (∃ m, ExactMaximum P L D m) ∧
    ∀ m, ExactMaximum P L D m →
      Efficient P (fun n ↦ reportedMap e ∘ m.estimate n) (reportedMap e u)
        (Reparam.targetInformation (reportedJacobian e u)
          ((jointInformation p).submatrix e e)) := by
  intro φ L D u
  obtain ⟨v, hv⟩ := GenBetaJoint.lift_physical t p φ s
  obtain ⟨⟨m, hm⟩, hlim⟩ := global_limit hp hreg t e he v
  refine ⟨⟨m, (hv m).mpr hm⟩, ?_⟩
  intro a ha
  exact Reparam.efficient_map (reportedMap_deriv e _) (reportedMap_continuous e).measurable
    (reportedJacobian_isUnit e _) (hlim a ((hv a).mp ha))

end Asymptotics.GenBetaJointRegular
end
