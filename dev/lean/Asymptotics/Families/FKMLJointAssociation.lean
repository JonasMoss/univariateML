module

public import Asymptotics.Families.FKMLJointInformation
public import Asymptotics.Families.FKMLFractionalPair
public import Asymptotics.Edge.FractionalLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Product representation for truncated endpoint records

Keep the Poisson processes themselves in the limiting probability space so
that the window size can increase along a common realization.

## Deviations
The input law is the product of the marginal pushforward laws.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Edge.Window Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem associate {A B C D E : Type*} [MeasurableSpace A] [MeasurableSpace B]
    [MetricSpace C] [MetricSpace D] [MetricSpace E]
    [MeasurableSpace C] [MeasurableSpace D] [MeasurableSpace E]
    [BorelSpace C] [BorelSpace D] [BorelSpace E]
    [SecondCountableTopology C] [SecondCountableTopology D] [SecondCountableTopology E]
    {X : ℕ → Ω → (C × D) × E} {μ : Measure A} {ν : Measure B} {ρ : Measure E}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν] [IsProbabilityMeasure ρ]
    {f : A → C} {g : B → D} (hf : Measurable f) (hg : Measurable g)
    [IsProbabilityMeasure (μ.map f)] [IsProbabilityMeasure (ν.map g)]
    (h : TendstoInDistribution X atTop id (fun _ ↦ P)
      (((μ.map f).prod (ν.map g)).prod ρ)) :
    TendstoInDistribution (fun n w ↦ ((X n w).1.1,(X n w).1.2,(X n w).2)) atTop
      (fun z : A × B × E ↦ (f z.1,g z.2.1,z.2.2)) (fun _ ↦ P) (μ.prod (ν.prod ρ)) := by
  let a := (MeasurableEquiv.prodAssoc : (C × D) × E ≃ᵐ C × D × E)
  have ha : Continuous a := show Continuous (fun z : (C × D) × E ↦ (z.1.1,z.1.2,z.2)) by fun_prop
  have hl := h.continuous_comp ha
  have he : (((μ.map f).prod (ν.map g)).prod ρ).map (a ∘ id) =
      (μ.prod (ν.prod ρ)).map (fun z ↦ (f z.1,g z.2.1,z.2.2)) := by
    rw [Function.comp_id, show a = MeasurableEquiv.prodAssoc from rfl, Measure.prodAssoc_prod]
    have h₁ := Measure.map_prod_map ν ρ hg measurable_id
    rw [Measure.map_id] at h₁
    rw [h₁, Measure.map_prod_map μ _ hf (hg.prodMap measurable_id)]
    rfl
  refine ⟨hl.forall_aemeasurable, by fun_prop, ?_⟩
  have e : (⟨(((μ.map f).prod (ν.map g)).prod ρ).map (a ∘ id),
      (Measure.isProbabilityMeasure_map_iff hl.aemeasurable_limit).mpr inferInstance⟩ :
        ProbabilityMeasure (C × D × E)) =
      ⟨(μ.prod (ν.prod ρ)).map (fun z ↦ (f z.1,g z.2.1,z.2.2)),
        (Measure.isProbabilityMeasure_map_iff (by fun_prop)).mpr inferInstance⟩ := Subtype.ext he
  rw [← e]
  exact hl.tendsto

end Asymptotics.FKMLJoint
