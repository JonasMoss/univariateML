module

public import Asymptotics.Families.EdgeLineLaw
public import Asymptotics.Families.EdgeLineCells
public import Asymptotics.Families.EdgeContactProbability

set_option linter.style.header false

/-! # Edge and shape decisions under a single moment constraint

The edge marginal is the same as with shape held. At the lower bound,
each of the two width decisions divides equally between the two shape
decisions, and all four cells have positive limiting mass.

## Deviations

These are pointwise probabilities in the inclusive chart.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {s : IIDSample P ν} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {J : Matrix (Fin 2) (Fin 2) ℝ} {S : ℝ → ℝ → JointParam → Prop} {q : JointParam}

theorem LineFitLaw.decisions (law : LineFitLaw s L N φ v c m S q J) (h : Family L c v) :
    ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
      (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
        ∀ j ∈ winners (L v) (clock w), j = a w) ∧
      (0 < spacingLaw {w | edgeWidth (a w) = 0} ∧ spacingLaw {w | edgeWidth (a w) = 0} < 1) ∧
      ∀ D A r, LineFit s L N φ v c m S D A r → EdgeMarginal s c D A a ∧
        (v = m → ∀ i j : Bool, Tendsto (fun n ↦ P {ω | (A n ω = 0 ↔ i = true) ∧
          (jointTrial v n (r n ω) 1 = m ↔ j = true)}) atTop
          (𝓝 (spacingLaw {w | edgeWidth (a w) = 0 ↔ i = true} * (1 / 2)))) := by
  obtain ⟨_, hJ, hq, a, ha, hw, hu⟩ := law
  refine ⟨a, ha, hw, h.contact_probability ha (hw.mono fun _ hi ↦ hi.1), ?_⟩
  intro D A r fit
  have ht := (hu D A r fit).1
  refine ⟨line_edge ha ht, ?_⟩
  rintro rfl
  exact line_cells hJ hq ht

end Asymptotics.ThinEdge
