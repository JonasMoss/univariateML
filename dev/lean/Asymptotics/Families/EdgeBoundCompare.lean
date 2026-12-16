module

public import Asymptotics.Families.EdgeBoundFamilies
public import Asymptotics.Families.EdgeBoundCells
public import Asymptotics.Families.EdgeInteriorCompare
import all Asymptotics.Families.EdgeInteriorCompare

set_option linter.style.header false

/-! # Comparing held and estimated shape at the lower bound

The same Poisson edge law holds whether shape is known or estimated
at its lower bound. Each width decision splits equally between the two
shape decisions in the limit.

## Deviations

The comparison concerns probabilities in the inclusive chart. The
limit at the shape bound is pointwise and need not apply when the true
shape approaches that bound along a sequence.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {s : IIDSample P ν} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c I : ℝ}
  {J : Matrix (Fin 2) (Fin 2) ℝ}

theorem BoundFitLaw.same_edge (hf : BoundFitLaw s L N φ v c J)
    (hh : FitLaw s (L v) (φ v) c I) :
    ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
      (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) ∧
      (∀ D A r, HeldFit s (L v) (φ v) c D A r → EdgeMarginal s c D A a) ∧
      ∀ D A r, FreeFit s L N φ v c v D A r → EdgeMarginal s c D A a ∧
        ∀ i j : Bool, Tendsto (fun n ↦ P {ω | (A n ω = 0 ↔ i = true) ∧
          (jointTrial v n (r n ω) 1 = v ↔ j = true)}) atTop
          (𝓝 (spacingLaw {w | edgeWidth (a w) = 0 ↔ i = true} * (1 / 2))) := by
  obtain ⟨_, hhalf, a, ha, hw, hu⟩ := hf
  refine ⟨a, ha, hw.mono (fun _ h ↦ h.1), hh.edge_of_choice hw, ?_⟩
  intro D A r fit
  have ht := (hu D A r fit).1
  refine ⟨?_, bound_cells hhalf ht⟩
  have he := ht.continuous_comp
    (continuous_fst.fst.fst.prodMk (continuous_fst.fst.snd.fst.prodMk
      (continuous_fst.fst.snd.snd.snd.prodMk continuous_fst.snd.fst)))
  exact edge_marginal (drop_noise (Q := multivariateGaussian 0 J) ha he)

end Asymptotics.ThinEdge
