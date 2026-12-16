module

public import Asymptotics.Families.EdgeInteriorFamilies
public import Asymptotics.Families.EdgeFitCompare

set_option linter.style.header false

/-! # Estimating an interior shape preserves the limiting edge law

The joint marginal of join, width, exact hard decision and first
depth is the same with shape held or estimated. The probability of
exact contact converges to the probability of the hard Poisson winner.

## Deviations

This compares limiting distributions. It makes no assertion of
samplewise agreement or uniformity in the true shape.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Set Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {s : IIDSample P ν} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m I : ℝ}
  {J : Matrix (Fin 2) (Fin 2) ℝ}

theorem FreeFitLaw.same_edge (hf : FreeFitLaw s L N φ v c m J)
    (hh : FitLaw s (L v) (φ v) c I) :
    ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
      (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) ∧
      (∀ D A r, FreeFit s L N φ v c m D A r → EdgeMarginal s c D A a) ∧
      ∀ D A r, HeldFit s (L v) (φ v) c D A r → EdgeMarginal s c D A a := by
  obtain ⟨_, a, ha, hw, hu⟩ := hf
  refine ⟨a, ha, hw.mono (fun _ h ↦ h.1), ?_, hh.edge_of_choice hw⟩
  intro D A r fit
  have ht := (hu D A r fit).1.continuous_comp
      (continuous_fst.fst.prodMk (continuous_fst.snd.fst.prodMk
        (continuous_fst.snd.snd.snd.prodMk continuous_snd.fst)))
  exact EdgeMarginal.of_limit (EdgeMarginal.drop_noise (Q := multivariateGaussian 0 J) ha ht)

end Asymptotics.ThinEdge
