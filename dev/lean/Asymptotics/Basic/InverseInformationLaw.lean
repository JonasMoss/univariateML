module

public import Asymptotics.Basic.ScoreCovariance

set_option linter.style.header false

/-! # Inverse-information transformation of a Gaussian score

The transformed score sequence has two descriptions of its weak limit.
Uniqueness identifies the pushforward of the Gaussian score law.

## Deviations

This formulation assumes score moments and a sample that realizes the
sampling law. Positive definiteness is included in the moments.
-/

public section

open MeasureTheory ProbabilityTheory

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

theorem ScoreMoments.inverse_information_law {f : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hs : ScoreMoments ν f J) (s : IIDSample P ν) :
    HasLaw (op J⁻¹ : E → E) (multivariateGaussian 0 J⁻¹) (multivariateGaussian 0 J) := by
  have ht := (hs.clt s).continuous_comp (op J⁻¹).continuous
  have he := tendsto_nhds_unique ht.tendsto (hs.inverse_information_clt s).tendsto
  have hm := congrArg (fun p : ProbabilityMeasure E ↦ (p : Measure E)) he
  change (multivariateGaussian 0 J).map (op J⁻¹) = (multivariateGaussian 0 J⁻¹).map id at hm
  rw [Measure.map_id] at hm
  exact ⟨(op J⁻¹).continuous.measurable.aemeasurable, hm⟩

end Asymptotics
