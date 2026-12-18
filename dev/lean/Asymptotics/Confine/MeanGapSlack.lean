module

public import Asymptotics.Confine.Basic

set_option linter.style.header false

/-!
# Exact maximizers meet the mean-gap fit condition

An exact maximizer over a domain that contains the truth has a nonpositive
mean gap to the truth, so it meets every nonnegative slack. This is the fit
hypothesis of `consistent_of_positive_excludes` for exact maximizers.
-/

public section

open Filter Topology MeasureTheory

namespace Asymptotics

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace Θ]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

theorem MaximizesInProbability.meanGap_le_slack {sample : IIDSample P ν} {L : X → Θ → ℝ}
    {domain : Set Θ} {m : EstimatorSequence Ω Θ}
    (hm : MaximizesInProbability sample L domain m) {truth : Θ} (ht : truth ∈ domain)
    {slack : ℕ → Ω → ℝ} (hs : ∀ n ω, 0 ≤ slack n ω) :
    Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample L truth n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,le_trans ?_ (hs n ω)⟩
  unfold meanGap empiricalMean
  change (n:ℝ)⁻¹ * sampleLogLikelihood sample L n ω truth -
    (n:ℝ)⁻¹ * sampleLogLikelihood sample L n ω (m.estimate n ω) ≤ 0
  exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hfit.2 ht) (inv_nonneg.mpr n.cast_nonneg))

end Asymptotics

end
