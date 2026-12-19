module

public import Asymptotics.Families.GenBetaRidgeHeight

set_option linter.style.header false

/-! # Gumbel likelihood gain on the generalized beta ridge

On standardized iid exponential data, the maximized total log likelihood
gain over the fitted exponential, centered at log(log n times the local
frequency divided by π), has a standard Gumbel limit. The event requires
attainment and bounds the gain of every maximizer.

## Deviations

The endpoint is fixed and all three shapes are free. The CDF uses outer
probabilities, avoiding the need to choose a measurable winner.
The joint law with the position, sign and bulk score remains separate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def GainBelow (z : Fin n → ℝ) (x : ℝ) :=
  (∃ a l q, Winner z a l q) ∧
  ∀ a l q, Winner z a l q → gain z a l q - baseline z - centering n ≤ x

theorem gain_gumbel (s : IIDSample P (expMeasure 1)) (x : ℝ) :
    Tendsto (fun n ↦ P.real {w | GainBelow (fun j : Fin n ↦ s.obs j w) x})
      atTop (𝓝 (exp (-exp (-x)))) := by
  obtain ⟨err, he, -, hs⟩ := selection s
  have ht := he.const_mul 4
  rw [mul_zero] at ht
  refine hp_sandwich
    (A := fun y n ↦ {w | peak (fun j : Fin n ↦ s.obs j w) - centering n ≤ y})
    (x := x) (F := fun y ↦ exp (-exp (-y))) (by fun_prop) (peak_gumbel s) ?_ ?_
  · intro y hy
    filter_upwards [hs 1 one_pos, highProbability_atTop P
      (ht.eventually (gt_mem_nhds (sub_pos.mpr hy)))] with i hi he'
    rintro ⟨⟨a, l, q, hw⟩, hb⟩
    linarith only [he', hb a l q hw, (abs_le.mp (hi.2 a l q hw).height_error).1]
  · intro y hy
    filter_upwards [hs 1 one_pos, highProbability_atTop P
      (ht.eventually (gt_mem_nhds (sub_pos.mpr hy)))] with i hi he'
    intro hp
    refine ⟨hi.1, fun a l q hw ↦ ?_⟩
    linarith only [he', hp, (abs_le.mp (hi.2 a l q hw).height_error).2]

#print axioms peak_gumbel
#print axioms gain_gumbel

end
end Asymptotics.GenBetaRidge
end
