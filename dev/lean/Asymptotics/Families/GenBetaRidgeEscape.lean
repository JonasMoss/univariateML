module

public import Asymptotics.Families.GenBetaRidgeSelection
import all Asymptotics.Families.GenBetaRidgeWindow

set_option linter.style.header false

/-! # Escape of finite winners along the exponential ridge

All maximizing choices escape to infinite power and zero lower shape,
with product rate and upper shape converging to one. The log likelihood
improvement over the fitted exponential model diverges as well.

## Deviations

The observations are standardized to unit rate. Existence of a finite
winner with high probability is given separately by `selection`.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Simultaneous escape and consistency bounds for every finite maximizer. -/
theorem escape (s : IIDSample P (expMeasure 1)) (M : ℝ) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, let x := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ a l q : ℝ, Winner x a l q → M < a ∧ l / a < δ ∧ |l - 1| < δ ∧ |q - 1| < δ ∧
        M < gain x a l q - baseline x := by
  obtain ⟨err, _, _, he⟩ := accuracy
  have hzero : Tendsto (fun n ↦ radius n * small n) atTop (𝓝 0) := by
    simpa only [pow_one] using radius_power_zero (k := 1) (by decide)
  filter_upwards [separation s, highProbability_atTop P he,
    highProbability_atTop P (central_window info_pos),
    highProbability_atTop P (radius_atTop.eventually (eventually_gt_atTop (2 * M))),
    highProbability_atTop P (hzero.eventually (gt_mem_nhds (half_pos hd)))]
    with i hi ht hc hM hδ
  intro x a l q hw
  obtain ⟨hs, _⟩ := hi
  obtain ⟨_, hR, hr, hwindow⟩ := hc
  have h := ht x hs.control
  have hm := (hw.matches h hs).central
  have ha : Central i.1 a (small i.1) := by
    simpa only [exp_log hw.1] using hwindow (log a) hm
  obtain ⟨hl, hq, _⟩ := hw.rate_local h hs ha hr
  have hb := (hw.best h hs).above h hs
  rw [(coords_eq x h.ready.positive hw.1 hw.2.1 hw.2.2.1).2] at hb
  refine ⟨?_, ?_, by linarith, by linarith, by linarith⟩
  · have hlog : 10 * radius i.1 ≤ log a := hm.1
    linarith [log_le_sub_one_of_pos hw.1]
  · have hp := hw.1
    rw [← mul_one_div]
    refine lt_of_le_of_lt (mul_le_mul (show l ≤ 2 by linarith [(abs_le.mp hl).2]) ha.inv
      (by positivity) (by norm_num)) ?_
    linarith [le_mul_of_one_le_left ha.small.le hR]

end Asymptotics.GenBetaRidge
end
