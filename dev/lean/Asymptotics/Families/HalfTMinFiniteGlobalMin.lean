module

public import Asymptotics.Families.HalfTMinFinite
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Localization of the finite half-t endpoint

The joint score experiment already yields tightness on the inverse sample
size scale even under Cauchy tails.

## Deviations

The statistic here is the observed minimum.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.HalfTMin
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ ν : ℝ}

theorem finite_min_near (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun n ↦ P {ω | δ < |sampleMin s n ω - μ|}) atTop (𝓝 0) := by
  have : 0 < ν := by linarith
  let := isProbabilityMeasure_expMeasure (show 0 < htDensity μ σ ν μ by
    unfold htDensity
    positivity)
  have ht := boundedInProbability_of_limit
    ((finite_nuisance_joint hσ hν s).continuous_comp continuous_fst)
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le zero_le, ?_⟩
  intro η hη
  obtain ⟨R, _, hR⟩ := ht η hη
  filter_upwards [hR, tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (R / δ))]
    with n hn h
  apply lt_of_le_of_lt _ hn
  apply measure_mono
  intro ω hω
  change R < ‖(n : ℝ) * (sampleMin s n ω - μ)‖
  rw [norm_mul, Real.norm_of_nonneg (Nat.cast_nonneg _), norm_eq_abs]
  exact ((div_lt_iff₀ hδ).mp h).trans_le
    (mul_le_mul_of_nonneg_left (le_of_lt hω) (Nat.cast_nonneg _))

#print axioms finite_min_near
end Asymptotics.HalfTMin
