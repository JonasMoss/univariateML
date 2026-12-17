module

public import Asymptotics.Families.HalfTMinFiniteGlobalSelect
public import Asymptotics.Families.HalfTMinFiniteConfine

set_option linter.style.header false

/-! # Global half-t optimizers at finite truth

A single confinement result for all competitive trials gives existence
and consistency for both free scale and known scale, even at the
Cauchy bound. The benchmark is the true parameter on either slice.

## Deviations

Attainment is proved with probability tending to one. There is no
uniqueness claim or assumption about the choice among tied optima.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.HalfTMin
open Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ ν : ℝ}

/-- Both masks admit a global optimizer with high probability. -/
theorem finite_attainment (hold : Bool) (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ p, finiteWins hold σ n (fun i ↦ s.obs i ω) p})
      atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (finite_confine hσ hν s one_pos) (fun _ ↦ bot_le)
  intro n
  apply measure_mono_ae
  filter_upwards [finite_benchmark hold hν s] with ω hω
  exact fun h hgood ↦ h (finite_attain_in_ball (hω n) zero_le_one hgood)

/-- An exact measurable choice with arbitrary fallback on a negligible set. -/
theorem finite_exists (hold : Bool) (hσ : 0 < σ) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    ∃ m : EstimatorSequence Ω V, finiteChoice hold σ s m := by
  obtain ⟨m, hm⟩ := finite_selection hold σ s
  refine ⟨m, tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (finite_attainment hold hσ hν s) (fun _ ↦ bot_le) ?_⟩
  intro n
  apply measure_mono_ae
  filter_upwards [hm n] with ω hω
  exact fun h h' ↦ h (hω h')

theorem finite_consistent (hσ : 0 < σ) (hν : 1 ≤ ν) {hold : Bool}
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω V)
    (hm : finiteChoice hold σ s m) (r : ℝ) (hr : 0 < r) :
    Tendsto (fun n ↦ P {ω | ¬ (finiteWins hold σ n (fun j ↦ s.obs j ω) (m.estimate n ω) ∧
      ‖m.estimate n ω - finitePoint μ σ ν‖ ≤ r)}) atTop (𝓝 0) := by
  unfold finiteChoice at hm
  have ht := hm.add (finite_confine hσ hν s hr)
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht (fun _ ↦ bot_le)
  intro n
  refine (measure_mono_ae ?_).trans (measure_union_le _ _)
  filter_upwards [finite_benchmark hold hν s] with ω hω
  intro h
  by_contra hnot
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at hnot
  obtain ⟨hw, hc⟩ := hnot
  have he := hc _ hw.1.1 (hw.2 (hω n))
  rw [dist_eq_norm] at he
  exact h ⟨hw, he.le⟩

#print axioms finite_exists
#print axioms finite_consistent
end Asymptotics.HalfTMin
