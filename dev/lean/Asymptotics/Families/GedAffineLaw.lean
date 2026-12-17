module

public import Asymptotics.Families.GedAffineReport
public import Asymptotics.Families.GedTransferLaw

set_option linter.style.header false

/-! # Fixed-skew GED and SGED at arbitrary uniform truth

Measure location and scale errors in units of the true interval length.
The gain over the fitted uniform, gain over truth, scaled reciprocal shape
and exact uniform indicator require no change of units.

## Deviations

The shape ranges from one to infinity. The skew fraction is fixed in
the open unit interval, with one half giving GED. A held mean equals
the midpoint of the true interval.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GedAffine
open Threshold GedPhysical BhattRace GedMovingGain

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L B r : ℝ}

noncomputable def standardized (L B : ℝ) (e : EstimatorSequence Ω Param) :
    EstimatorSequence Ω Param :=
  ⟨fun n ω => unit L B (e.estimate n ω), fun n =>
    (show Measurable (unit L B) by unfold unit standard; fun_prop).comp (e.measurable_estimate n)⟩

/-- The law applies to every measurable choice of closed global optimizer,
allowing failure on sets of vanishing probability. -/
theorem joint (hB : 0 < B) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (s : IIDSample P (uniformLaw L (L + B))) (e : EstimatorSequence Ω Param)
    (hf : Tendsto (fun n => P {ω | ¬ globalFit r held (L + B / 2)
      (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω => report L B r held (data s n ω) (e.estimate n ω))
      atTop (GedTransfer.target held hr) (fun _ => P) law ∧
    Tendsto (fun n => P {ω | (e.estimate n ω).2 = 0}) atTop
      (𝓝 (law {w | GedWinner.winner (fraction r) held (fraction_pos hr) w = 0})) := by
  have H : Tendsto (fun n => P {ω | ¬ win r held (GedTransfer.data (sample hB s) n ω)
      ((standardized L B e).estimate n ω)}) atTop (𝓝 0) := by
    change Tendsto (fun n => P {ω | ¬ win r held (standard L B ∘ data s n ω)
      (unit L B (e.estimate n ω))}) atTop (𝓝 0)
    simp_rw [win_iff hB hr]
    exact hf
  exact ⟨GedTransfer.joint held hr (sample hB s) (standardized L B e) H,
    GedTransfer.selection held hr (sample hB s) (standardized L B e) H⟩

/-- A global measurable choice exists almost surely at every sample
size from two onward. -/
theorem closed (hB : 0 < B) (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (s : IIDSample P (uniformLaw L (L + B))) :
    ∃ e : EstimatorSequence Ω Param,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, globalFit r held (L + B / 2) (data s n ω) (e.estimate n ω)) ∧
      TendstoInDistribution (fun n ω => report L B r held (data s n ω) (e.estimate n ω))
        atTop (GedTransfer.target held hr) (fun _ => P) law ∧
      Tendsto (fun n => P {ω | (e.estimate n ω).2 = 0}) atTop
        (𝓝 (law {w | GedWinner.winner (fraction r) held (fraction_pos hr) w = 0})) := by
  obtain ⟨e,he⟩ := exists_ae s held hr
  refine ⟨e,he,joint hB held hr s e (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

end Asymptotics.GedAffine
