module

public import Asymptotics.Families.GB2CubicUnique

set_option linter.style.header false

/-! # Joint law of the width and gain on a cube-root window

A measurable maximizer exists for every sample. All measurable choices
that maximize with probability tending to one have the same joint
limit for the rescaled reciprocal power and gain over the sharp fit.

## Deviations

The location and tail rates are fixed at truth. The search interval
is bounded in rescaled units. Global localization and estimating the
three nuisance coordinates are separate questions.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift LeftGB2DoubleParetoExperiment
noncomputable section

abbrev solution (A B T : ℝ) := CubicGaussian.solution T (information A B)

variable {A B T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Transfer the compact winner law to any likelihood path with the
same drifted Gaussian limit, including a profiled path. -/
theorem report_of_path_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    {Q : ProbabilityMeasure Paths} (hm : Marginals A B T Q) {L : ℕ → Ω → Paths}
    (hL : TendstoInDistribution L atTop (fun f : Paths ↦ f + driftPath A B T)
      (fun _ ↦ P) (Q : Measure Paths)) :
      (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ outcome T (L n ω) (a n ω)) atTop
          (solution A B T) (fun _ ↦ P) (Q : Measure Paths) :=
  CubicGaussian.report_of_path_limit (conditions hA hB hT) (information_pos hA hB) hT hm hL

theorem fit_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (sample : IIDSample P (law A B)) :
    let L := likelihood hA hB hT sample
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ outcome T (L n ω) (a n ω)) atTop
          (solution A B T) (fun _ ↦ P) (Q : Measure Paths) := by
  intro L
  obtain ⟨Q,hm,hL⟩ := likelihood_limit hA hB hT sample
  exact ⟨Q, hm, report_of_path_limit hA hB hT hm hL⟩

end
end Asymptotics.GB2Cubic
end
