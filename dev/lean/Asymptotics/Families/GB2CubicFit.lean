module

public import Asymptotics.Families.GB2CubicUnique
public import Asymptotics.Families.RateupWindowArgmax
public import Asymptotics.Basic.CompactWinner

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
open LeftGB2DoubleParetoDrift
noncomputable section

def best : Paths → Window := RateupWindowArgmax.compact_selector_exists.choose

theorem best_measurable : Measurable best :=
  RateupWindowArgmax.compact_selector_exists.choose_spec.1

theorem best_max (f : Paths) : IsMaxOn f univ (best f) :=
  RateupWindowArgmax.compact_selector_exists.choose_spec.2 f

def outcome (T : ℝ) (f : Paths) (s : Window) := (width T s,f s)

theorem outcome_continuous (T : ℝ) : Continuous (fun p : Paths × Window ↦ outcome T p.1 p.2) :=
  ((width_continuous T).comp continuous_snd).prodMk continuous_eval

def solution (A B T : ℝ) (f : Paths) :=
  outcome T (f + driftPath A B T) (best (f + driftPath A B T))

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
          (solution A B T) (fun _ ↦ P) (Q : Measure Paths) := by
  refine ⟨fun n ↦ best_measurable.comp_aemeasurable (hL.forall_aemeasurable n), ?_⟩
  intro a ha hmax
  have hdiag := hL.continuous_comp (g := fun f ↦ (f,f)) (continuous_id.prodMk continuous_id)
  apply compact_winner_report (outcome_continuous T) hdiag
  · exact fun n ↦ (outcome_continuous T).measurable.comp_aemeasurable
      ((hL.forall_aemeasurable n).prodMk (ha n))
  · exact (outcome_continuous T).measurable.comp_aemeasurable
      (hL.aemeasurable_limit.prodMk (best_measurable.comp_aemeasurable hL.aemeasurable_limit))
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    exact fun ω h hwin ↦ h ⟨a n ω,hwin,rfl⟩
  · filter_upwards [hm.unique hA hB hT (driftPath A B T)] with f hf t ht
    rw [hf _ _ ht (best_max _)]
    rfl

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
