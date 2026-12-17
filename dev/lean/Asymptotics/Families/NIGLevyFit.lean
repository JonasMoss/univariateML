module

public import Asymptotics.Families.NIGIGOrientation
public import Asymptotics.Families.NIGLevyNearly
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global finite fits for the two Lévy masks

The same likelihood tolerance applies when fitting all four parameters
and when fixing the location at its true value. Orientation and translation
preserve this comparison to every feasible trial.

## Deviations

The likelihood tolerance is 1/n on the total log likelihood. The
optimization is over ordinary finite coefficients and permits a
supremum on the boundary.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyFit
open NIGDistinctEscape NIGIGOrientation NIGContinuationIGLaw Face NIGSecondIGTrace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {ν : Measure ℝ} {h ε μ : ℝ}

def trials (held : Bool) (μ : ℝ) : Set Param :=
  {p | p ∈ feasible ∧ (held = true → p.2.2.2 = μ)}

def Near (held : Bool) (μ : ℝ) (s : IIDSample P ν) (m : EstimatorSequence Ω Param) :=
  ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ trials held μ ∧ ∀ q ∈ trials held μ,
    sampleLogLikelihood s nigLog i.1 i.2 q ≤
      sampleLogLikelihood s nigLog i.1 i.2 (m.estimate i.1 i.2) + (i.1:ℝ)⁻¹

variable (he : ε = 1 ∨ ε = -1)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h 0) ν) (s : IIDSample P ν)
  (held : Bool)

include he in
theorem orient_mem (p : Param) :
    orient ε μ p ∈ trials held 0 ↔ p ∈ trials held μ := by
  simp only [trials,mem_ofPred_eq,feasible_iff he]
  rcases he with rfl | rfl <;> simp [orient,sub_eq_zero,eq_comm]

include he hl in
theorem transport (m : EstimatorSequence Ω Param) (hm : Near held μ s m) :
    Near held 0 (sample hl s) (estimate ε μ m) := by
  filter_upwards [hm] with i hi
  refine ⟨(orient_mem he held _).mpr hi.1,?_⟩
  intro q hq
  simp only [estimate,likelihood_eq he]
  rw [← orient_restore he μ q,likelihood_eq he hl s]
  apply hi.2
  rwa [← orient_mem he,orient_restore he]

include hl in
theorem existence [IsProbabilityMeasure P] : ∃ m, Near held μ s m := by
  have hν : NullSingletonClass ν := by
    constructor
    intro x
    have hz : law h 0 {ε * (x - μ)} = 0 :=
      withDensity_absolutelyContinuous _ _ (measure_singleton _)
    rw [← hl.map_eq,Measure.map_apply_of_aemeasurable hl.aemeasurable
      (measurableSet_singleton _)] at hz
    exact measure_mono_null (singleton_subset_iff.mpr rfl) hz
  have hd : (trials held μ).Nonempty := ⟨(1,0,1,μ),by norm_num [trials,feasible]⟩
  obtain ⟨m,hm⟩ := NIGIGApprox.exists_ae hd (fun _ hp ↦ hp.1) s
  refine ⟨m,tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 4] with n hn
  exact (ae_iff.mp (hm.mono fun _ hω ↦ hω n hn)).symm

noncomputable def fittedBase (m : EstimatorSequence Ω Param) (n : ℕ) (ω : Ω) :
    NIGLevyProfile.Base :=
  let p := chart (m.estimate n ω)
  (p.1,p.2.2.1,p.2.2.2)

noncomputable def fittedRate (m : EstimatorSequence Ω Param) (n : ℕ) (ω : Ω) :=
  (chart (m.estimate n ω)).2.1

theorem base_meas (m : EstimatorSequence Ω Param) (n : ℕ) :
    Measurable (fittedBase m n) := by
  have := m.measurable_estimate n
  unfold fittedBase chart
  fun_prop

theorem rate_meas (m : EstimatorSequence Ω Param) (n : ℕ) :
    Measurable (fittedRate m n) := by
  have := m.measurable_estimate n
  unfold fittedRate chart
  fun_prop

end Asymptotics.NIGLevyFit
