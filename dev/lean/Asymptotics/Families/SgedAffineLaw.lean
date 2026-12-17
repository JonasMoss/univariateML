module

public import Asymptotics.Families.SgedAffineReport
public import Asymptotics.Families.SgedIid
public import Asymptotics.Families.SgedDataRule
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # All-free SGED at an arbitrary nondegenerate uniform law

The global fit uses only the observations. Standardizing the data
and transporting a chosen maximizer yields the reported law in the
original units, including the exact two hard-side decisions.

## Deviations

Shape ranges from one through infinity and all skew fractions in
the closed unit interval are allowed. A uniform has no identified
fraction. The report retains its two zero temperatures.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedAffine
open Threshold SgedData SgedFree
open GedAffine (sample standard)
open GedTransfer (data)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L B : ℝ}

noncomputable def standardized (L B : ℝ) (e : EstimatorSequence Ω Trial) :
    EstimatorSequence Ω Trial :=
  ⟨fun n ω ↦ unit L B n (e.estimate n ω), fun n ↦
    (show Measurable (unit L B n) by unfold unit; fun_prop).comp (e.measurable_estimate n)⟩

/-- Every measurable global choice has the same joint limit. Failed
optimization is allowed on events of probability tending to zero. -/
theorem joint (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ report L B (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω))
      atTop (fun w ↦ SgedFree.target w (SgedScalar.winner w)) (fun _ ↦ P) BhattRace.law := by
  apply SgedData.joint (sample hB s) (standardized L B e)
  apply hf.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  change _ = P {ω | ¬ win (standard L B ∘ fun i : Fin n ↦ s.obs i.val ω)
    (unit L B n (e.estimate n ω))}
  simp_rw [win_iff hB hn]

/-- A measurable sequence of global maximizers exists almost surely
at every sample size from two onward and attains the joint limit. -/
theorem closed (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B))) :
    ∃ e : EstimatorSequence Ω Trial,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)) ∧
      TendstoInDistribution (fun n ω ↦ report L B (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω))
        atTop (fun w ↦ SgedFree.target w (SgedScalar.winner w)) (fun _ ↦ P) BhattRace.law := by
  let _ : NullSingletonClass (uniformLaw L (L + B)) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  obtain ⟨e,he⟩ := exists_global_ae_of_diffuse s
  refine ⟨e,he,joint hB s e (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

/-- Each Boolean indicates a hard side. All four limiting probabilities
are independent of the location and length of the true interval. -/
theorem selection (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
      atTop (𝓝 0)) (l r : Bool) :
    Tendsto (fun n ↦ P {ω | face l r (temps (e.estimate n ω))}) atTop
      (𝓝 (BhattRace.law {w | face l r (SgedScalar.winner w true, SgedScalar.winner w false)})) :=
  branch_probability (data (sample hB s)) (standardized L B e).estimate
    SgedScalar.winner (joint hB s e hf) l r

end Asymptotics.SgedAffine
