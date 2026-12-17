module

public import Asymptotics.Families.SgedDataRace
public import Asymptotics.Families.SgedDataRule
public import Asymptotics.Families.SgedTight
public import Asymptotics.Families.SgedScalarLaw
public import Asymptotics.Families.SgedBranches
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Joint iid law for all-free SGED at uniform truth

The likelihood on observed data can be maximized measurably on the
closure. Every measurable fit that maximizes with probability tending
to one has the same limit. The two zero indicators record exact contacts.

## Deviations

The sampling interval here is [0,1]. The closed shape range is from one
through infinity. On the uniform face only the endpoints are identified.
There is no finite-sample uniqueness assumption.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedData
open BhattRace SgedFree
open GedTransfer (data)
open BhattCoupling (R Z)
open Threshold (uniformLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Both displacements, both temperatures, both hard indicators, the
optimized log likelihood and the mean and SD errors converge jointly. -/
theorem joint (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ summary (data s n ω) (e.estimate n ω)) atTop
      (fun w ↦ target w (SgedScalar.winner w)) (fun _ ↦ P) law := by
  obtain ⟨W,hW⟩ := couple s e
  refine hW.joint_limit (fun _ ↦ summary) _ summary_meas summary_perm
    SgedScalar.target_measurable ?_
  have hp : MeasurePreserving Prod.fst R law := measurePreserving_fst
  have ht := tight s hp W (race_success hW win_meas hf)
  have hY (n : ℕ) : Measurable (fun z : Z ↦ summary (row z.1 n) (W n z)) :=
    (summary_meas n).comp (((obs_measurable (1/2) (1/2) n).comp measurable_fst).prodMk (hW.meas n))
  simp only [summary_eq] at hY ⊢
  exact in_measure hp W SgedScalar.winner SgedScalar.identified hY SgedScalar.target_measurable ht

/-- Explicit existence with the same law, including the exact face flags. -/
theorem closed (s : IIDSample P (uniformLaw 0 1)) :
    ∃ e : EstimatorSequence Ω Trial, (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win (data s n ω) (e.estimate n ω)) ∧
      TendstoInDistribution (fun n ω ↦ summary (data s n ω) (e.estimate n ω)) atTop
        (fun w ↦ target w (SgedScalar.winner w)) (fun _ ↦ P) law := by
  let _ : NullSingletonClass (uniformLaw 0 1) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  obtain ⟨e,he⟩ := exists_global_ae_of_diffuse s
  refine ⟨e,he,joint s e (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

theorem selection (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (data s n ω) (e.estimate n ω)}) atTop (𝓝 0))
    (l r : Bool) :
    Tendsto (fun n ↦ P {ω | face l r (temps (e.estimate n ω))}) atTop
      (𝓝 (law {w | face l r (SgedScalar.winner w true,SgedScalar.winner w false)})) :=
  branch_probability (data s) e.estimate SgedScalar.winner (joint s e hf) l r

end Asymptotics.SgedData
