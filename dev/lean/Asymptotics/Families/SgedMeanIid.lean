module

public import Asymptotics.Families.SgedMeanSelection
public import Asymptotics.Families.SgedMeanRuleRace
public import Asymptotics.Families.SgedAffineLaw
public import Asymptotics.Basic.CompactSelection
public import Asymptotics.Basic.BinaryDecision
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Global SGED law at uniform truth with mean held and free skew

The joint report includes the left width fraction, even when both
limiting temperatures vanish. It also includes the two first arrivals,
the best centered uniform score, the gain over that score and the
indicator of an exactly uniform fit.

## Deviations

The mean is held at the true midpoint. We maximize over the closed
shape range from one to infinity, including both half families.
The zero limit of the exact uniform indicator does not imply a positive
limiting temperature. Exact half-family probabilities are separate.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedMean
open BhattRace
open SgedFree (Trial couple row)
open BhattCoupling (R Z)
open GedTransfer (data)
open GedAffine (sample standard)
open SgedAffine (standardized unit)
open Threshold (uniformLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L B : ℝ}

theorem joint_unit (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (1/2) (data s n ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ full (data s n ω) (e.estimate n ω))
      atTop target (fun _ ↦ P) law := by
  obtain ⟨W,hW⟩ := couple s e
  refine hW.joint_limit (fun _ ↦ full) _ full_meas full_perm target_meas ?_
  have hp : MeasurePreserving Prod.fst R law := measurePreserving_fst
  have ht := tight s hp W (race_success hW hf)
  have hY (n : ℕ) : Measurable (fun z : Z ↦ full (row z.1 n) (W n z)) :=
    (full_meas n).comp (((obs_measurable (1/2) (1/2) n).comp measurable_fst).prodMk (hW.meas n))
  apply CompactSelection.in_measure (z := W) (S := univ) (window := id)
    (D := fun n z ↦ fits z.1 n (W n z)) hY (target_meas.comp hp.measurable)
  · intro η hη
    obtain ⟨K,hk,he⟩ := ht η hη
    exact ⟨K,hk,subset_univ _,he⟩
  filter_upwards [hp.quasiMeasurePreserving.ae identified] with z hz
  intro K hk _ U hU
  filter_upwards [selection hz.1 hz.2 hk hU] with n hn hK hf
  exact hn _ hK hf

/-- Report relative to the true endpoints. The observed-data optimization
uses only the fixed midpoint, independently of this change of coordinates. -/
noncomputable def scaled (L B : ℝ) {n : ℕ} (y : Fin n → ℝ) (x : Trial) :=
  full (standard L B ∘ y) (unit L B n x)

/-- In physical units the displacement and moment errors are multiplied
by n divided by the true interval length. The first score is relative
to truth and the second difference uses the best centered uniform. -/
theorem scaled_eq {n : ℕ} {x : Trial} {y : Fin n → ℝ}
    (hB : 0 < B) (hn : 0 < n) (hx : x ∈ SgedData.box n) :
    scaled L B y x =
      let a := SgedAffine.ends n x
      let q := SgedAffine.fit n x
      let g := SgedData.ll y x + n * Real.log B
      let k := hardReport (standard L B ∘ y)
      ((((n * (L - a.1) / B, n * (a.2 - (L + B)) / B), SgedFree.temps x), x.2, g,
          (n * (q.1.1 - (L + B/2)) / B, n * (q.1.2 - B / Real.sqrt 12) / B),
          adjusted n (unit L B n x)), k, g - k.2, if x.2.2 = 0 then (1 : ℝ) else 0) := by
  have h := SgedAffine.report_eq (L := L) (y := y) hB hn hx
  simp only [SgedAffine.report,SgedData.summary,Prod.mk.injEq] at h
  simp only [scaled,full,summary,h.2.2.1,h.2.2.2]
  rw [h.1.1]
  rfl

/-- Every measurable global choice has the same law in the limit.
Optimization failure is allowed with probability tending to zero. -/
theorem joint (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (L + B/2) (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ scaled L B (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω))
      atTop target (fun _ ↦ P) law := by
  apply joint_unit (sample hB s) (standardized L B e)
  apply hf.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  change _ = P {ω | ¬ win (1/2) (standard L B ∘ fun i : Fin n ↦ s.obs i.val ω)
    (unit L B n (e.estimate n ω))}
  simp_rw [affine_iff hB hn]

/-- A measurable sequence of closed global maximizers exists and realizes
the joint limit. The finite-sample maximizer may be nonunique. -/
theorem closed (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B))) :
    ∃ e : EstimatorSequence Ω Trial,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win (L + B/2) (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)) ∧
      TendstoInDistribution (fun n ω ↦ scaled L B (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω))
        atTop target (fun _ ↦ P) law := by
  let _ : NullSingletonClass (uniformLaw L (L + B)) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  obtain ⟨e,he⟩ := exists_global_ae_of_diffuse (L + B/2) s
  refine ⟨e,he,joint hB s e (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

/-- The probability of choosing a uniform fit tends to zero. -/
theorem uniform_probability (hB : 0 < B) (s : IIDSample P (uniformLaw L (L + B)))
    (e : EstimatorSequence Ω Trial)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (L + B/2) (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).2.2 = 0}) atTop (𝓝 0) := by
  have hc := (joint hB s e hf).continuous_comp continuous_snd.snd.snd
  have h := BinaryDecision.indicator_tendsto (fun n ω ↦ (e.estimate n ω).2.2 = 0)
    (fun _ : Path ↦ False) (P := P) (μ := law) hc
  simpa using h

end Asymptotics.SgedMean
