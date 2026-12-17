module

public import Asymptotics.Families.GedTransferSummary
public import Asymptotics.Families.GedPhysicalAttainment
public import Asymptotics.Basic.BinaryDecision

set_option linter.style.header false

/-! # Joint global GED and fixed-skew SGED law at uniform truth

Any measurable closed optimizer with probability of success tending to
one has the same joint limit. Sorting the observations allows the
estimator to depend on the original order even when ties occur.

## Deviations

Observations are iid uniform on the unit interval. The fitted shape
is at least one, with infinite shape encoded as zero reciprocal shape.
The skew fraction is a fixed number strictly between zero and one.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GedTransfer
open BhattRace BhattExperiment GedMovingGain
open GedPhysical (Param win)
open GedMovingSelection (summary outcome)
open BhattCoupling (Z R)
open Threshold (uniformLaw)

variable {r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem coupled_limit (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    {s : IIDSample P (uniformLaw 0 1)} {e : EstimatorSequence Ω Param} {W : ℕ → Z → Param}
    (hW : Coupled s e W)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win r held (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure R (fun n z ↦ report r held n (row z.1 n) (W n z)) atTop
      (fun z ↦ target held hr z.1) := by
  have hf' := hW.win_prob held hr hf
  have hs := coupled_summary held hr hW hf'
  have hm (n : ℕ) : Measurable (fun z : Z ↦ report r held n (row z.1 n) (W n z)) :=
    (report_measurable r held n).comp
      (((obs_measurable (1/2) (1/2) n).comp measurable_fst).prodMk (hW.meas n))
  apply (exists_seq_tendstoInMeasure_atTop_iff (fun n ↦ (hm n).aestronglyMeasurable)).mpr
  intro N hN
  obtain ⟨M, hM, hc⟩ := (hs.comp hN.tendsto_atTop).exists_seq_tendsto_ae
  obtain ⟨L, hL, hfit⟩ := MovingCoupling.eventual_subsequence
    (P := R) (D := fun j z ↦ win r held (row z.1 (N (M j))) (W (N (M j)) z))
    (hf'.comp (hN.comp hM).tendsto_atTop)
  refine ⟨M ∘ L, hM.comp hL, ?_⟩
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  filter_upwards [hc,hfit,hfst.quasiMeasurePreserving.ae good_ae] with z hcz hfitz hw
  let u := N ∘ M ∘ L
  have hu : Tendsto u atTop atTop := (hN.comp (hM.comp hL)).tendsto_atTop
  have hout := (hcz.comp hL.tendsto_atTop).prodMk_nhds (hardValue_limit held hw hu)
  apply (readout_continuous.continuousAt.tendsto.comp hout).congr'
  filter_upwards [hfitz,hu.eventually (GedMovingSelection.hard_eq held hw),
    hu.eventually (eventually_gt_atTop (anchor held z.1.1 true)),
    hu.eventually (eventually_gt_atTop (anchor held z.1.1 false))] with j hj hb hl hr'
  have hh : ∀ b, anchor held z.1.1 b < u j := by rintro (_ | _) <;> assumption
  obtain ⟨hp,_,he⟩ := recover hw hh hj
  have eq := report_eq r held z.1 (Nat.zero_lt_of_lt hl) hb hp
  rw [he] at eq
  exact eq.symm

/-- The mean and SD errors, reciprocal shape, both log gains, and the
exact uniform indicator converge jointly on the original sample space. -/
theorem joint (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω Param)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win r held (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ report r held n (data s n ω) (e.estimate n ω))
      atTop (target held hr) (fun _ ↦ P) law := by
  obtain ⟨W,hW⟩ := couple s e
  have h := (coupled_limit held hr hW hf).tendstoInDistribution fun n ↦
    ((report_measurable r held n).comp (((obs_measurable (1/2) (1/2) n).comp
      measurable_fst).prodMk (hW.meas n))).aemeasurable
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  have he : R.map (fun z ↦ target held hr z.1) = law.map (target held hr) := by
    rw [← hfst.map_eq, Measure.map_map (target_measurable held hr) measurable_fst]
    rfl
  refine ⟨fun n ↦ (report_measurable r held n).comp_aemeasurable
    ((aemeasurable_data s n).prodMk (e.measurable_estimate n).aemeasurable),
    (target_measurable held hr).aemeasurable, ?_⟩
  have ht := h.tendsto
  have hp := (Measure.isProbabilityMeasure_map_iff h.aemeasurable_limit).mpr inferInstance
  have hq := (Measure.isProbabilityMeasure_map_iff
    (μ := law) (target_measurable held hr).aemeasurable).mpr inferInstance
  rw [show (⟨_, hp⟩ : ProbabilityMeasure Report) = ⟨_, hq⟩
        from Subtype.ext he] at ht
  exact ht.congr fun n ↦ Subtype.ext
    (hW.map_eq (f := report r held n) (report_measurable r held n) (report_perm r held))

theorem selection (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1)
    (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω Param)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win r held (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).2 = 0}) atTop
      (𝓝 (law {w | GedWinner.winner (fraction r) held (fraction_pos hr) w = 0})) :=
  BinaryDecision.indicator_tendsto (fun n ω ↦ (e.estimate n ω).2 = 0)
    (fun w ↦ GedWinner.winner (fraction r) held (fraction_pos hr) w = 0)
    ((joint held hr s e hf).continuous_comp continuous_snd.snd)

/-- Physical closed maximizers exist and satisfy the joint law for every
fixed skew fraction and either choice of mean constraint. -/
theorem closed (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (s : IIDSample P (uniformLaw 0 1)) :
    ∃ e : EstimatorSequence Ω Param,
      Tendsto (fun n ↦ P {ω | ¬ win r held (data s n ω) (e.estimate n ω)}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦ report r held n (data s n ω) (e.estimate n ω))
        atTop (target held hr) (fun _ ↦ P) law ∧
      Tendsto (fun n ↦ P {ω | (e.estimate n ω).2 = 0}) atTop
        (𝓝 (law {w | GedWinner.winner (fraction r) held (fraction_pos hr) w = 0})) := by
  obtain ⟨e,he⟩ := GedPhysical.exists_global s held hr
  exact ⟨e,he,joint held hr s e he,selection held hr s e he⟩

end Asymptotics.GedTransfer
