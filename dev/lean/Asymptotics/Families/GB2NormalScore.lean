module

public import Asymptotics.Families.GB2NormalQuadratic
public import Asymptotics.Families.NormalFacePair
import all Asymptotics.Families.NormalFacePair
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Joint Gaussian projection for GB2 and Feller–Pareto at lognormal truth

The observations here are standardized logs of the positive excesses
above a fixed minimum. The optimizer, both gains and the four branch
indicators are functions of the same empirical score vector. A negative
convolution quartic score selects an interior fit, since the GB2 efficient
fourth score is minus fifteen times that coordinate.

## Deviations

The unconditional law concerns the maximizer of the score quadratic.
The transfer to likelihood reports needs approximation in probability,
including agreement of the exact branch decisions.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal

namespace Asymptotics.GB2NormalScore
open GB2NormalQuadratic EMGNormalMoments

inductive Component
  | interior
  | reflected
  | gamma
  | normal
  deriving DecidableEq

instance : Fintype Component :=
  ⟨{.interior, .reflected, .gamma, .normal}, by intro c; cases c <;> simp⟩

open Component

/-- Classify a chart point by its signed skew and height. -/
noncomputable def component (x h : ℝ) : Component :=
  if 0 < h then interior else if 0 < x then reflected else if x < 0 then gamma else normal

noncomputable def winner (z : V) := component (signed z) (height z)

theorem winner_eq (z : V) :
    winner z = if z 3 < 0 then interior else
      if 0 < z 2 then reflected else if z 2 < 0 then gamma else normal := by
  have hp : 0 < signed z ↔ 0 < z 2 := by unfold signed; constructor <;> intro h <;> linarith
  have hn : signed z < 0 ↔ z 2 < 0 := by unfold signed; constructor <;> intro h <;> linarith
  simp only [winner, component, height_pos_iff, hp, hn]

noncomputable def probability : Component → ℝ≥0∞
  | .interior => 1 / 2
  | .reflected | .gamma => 1 / 4
  | .normal => 0

theorem winner_probability (c : Component) :
    law {z | winner z = c} = probability c := by
  cases c with
  | interior =>
    refine (measure_congr ?_).trans (NormalFacePair.half 3 true)
    filter_upwards [NormalFaceFit.coordinate_ne_zero 3] with z hz
    simp only [winner_eq, mem_preimage, NormalFacePair.side, ↓reduceIte, mem_Iic]
    rcases lt_or_gt_of_ne hz with h | h
    · simp [h,h.le]
    · simp [h.not_gt,h.not_ge]
      split_ifs <;> simp
  | reflected =>
    refine (measure_congr ?_).trans (NormalFacePair.mass false false)
    filter_upwards [NormalFaceFit.coordinate_ne_zero 3] with z hz
    simp only [winner_eq, NormalFacePair.quadrant, mem_inter_iff,
      mem_preimage, NormalFacePair.side, Bool.false_eq_true, ↓reduceIte, mem_compl_iff, mem_Iic]
    split_ifs <;> simp_all <;> grind
  | gamma =>
    refine (measure_congr ?_).trans (NormalFacePair.mass true false)
    filter_upwards [NormalFaceFit.coordinate_ne_zero 2, NormalFaceFit.coordinate_ne_zero 3]
      with z hx hz
    simp only [winner_eq, NormalFacePair.quadrant, mem_inter_iff,
      mem_preimage, NormalFacePair.side, Bool.false_eq_true, ↓reduceIte, mem_compl_iff, mem_Iic]
    split_ifs <;> simp_all <;> grind
  | normal =>
    apply measure_mono_null (t := {z : V | z 2 = 0})
    · intro z
      simp only [mem_ofPred_eq, winner_eq]
      split_ifs <;> simp; linarith
    · simpa using ae_iff.mp (NormalFaceFit.coordinate_ne_zero 2)

abbrev Report := Chart × ℝ × ℝ × (Component → ℝ)

noncomputable def flags (c : Component) (j : Component) : ℝ :=
  if c = j then 1 else 0

/-- Chart coordinates, twice the gains over fitted lognormal and specified
truth, and an indicator for each component. -/
noncomputable def result (z : V) : Report :=
  (fit z, gain z, fullGain z, flags (winner z))

private theorem measurable_flags : Measurable (fun z : V => flags (winner z)) := by
  simp_rw [winner_eq]
  simp only [apply_ite flags]
  exact Measurable.ite (measurableSet_lt (by fun_prop) measurable_const) measurable_const
    (Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) measurable_const
      (Measurable.ite (measurableSet_lt (by fun_prop) measurable_const)
        measurable_const measurable_const))

private theorem continuousAt_flags {z : V} (hx : z 2 ≠ 0) (hz : z 3 ≠ 0) :
    ContinuousAt (fun v : V => flags (winner v)) z := by
  apply (continuous_const (y := flags (winner z))).continuousAt.congr
  have h (i : Fin 4) (hi : z i ≠ 0) :
      ∀ᶠ v : V in 𝓝 z, (v i < 0 ↔ z i < 0) ∧ (0 < v i ↔ 0 < z i) := by
    have hc : ContinuousAt (fun v : V => v i) z := by fun_prop
    rcases lt_or_gt_of_ne hi with hi | hi
    · filter_upwards [hc.eventually (gt_mem_nhds hi)] with v hv
      change v i < 0 at hv
      simp [hi,hv,hi.not_gt,hv.not_gt]
    · filter_upwards [hc.eventually (lt_mem_nhds hi)] with v hv
      change 0 < v i at hv
      simp [hi,hv,hi.not_gt,hv.not_gt]
  filter_upwards [h 2 hx, h 3 hz] with v h₂ h₃
  simp only [winner_eq, h₂.1, h₂.2, h₃.1]

private theorem continuous_values : Continuous (fun z => (fit z, gain z, fullGain z)) := by
  unfold fullGain gain fit signed height
  fun_prop

theorem measurable_result : Measurable result :=
  continuous_values.fst.measurable.prodMk (continuous_values.snd.fst.measurable.prodMk
    (continuous_values.snd.snd.measurable.prodMk measurable_flags))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

theorem joint (s : IIDSample P N) :
    TendstoInDistribution (fun n ω => result (normalizedScore s score n ω))
      atTop result (fun _ => P) law := by
  apply (EMGNormalMoments.joint s).comp_of_ae_continuousAt_eval measurable_result
  filter_upwards [NormalFaceFit.coordinate_ne_zero 2, NormalFaceFit.coordinate_ne_zero 3]
    with z hx hz
  exact continuous_values.fst.continuousAt.prodMk (continuous_values.snd.fst.continuousAt.prodMk
    (continuous_values.snd.snd.continuousAt.prodMk (continuousAt_flags hx hz)))

theorem transfer (s : IIDSample P N) (Y : ℕ → Ω → Report)
    (hm : ∀ n, AEMeasurable (Y n) P)
    (he : TendstoInMeasure P (fun n ω => Y n ω - result (normalizedScore s score n ω))
      atTop (fun _ => 0)) :
    TendstoInDistribution Y atTop result (fun _ => P) law :=
  limit_of_sub_tendstoInMeasure (joint s) hm he

/-- For a report with exact indicators, the limiting probabilities are
one half for the interior, one quarter for each log gamma orientation
and zero for the lognormal. -/
theorem branch_probability {Y : ℕ → Ω → Report} {C : ℕ → Ω → Component}
    (hy : TendstoInDistribution Y atTop result (fun _ => P) law)
    (hc : ∀ n ω, (Y n ω).2.2.2 = flags (C n ω)) (c : Component) :
    Tendsto (fun n => P {ω | C n ω = c}) atTop (𝓝 (probability c)) := by
  let f := fun r : Report => r.2.2.2 c
  have hf : Continuous f := by unfold f; fun_prop
  have hh := hy.continuous_comp hf
  have hflag (k : Component) : 1 / 2 < flags k c ↔ k = c := by
    unfold flags
    split <;> norm_num <;> assumption
  have hb : law.map (f ∘ result) (frontier (Ioi (1 / 2))) = 0 := by
    rw [← compl_Iic, frontier_compl]
    apply measure_mono_null (frontier_Iic_subset _)
    rw [Measure.map_apply (hf.measurable.comp measurable_result) (measurableSet_singleton _)]
    suffices (f ∘ result) ⁻¹' {1 / 2} = ∅ by rw [this, measure_empty]
    apply eq_empty_iff_forall_notMem.mpr
    intro z
    change flags (winner z) c ≠ 1 / 2
    unfold flags
    split <;> norm_num
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hh.tendsto hb
  change Tendsto (fun n => P.map (f ∘ Y n) (Ioi (1/2))) atTop
    (𝓝 (law.map (f ∘ result) (Ioi (1/2)))) at ht
  have hw : (f ∘ result) ⁻¹' Ioi (1 / 2) = {z | winner z = c} :=
    Set.ext fun z => hflag (winner z)
  rw [Measure.map_apply (hf.measurable.comp measurable_result) measurableSet_Ioi, hw,
    winner_probability] at ht
  refine ht.congr' (.of_forall fun n => ?_)
  rw [Measure.map_apply_of_aemeasurable (hh.forall_aemeasurable n) measurableSet_Ioi]
  congr 1
  ext ω
  change 1 / 2 < (Y n ω).2.2.2 c ↔ C n ω = c
  rw [hc, hflag]

theorem score_probability (s : IIDSample P N) (c : Component) :
    Tendsto (fun n => P {ω | winner (normalizedScore s score n ω) = c})
      atTop (𝓝 (probability c)) :=
  branch_probability (joint s) (fun _ _ => rfl) c

end Asymptotics.GB2NormalScore
