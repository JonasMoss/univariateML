module

public import Asymptotics.Families.FKMLContactGapTrialSupport
public import Asymptotics.Families.FKMLCriticalPeak
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scale trials with a critical endpoint opposite a contact

Issue #142. The two gaps add to the support width after converting to
the same units. The critical endpoint window gives room for every trial.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLWindows
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)

local notation "c" => (1/2 : ℝ)

def criticalTrial (t R : ℝ) (n : ℕ) (u : ℝ) :=
  anchoredScore c (cdfGap 1 c (max 0 ((gap 1 c u - R/(n:ℝ))/(1+t/criticalRate n))))

theorem critical_complement {u : ℝ} (_hu : u ∈ Ico (0:ℝ) 1) :
    gap 1 c u + 2*gap c 1 (1-u) = 3 := by
  norm_num [gap,opposite]
  ring

theorem critical_trial_scale (t : ℝ) :
    Tendsto (fun n ↦ 1+t/criticalRate n) atTop (𝓝 1) := by
  simpa using ((tendsto_const_nhds (x:=t)).div_atTop criticalRate_atTop).const_add 1

theorem critical_gap_image {x : ℝ} (hx : x ∈ Ico (0:ℝ) 3) :
    ∃ v ∈ Ico (0:ℝ) 1, gap 1 c v = x := by
  have hc : Continuous (gap 1 c) := by
    unfold gap opposite
    norm_num
    fun_prop (disch := norm_num)
  have he : gap 1 c 1 = 3 := by norm_num [gap,opposite,Real.zero_rpow]
  obtain ⟨v,hv,h⟩ := intermediate_value_Icc (zero_le_one' ℝ) hc.continuousOn
    (show x ∈ Icc (gap 1 c 0) (gap 1 c 1) by rw [he,contact_gap_zero]; exact ⟨hx.1,hx.2.le⟩)
  exact ⟨v,⟨hv.1,hv.2.lt_of_ne (fun h' ↦ hx.2.ne (by rwa [h',he,eq_comm] at h))⟩,h⟩

theorem critical_trial_support (t : ℝ) {R : ℝ} (hR : 0 ≤ R) :
    ∀ᶠ i in highProbability P, ∀ j < i.1, ∃ v ∈ Ico (0:ℝ) 1, gap 1 c v =
      max 0 ((gap 1 c (s.obs j i.2) - R/(i.1:ℝ))/(1+t/criticalRate i.1)) := by
  let K := 2*|t|+1
  have hK : 0 < K := by unfold K; positivity
  have hw := FKMLCritical.window (rightGaps s 1 c)
    (show (1:ℝ) ∈ Icc (-1:ℝ) 1 by constructor <;> norm_num) hK one_pos
  filter_upwards [hw,highProbability_of_ae (Q:=fun i ↦ ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1)
    (.of_forall fun _ ↦ sample_interior s),
    highProbability_atTop P ((critical_trial_scale t).eventually (lt_mem_nhds one_pos)),
    highProbability_atTop P (criticalRate_atTop.eventually (eventually_gt_atTop 0))]
    with i hi hu hs ha j hj
  have hp := (hi (-K) (by rw [abs_neg,abs_of_pos hK])).1 j hj
  change 0 < criticalRate i.1 * gap c 1 (1-inside (s.obs j i.2)) + -K at hp
  rw [inside,ite_eq_left (hu j)] at hp
  have hg := critical_complement (show s.obs j i.2 ∈ Ico (0:ℝ) 1 from
    ⟨(hu j).1.le,(hu j).2⟩)
  apply critical_gap_image
  refine ⟨le_max_left _ _,max_lt (by norm_num) ((div_lt_iff₀ hs).mpr ?_)⟩
  have hh : -2*gap c 1 (1-s.obs j i.2) < 3*t/criticalRate i.1 := by
    apply (lt_div_iff₀ ha).mpr
    unfold K at hp
    linarith [neg_le_abs t,abs_nonneg t]
  rw [mul_div_assoc] at hh
  linarith [show 0 ≤ R/(i.1:ℝ) by positivity]

end Asymptotics.FKMLContact
