module

public import Asymptotics.Families.FKMLContactScaleTail
public import Asymptotics.Families.FKMLContactScaleCore
public import Asymptotics.Families.FKMLContactRegularScale
public import Asymptotics.Families.FKMLContactLocation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scale alone at one FKML contact, issue #142

The fitted scale saturates the support constraint with probability tending
to one. The interior score would have to vanish despite a negative drift.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1) {Q : ℕ → Ω → Chart}

include hr

theorem scale_pinned (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r scaleOnly Q) :
    ∀ᶠ i in highProbability P, 1 - (Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 r) i.1 i.2 := by
  obtain ⟨d,hd,_,hb⟩ := scale_tail s hr
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨hr.1,hr.2.le⟩ h))
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds r scaleOnly ∧
      IsMaxOn (logTotal s r i.1 i.2) (holds r scaleOnly) (Q i.1 i.2) ∧
      ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,hu⟩
  filter_upwards [hf,hb,scale_support s hr h,hc.eventually (scale_core hr hd)]
    with i hi hn hs he
  rcases scale_only_dichotomy s hr hi.1 (fun j _ ↦ hi.2.2.2 j) hi.2.1 hi.2.2.1 with hp|⟨v,hv,hz⟩
  · linarith
  apply False.elim (hz.not_lt (hn v ?_))
  intro j hj
  obtain ⟨hv',hx⟩ := hv j hj
  exact ⟨hi.2.2.2 j,hv',hs j hj _ hv' hx,fun hp ↦ he _ hp _ hv' hi.2.1.1 hx⟩

theorem scale_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r scaleOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*(1-(Q n w).1.2))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine limit_of_sub_tendstoInMeasure (gap_limit s ⟨hr.1,hr.2.le⟩)
    (fun n ↦ aemeasurable_const.mul (aemeasurable_const.sub (hm n).fst.snd)) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have he : ∀ᶠ i in highProbability P,
      ‖(i.1:ℝ)*(1-(Q i.1 i.2).1.2) - (i.1:ℝ)*sampleMin (leftGaps s 1 r) i.1 i.2‖ < ε := by
    filter_upwards [scale_pinned s hr hm h] with i hi
    rwa [hi,sub_self,norm_zero]
  simpa only [sub_zero,not_lt] using highProbability_iff.mp he

theorem right_scale_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r scaleOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*(1-(Q n w).1.2))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  exact scale_limit (Q:=FKMLTransition.reflected Q) (orientedRight s) hr (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)

end Asymptotics.FKMLContact
