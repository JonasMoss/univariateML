module

public import Asymptotics.Families.FKMLProfileSelection
public import Asymptotics.Families.FKMLJointLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global shape restrictions in the local endpoint chart

The coordinate change preserves both shape coordinates. Global
maximization under a shape restriction therefore gives local maximization
under the same restriction once the estimator enters the chart.

## Deviations
The truth must satisfy the shape restriction. Closedness is unnecessary
for the transfer because maximization with high probability is assumed.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r : ℝ} {C : Set (ℝ × ℝ)} {Q : ℕ → Ω → Chart}

def Restricted (s : IIDSample P unitLaw) (t r : ℝ) (C : Set (ℝ × ℝ)) (Q : ℕ → Ω → Chart) :
    Prop :=
  ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ domain ∩ {q | q.2 ∈ C} ∧
    IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2)
      (domain ∩ {q | q.2 ∈ C}) (Q i.1 i.2)

variable [IsProbabilityMeasure P]

theorem chart_limit (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : (t, r) ∈ C) (h : Restricted s t r C Q) :
    Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [← toChart_true ht0 hr0]
  exact (continuousAt_toChart ht0 hr0).tendsto.comp
    (highProbability_tendsto (consistent s ht hr hc h))

theorem local_max (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : (t, r) ∈ C) (h : Restricted s t r C Q) :
    ∃ S, RegularChart t r S ∧ ∀ᶠ i in highProbability P,
      toChart t r (Q i.1 i.2) ∈ S ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (likelihood s t r i.1 i.2) (S ∩ {q | q.2 ∈ C}) (toChart t r (Q i.1 i.2)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  obtain ⟨R,hR,hreg⟩ := regular_neighborhood ht hr
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp
    (inter_mem (localSet_mem ht hr) (Metric.ball_mem_nhds _ hR))
  refine ⟨_,hreg _ Metric.isOpen_ball (Metric.mem_ball_self ha)
    (hsub.trans inter_subset_right),?_⟩
  filter_upwards [h,(chart_limit s ht hr hc h).eventually (Metric.ball_mem_nhds _ ha)]
    with i hi hq
  refine ⟨⟨hq,hi.1.2⟩,isMaxOn_iff.mpr fun z hz ↦ ?_⟩
  have hm := (hsub hq).1
  have hn := (hsub hz.1).1
  rw [← likelihood_fromChart s hn,← likelihood_fromChart s hm,
    fromChart_toChart ht0 hr0 (show 0 < (Q i.1 i.2).2.1 from hm.1.1)
      (show 0 < (Q i.1 i.2).2.2 from hm.2.1.1)]
  exact hi.2 (show fromChart t r z ∈ domain ∩ {q | q.2 ∈ C} from ⟨fromChart_mem hn,hz.2⟩)

theorem competitive (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : (t, r) ∈ C) (h : Restricted s t r C Q) :
    ∀ᶠ i in highProbability P, likelihood s t r i.1 i.2 (truth t r) ≤
      likelihood s t r i.1 i.2 (toChart t r (Q i.1 i.2)) := by
  obtain ⟨S,hS,hmax⟩ := local_max s ht hr hc h
  filter_upwards [hmax] with i hi
  exact hi.2 (show truth t r ∈ S ∩ {q | q.2 ∈ C} from ⟨hS.mem,hc⟩)

end Asymptotics.FKMLProfile
