module

public import Asymptotics.Families.FKMLContactPin
public import Asymptotics.Families.FKMLContactGap
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact location maximization at a single contact

Issue #142. With both shapes and scale held, the density strictly decreases
away from the left contact. The maximizing shift equals the minimum gap.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact


variable {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {Q : ℕ → Ω → Chart}

include hr in
theorem location_exact {n : ℕ} (hn : 0 < n) (w : Ω) {q : Chart}
    (hq : q ∈ holds r locationOnly) (hm : IsMaxOn (logTotal s r n w) (holds r locationOnly) q) :
    q.1.1 - 1 = sampleMin (leftGaps s 1 r) n w := by
  have he := pin_location s ⟨hr.1,hr.2.le⟩ hn rfl hq hm (hq.2.2.2.1 rfl)
    ((hq.2.2.2.2 rfl).trans_lt hr.2)
  rwa [hq.2.2.1 rfl] at he

variable [IsProbabilityMeasure P]

include hr in
theorem location_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r locationOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*((Q n w).1.1-1))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hl := gap_limit s ⟨hr.1,hr.2.le⟩
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n:ℝ)*((Q n w).1.1-1)) P :=
    aemeasurable_const.mul ((hm n).fst.fst.sub aemeasurable_const)
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [h] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 3] with n hn
  simp only [location_exact hr s (by omega : 0 < n) w (hw n hn).1 (hw n hn).2,sub_self]

include hr in
theorem right_location_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r locationOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*(1-(Q n w).1.1))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine (location_limit hr (orientedRight s) (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [FKMLTransition.reflected,FKMLTransition.reflectChart]
  ring

variable {f : Free}

include hr in
/-- With a free location and a held contact shape, any global fit eventually
places its endpoint at the extreme observation, even with two nuisance parameters. -/
theorem pin_ae (hl : f.loc = true) (ha : f.fast = false) (h : GlobalFit s r f Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).1.1 - (Q n w).1.2 =
      sampleMin (leftGaps s 1 r) n w := by
  have hr' := show r ∈ Icc (-1:ℝ) 1 from ⟨hr.1,hr.2.le⟩
  filter_upwards [h,fit_tendsto s hr' h] with w hw hc
  have hu : Tendsto (fun n ↦ (Q n w).2.2) atTop (𝓝 r) := hc.snd_nhds.snd_nhds
  filter_upwards [eventually_ge_atTop 3,hu.eventually (gt_mem_nhds hr.2)] with n hn hb
  exact pin_location s hr' (by omega) hl (hw n hn).1 (hw n hn).2 ((hw n hn).1.2.2.2.1 ha) hb

include hr in
theorem pinned_limit (hl : f.loc = true) (ha : f.fast = false)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r f Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*((Q n w).1.1-(Q n w).1.2))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s ⟨hr.1,hr.2.le⟩
  have hx (n : ℕ) : AEMeasurable (fun w ↦ (n:ℝ)*((Q n w).1.1-(Q n w).1.2)) P :=
    aemeasurable_const.mul ((hm n).fst.fst.sub (hm n).fst.snd)
  refine limit_of_sub_tendstoInMeasure hg hx ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((hx n).sub (hg.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [pin_ae hr s hl ha h] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw] with n hn
  simp only [hn,sub_self]

include hr in
theorem right_pinned_limit (hl : f.loc = true) (ha : f.fast = false)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r f Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*(2-((Q n w).1.1+(Q n w).1.2)))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine (pinned_limit hr (orientedRight s) hl ha (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [FKMLTransition.reflected,FKMLTransition.reflectChart,sub_add_eq_sub_sub]

end Asymptotics.FKMLContact
