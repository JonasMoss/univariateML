module

public import Asymptotics.Families.FKMLTransitionRight
import all Asymptotics.Families.FKMLTransitionCompetitive
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood ratios from the physical log totals, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)
    {Q : ℕ → Ω → Chart}

omit [IsProbabilityMeasure P] in
private theorem measurable_total {n : ℕ} {g : Ω → Chart} (hg : AEMeasurable g P)
    (hd : ∀ᵐ w ∂P, g w ∈ domain) :
    AEMeasurable (fun w ↦ logTotal s t n w (g w)) P := by
  classical
  let D := (univ : Set ℝ) ×ˢ domain
  have hD : MeasurableSet D := by
    apply MeasurableSet.prod MeasurableSet.univ
    exact (measurableSet_lt measurable_const measurable_fst.snd).inter
      ((measurable_snd.fst measurableSet_Icc).inter (measurable_snd.snd measurableSet_Icc))
  have hρ : Measurable (fun x : D ↦ density x.val.1 x.val.2) :=
    (upperSemicontinuousOn_univ_iff.mp (density_usc.comp (g := fun x : D ↦ x.val)
      (by fun_prop) (fun x _ ↦ x.property))).measurable
  have hL : Measurable (fun x : D ↦ logE x.val.1 x.val.2) := by
    unfold logE AffinityWindow.logL
    exact Measurable.ite (measurableSet_eq_fun hρ measurable_const) measurable_const
      hρ.log.coe_real_ereal
  have H := hL.dite (g := fun _ : ↥(Dᶜ) ↦ (0:EReal)) measurable_const hD
  unfold logTotal extendedTotal
  apply Finset.aemeasurable_fun_sum
  intro j _
  refine (H.comp_aemeasurable (((leftGaps s c t).law j).aemeasurable.prodMk hg)).congr ?_
  filter_upwards [hd] with w hw
  simp only [Function.comp_apply,dite_eq_left
    (show ((leftGaps s c t).obs j w,g w) ∈ D from ⟨mem_univ _,hw⟩)]

/-- Twice the fitted log likelihood minus twice the true log likelihood.
The fit is required only from sample size three onward. -/
def totalRatio (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (physicalCoords t n (Q n w),if 3 ≤ n then
    2*((logTotal s t n w (Q n w)).toReal - (logTotal s t n w (trueParam c t)).toReal) else 0)

include ht in
omit [IsProbabilityMeasure P] in
theorem total_measurable (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q)
    (n : ℕ) : AEMeasurable (totalRatio s t Q n) P := by
  have hx := (measurable_toChart c t).comp_aemeasurable (hm n)
  have hv : Continuous (shapeShift c t n) := by unfold shapeShift vec; fun_prop
  refine AEMeasurable.prodMk (((aemeasurable_const.mul hx.fst.fst).prodMk
    (aemeasurable_const.mul hx.fst.snd)).prodMk (hv.measurable.comp_aemeasurable (hm n))) ?_
  by_cases hn : 3 ≤ n
  · simp only [ite_eq_left hn]
    have hd : ∀ᵐ w ∂P, Q n w ∈ domain := by
      filter_upwards [h] with w hw using (hw n hn).1.1
    exact aemeasurable_const.mul ((measurable_total s (hm n) hd).ereal_toReal.sub
      (measurable_total s aemeasurable_const (ae_of_all _ fun _ ↦
        (truth_mem ht f).1)).ereal_toReal)
  simp only [ite_eq_right hn]
  exact aemeasurable_const

include hf in
theorem total_ratio_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    TendstoInDistribution (totalRatio s t Q) atTop
      (twiceGain ∘ project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) := by
  have hl := joint_ratio s ht hf hm h
  refine limit_of_sub_tendstoInMeasure hl (total_measurable s ht hm h) ?_
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  have he : ∀ᶠ i in highProbability P,
      ‖totalRatio s t Q i.1 i.2 - twiceGain (withGain s t Q i.1 i.2)‖ < δ := by
    filter_upwards [gain_eq_total s ht hf hm h,highProbability_atTop P (eventually_ge_atTop 3)]
      with i hi hn
    rw [truth_total s ht,← EReal.coe_add] at hi
    simp only [totalRatio,ite_eq_left hn,hi,truth_total s ht,EReal.toReal_coe,
      add_sub_cancel_left,twiceGain,withGain,sub_self,norm_zero]
    exact hd
  simpa only [sub_zero,not_lt] using highProbability_iff.mp he

def rightTotalRatio (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (physicalCoords t n (reflectChart (Q n w)),if 3 ≤ n then
    2*((rightTotal s t n w (Q n w)).toReal - (rightTotal s t n w (rightTruth t)).toReal) else 0)

include ht in
omit [IsProbabilityMeasure P] in
theorem right_total_eq (h : RightFit s t f Q) (n : ℕ) :
    totalRatio (orientedRight s) t (reflected Q) n =ᵐ[P] rightTotalRatio s t Q n := by
  filter_upwards [h] with w hw
  by_cases hn : 3 ≤ n
  · have ht' : rightTruth t ∈ domain :=
      ⟨by norm_num [rightTruth],domain_mem ht,FKMLDouble.half_domain⟩
    simp only [totalRatio,rightTotalRatio,reflected,ite_eq_left hn,
      mirror_total s (hw n hn).1.1,← mirror_total s ht',
      show reflectChart (rightTruth t) = trueParam c t by norm_num [reflectChart,trueParam,rightTruth]]
  simp only [totalRatio,rightTotalRatio,reflected,ite_eq_right hn]

include hf in
theorem right_total_ratio_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t f Q) :
    TendstoInDistribution (rightTotalRatio s t Q) atTop
      (twiceGain ∘ project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) := by
  exact (total_ratio_limit (orientedRight s) ht hf (reflected_measurable hm)
    ((right_iff s).mp h)).congr (right_total_eq s ht h) (ae_of_all _ fun _ ↦ rfl)

end Asymptotics.FKMLTransition
