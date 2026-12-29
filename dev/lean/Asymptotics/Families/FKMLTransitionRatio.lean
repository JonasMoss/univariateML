module

public import Asymptotics.Families.FKMLTransitionGlobal
import all Asymptotics.Families.FKMLTransitionCompetitive
import all Asymptotics.Families.FKMLJointGainLaw
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint estimator and likelihood-ratio laws, issue #142 -/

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

/-- Real chart representation of the maximized log likelihood gain over truth. -/
def withGain (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (physicalCoords t n (Q n w),logGain s t n w (Q n w))

include ht hf in
theorem gain_eq_total (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P,
      logTotal s t i.1 i.2 (Q i.1 i.2) =
        logTotal s t i.1 i.2 (trueParam c t) + ↑(withGain s t Q i.1 i.2).2 := by
  filter_upwards [fit_event s ht hf hm h] with i hi
  rw [hi.2.2.1,truth_total s ht,← EReal.coe_add,withGain,logGain]
  simp only [add_sub_cancel]

include hf in
theorem joint_gain (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    TendstoInDistribution (withGain s t Q) atTop
      (project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) := by
  refine limit_of_sub_tendstoInMeasure (project_limit s ht (shapes t f)) ?_ ?_
  · intro n
    have hx := (measurable_toChart c t).comp_aemeasurable (hm n)
    have hv : Continuous (shapeShift c t n) := by unfold shapeShift vec; fun_prop
    have hsum (g : Ω → Chart) (hg : AEMeasurable g P) :
        AEMeasurable (fun w ↦ ∑ j ∈ Finset.range n, log (densityAt c t (s.obs j w) (g w))) P := by
      apply Finset.aemeasurable_fun_sum
      intro j _
      exact ((density_joint c t).comp_aemeasurable ((s.law j).aemeasurable.prodMk hg)).log
    exact (((aemeasurable_const.mul hx.fst.fst).prodMk
      (aemeasurable_const.mul hx.fst.snd)).prodMk (hv.measurable.comp_aemeasurable (hm n))).prodMk
      ((hsum _ hx).sub (hsum _ aemeasurable_const))
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  have hl := lower_bound s ht hf
  have hu := upper_bound s ht hf hm h
  have he : ∀ᶠ i in highProbability P,
      ‖withGain s t Q i.1 i.2 - project ht (shapes t f) (both s ht i.1 i.2)‖ < δ := by
    filter_upwards [tracking s ht hf hm h hl hu hd,compare s ht hf hm h hl hu hd] with i hx hy
    rw [Prod.norm_def,max_lt_iff]
    exact ⟨hx,hy.2.2⟩
  simpa only [sub_zero,not_lt] using highProbability_iff.mp he

def twiceGain (x : Coordinates × ℝ) := (x.1,2*x.2)

include hf in
theorem joint_ratio (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    TendstoInDistribution (fun n w ↦ twiceGain (withGain s t Q n w)) atTop
      (twiceGain ∘ project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) :=
  (joint_gain s ht hf hm h).continuous_comp (show Continuous twiceGain by unfold twiceGain; fun_prop)

end Asymptotics.FKMLTransition
