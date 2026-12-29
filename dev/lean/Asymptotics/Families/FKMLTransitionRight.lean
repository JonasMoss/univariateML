module

public import Asymptotics.Families.FKMLTransitionReflect
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Critical-right joint global MLE and likelihood-ratio laws, issue #142 -/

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

theorem continuous_reflectChart : Continuous reflectChart := by unfold reflectChart; fun_prop

omit [IsProbabilityMeasure P] in
theorem reflected_measurable (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (reflected Q n) P :=
  continuous_reflectChart.measurable.comp_aemeasurable (hm n)

include ht in
theorem exists_right_fit (f : Free) :
    ∃ m : EstimatorSequence Ω Chart, RightFit s t f m.estimate ∧
      ∀ᵐ w ∂P, Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 (rightTruth t)) := by
  obtain ⟨m,h,hc⟩ := exists_fit (orientedRight s) ht f
  refine ⟨⟨reflected m.estimate,fun n ↦ continuous_reflectChart.measurable.comp
    (m.measurable_estimate n)⟩,?_,?_⟩
  · apply (right_iff s).mpr
    change GlobalFit _ t f (reflected (reflected m.estimate))
    rw [show reflected (reflected m.estimate) = m.estimate by
      funext n w; exact mirror_twice _]
    exact h
  filter_upwards [hc] with w hw
  have he := (continuous_reflectChart.tendsto _).comp hw
  rw [show reflectChart (trueParam c t) = rightTruth t by
    norm_num [reflectChart,trueParam,rightTruth]] at he
  exact he

include hf in
/-- Endpoint and shape coordinates are both reported critical side first. -/
theorem right_global_mle (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t f Q) :
    TendstoInDistribution (fun n w ↦ physicalCoords t n (reflectChart (Q n w))) atTop
      (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) :=
  global_mle (orientedRight s) ht hf (reflected_measurable hm) ((right_iff s).mp h)

include ht hf in
theorem right_gain_eq_total (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t f Q) :
    ∀ᶠ i in highProbability P,
      rightTotal s t i.1 i.2 (Q i.1 i.2) = rightTotal s t i.1 i.2 (rightTruth t) +
        ↑(withGain (orientedRight s) t (reflected Q) i.1 i.2).2 := by
  have ha : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ domain := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hw using (hw n hn).1.1
  have ht' : rightTruth t ∈ domain :=
    ⟨by norm_num [rightTruth],domain_mem ht,FKMLDouble.half_domain⟩
  filter_upwards [ha,gain_eq_total (orientedRight s) ht hf (reflected_measurable hm)
    ((right_iff s).mp h)] with i hi he
  rw [← mirror_total s hi,← mirror_total s ht',
    show reflectChart (rightTruth t) = trueParam c t by norm_num [reflectChart,trueParam,rightTruth]]
  exact he

include hf in
theorem right_joint_gain (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t f Q) :
    TendstoInDistribution (withGain (orientedRight s) t (reflected Q)) atTop
      (project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) :=
  joint_gain (orientedRight s) ht hf (reflected_measurable hm) ((right_iff s).mp h)

include hf in
theorem right_joint_ratio (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t f Q) :
    TendstoInDistribution
      (fun n w ↦ twiceGain (withGain (orientedRight s) t (reflected Q) n w)) atTop
      (twiceGain ∘ project ht (shapes t f) ∘ bothReport t) (fun _ ↦ P) (experiment t) :=
  joint_ratio (orientedRight s) ht hf (reflected_measurable hm) ((right_iff s).mp h)

end Asymptotics.FKMLTransition
