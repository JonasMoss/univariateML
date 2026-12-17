module

public import Asymptotics.Families.NIGIGGain
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint law with the exact NIG decision at inverse Gaussian truth

Keep the global likelihood gain alongside the projected score and the
ordinary fit indicator. An almost surely nonzero Gaussian coordinate
permits the discontinuous branch decision. The observed decision can
differ from the score decision on a set of vanishing probability.

## Deviations

These transfer statements assume agreement with the score sign and
approximation by the projected score. The data are oriented distances,
the true rate is strictly positive and the gain compares to truth.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGApprox Face
open NIGNoiseDecision (inward fit report)

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

open Classical in
def Limit (s : IIDSample P (law h t)) (A : ℕ → Ω → Prop) (X : ℕ → Ω → V) : Prop :=
  TendstoInDistribution (fun n ω ↦
    (normalizedScore s (score h t) n ω,X n ω,2 * gain s n ω,if A n ω then (1 : ℝ) else 0))
    atTop (fun z ↦ let v := fit (information h t) 3 z
      (z,v,-2 * criterion (op (information h t)) z v,
        if 0 < inward (information h t) 3 z then (1 : ℝ) else 0))
    (fun _ ↦ P) (multivariateGaussian 0 (information h t))

variable (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (A : ℕ → Ω → Prop)
  (hm : ∀ n, NullMeasurableSet {ω | A n ω} P)
  (ha : ∀ᶠ i in highProbability P,
    A i.1 i.2 ↔ 0 < inward (information h t) 3 (normalizedScore s (score h t) i.1 i.2))

include hh ht hm ha

theorem joint (X : ℕ → Ω → V) (hx : ∀ n, AEMeasurable (X n) P)
    (he : TendstoInMeasure P (fun n ω ↦ X n ω - projected s n ω) atTop (fun _ ↦ 0)) :
    Limit s A X := by
  classical
  obtain ⟨m,hnear⟩ := exists_near s
  let J := information h t
  let f := fun w : V × V × ℝ ↦ (report J 3 w.1,w.2.2)
  have hf : Measurable f :=
    ((NIGNoiseDecision.measurable_report J 3).comp measurable_fst).prodMk measurable_snd.snd
  have hj := (joint_gain hh ht s m hnear).comp_of_ae_continuousAt_eval hf (by
    filter_upwards [(NIGNoiseDecision.signs s (scoreMoments hh ht) 3).1] with z hz
    have hc (w : V × ℝ) : ContinuousAt f (z,w) :=
      ((NIGNoiseDecision.continuousAt_report 3 hz).comp
        (x := (z,w)) (f := Prod.fst) continuousAt_fst).prodMk continuousAt_snd.snd
    exact hc _)
  let D := fun n ω ↦ (if A n ω then (1 : ℝ) else 0) -
    (report J 3 (normalizedScore s (score h t) n ω)).2.2.2
  have hd : TendstoInMeasure P D atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have : ∀ᶠ i in highProbability P, ‖D i.1 i.2 - 0‖ < ε := by
      filter_upwards [ha] with i hi
      simp only [D,report,J,hi,sub_self,norm_zero,hε]
    simpa only [not_lt] using highProbability_iff.mp this
  have hdm (n : ℕ) : AEMeasurable (D n) P := by
    have hi : AEMeasurable (fun ω ↦ if A n ω then (1 : ℝ) else 0) P := by
      apply ((aemeasurable_const (b := (1 : ℝ))).indicator₀ (hm n)).congr
      exact ae_of_all _ fun ω ↦ by by_cases h : A n ω <;> simp [h]
    exact hi.sub (hj.forall_aemeasurable n).fst.snd.snd.snd
  have hem (n : ℕ) : AEMeasurable (fun ω ↦ X n ω - projected s n ω) P :=
    (hx n).sub (hj.forall_aemeasurable n).fst.snd.fst
  have hz := (hj.prodMk_of_tendstoInMeasure_const _ _ _ he hem).prodMk_of_tendstoInMeasure_const
    _ _ _ hd hdm
  let g := fun w : (((V × V × ℝ × ℝ) × ℝ) × V) × ℝ ↦
    (w.1.1.1.1,w.1.2 + w.1.1.1.2.1,w.1.1.2,w.2 + w.1.1.1.2.2.2)
  have hg : Continuous g := by unfold g; fun_prop
  apply (hz.continuous_comp hg).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ by
      simp [g,f,D,report,projected,J]
  · exact ae_of_all _ fun z ↦ by simp [g,f,report,J]

theorem probability :
    Tendsto (fun n ↦ P {ω | A n ω}) atTop (𝓝 (1/2)) := by
  classical
  have hz := ((scoreMoments hh ht).clt s).continuous_comp
    (NIGNoiseDecision.continuous_fit (information h t) 3)
  have hl : Limit s A (projected s) := joint hh ht s A hm ha _ hz.forall_aemeasurable
    (by
      rw [tendstoInMeasure_iff_norm]
      intro ε hε
      simp [hε.not_ge])
  unfold Limit at hl
  rw [← (NIGNoiseDecision.signs s (scoreMoments hh ht) 3).2]
  apply BinaryDecision.indicator_tendsto
  exact hl.continuous_comp continuous_snd.snd.snd

end Asymptotics.NIGIGSelect
