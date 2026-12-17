module

public import Asymptotics.Families.NIGIGFit
public import Asymptotics.Families.NIGIGSup
import Mathlib.Tactic

set_option linter.style.header false

/-! # The global NIG likelihood supremum at inverse Gaussian truth

Even on samples where the ordinary fit escapes, the supremum differs
from the value at a measurable near optimizer by at most 1/n. On the
resulting tight window the two-sided expansion identifies the joint
limit of the score, fit and maximized likelihood.

## Deviations

The reference in the gain is the true density. A comparison with a
refitted inverse Gaussian and exact attainment are separate questions.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGApprox
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion
open NIGDistinctEscape NIGSecondIGTrace Face

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

noncomputable def gain (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  supLog (fun i : Fin n ↦ s.obs i ω) - base s n ω

noncomputable def remainder (s : IIDSample P (law h t)) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) := gain s n ω + loss s n ω (scaled h t m n ω)

variable (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (m : EstimatorSequence Ω Param)
  (hm : Near s m)
include hh ht

theorem measurable_remainder (n : ℕ) : AEMeasurable (remainder s m n) P := by
  have hy : AEMeasurable (fun ω ↦ fun i : Fin n ↦ s.obs i ω) P :=
    AEMeasurable.of_eval (fun i ↦ (s.law i).aemeasurable)
  have hbase : AEMeasurable (base s n) P := Finset.aemeasurable_fun_sum _ fun i _ ↦
    ((igDensity_continuous hh ht.le).measurable.log.comp_aemeasurable (s.law i).aemeasurable)
  have hz := ((scoreMoments hh ht).clt s).forall_aemeasurable n
  exact (((supLog_measurable n).comp_aemeasurable hy).sub hbase).add
    ((continuous_criterion _).measurable.comp_aemeasurable
      (hz.prodMk (scaled_measurable h t m n).aemeasurable))

include hm

theorem small : TendstoInMeasure P (remainder s m) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have h : ∀ᶠ i in highProbability P, |remainder s m i.1 i.2| < ε := by
    refine highProbability_of_bounded (boundedInProbability_of_limit (fit_limit hh ht s m hm))
      (fun R hR ↦ ?_)
    have hnear : ∀ᶠ z in highProbability P, m.estimate z.1 z.2 ∈ feasible ∧ ∀ p ∈ feasible,
        sampleLogLikelihood s nigLog z.1 z.2 p ≤
        sampleLogLikelihood s nigLog z.1 z.2 (m.estimate z.1 z.2) + (z.1:ℝ)⁻¹ := hm
    have hD := hnear.and (NIGIGNear.localization hh ht s m hm one_pos)
    refine highProbability_of_ae_imp hD ?_ ?_
    · intro n
      simp only [imp_iff_not_or,not_le,Set.ofPred_or]
      exact ((measurableSet_lt measurable_const
        (scaled_measurable h t m n).norm).nullMeasurableSet).union
        (nullMeasurableSet_lt (measurable_remainder hh ht s m n).norm aemeasurable_const)
    have hi : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    filter_upwards [lan hh ht s hR] with ω he
    filter_upwards [he _ (half_pos hε),hi.eventually (gt_mem_nhds (half_pos hε)),
      eventually_gt_atTop 0] with n hn hs hn0 hd hfit
    obtain ⟨⟨hp,hm'⟩,_,hβ⟩ := hd
    have hz : 0 ≤ scaled h t m n ω 3 := mul_nonneg (sqrt_nonneg _)
      (inv_nonneg.mpr ((abs_nonneg _).trans hp.2.le))
    have hl := hn _ hfit hz
    have hc : (√(n:ℝ))⁻¹ • scaled h t m n ω = shift h t (chart (m.estimate n ω)) :=
      inv_smul_smul₀ (by positivity : √(n:ℝ) ≠ 0) _
    rw [hc,reexpress s hp hβ,sampleLogLikelihood_eq_fin] at hl
    simp only [sampleLogLikelihood_eq_fin] at hm'
    obtain ⟨ha,hb⟩ := supLog_bounds hp hm'
    unfold remainder gain
    rw [abs_le] at hl
    rw [abs_lt]
    constructor <;> linarith only [hl.1,hl.2,hs,ha,hb]
  simpa only [sub_zero,Real.norm_eq_abs,not_lt] using highProbability_iff.mp h

/-- Limit of the score, scaled chart error and twice the gain over truth. -/
theorem joint_gain :
    TendstoInDistribution (fun n ω ↦
      (normalizedScore s (score h t) n ω,scaled h t m n ω,2*gain s n ω)) atTop
      (fun z ↦ let v := NIGNoiseDecision.fit (information h t) 3 z
        (z,v,-2 * criterion (op (information h t)) z v))
      (fun _ ↦ P) (multivariateGaussian 0 (information h t)) := by
  have hj := (joint hh ht s m hm).prodMk_of_tendstoInMeasure_const _ _ _
    (small hh ht s m hm) (measurable_remainder hh ht s m)
  let f := fun w : (V × V) × ℝ ↦
    (w.1.1,w.1.2,2*(w.2 - criterion (op (information h t)) w.1.1 w.1.2))
  have hc : Continuous f := by unfold f criterion; fun_prop
  apply (hj.continuous_comp hc).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ by simp [f,remainder,loss]
  · exact ae_of_all _ fun z ↦ by simp [f]

end Asymptotics.NIGIGApprox
