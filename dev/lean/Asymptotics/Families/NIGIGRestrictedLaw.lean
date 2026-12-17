module

public import Asymptotics.Families.NIGIGSelectedLaw
public import Asymptotics.Families.NIGIGDecision
public import Asymptotics.Face.Halfspace
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
import Mathlib.Tactic

set_option linter.style.header false

/-! # Likelihood ratio against the fitted inverse Gaussian

The likelihood gain over a fitted face uses the positive part of the
standardized inverse score. The resulting equal mixture of a point mass
at zero and a squared standard normal holds for any dimension of the
Gaussian score. At positive-rate IG truth the likelihood ratio can be
reported jointly with the score, estimates, gain over truth and exact
attainment decision.

## Deviations

The joint transfer assumes a vanishing error in probability for the
optimized restricted log likelihood and the full-model joint limit.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGRestricted
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGExpansion Face
open NIGNoiseDecision (inward restricted fit)
open FaceHessianCommon (chiBarLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Equal mixture for the quadratic gain over a single active face. -/
theorem gain_law {d : ℕ} {B : Type*} [MeasurableSpace B] {ν : Measure B}
    {S : B → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν S J) (s : IIDSample P ν) (i : Fin d) :
    HasLaw (NIGNoiseDecision.gain J i) chiBarLaw (multivariateGaussian 0 J) := by
  have hi := Matrix.posDef_inv_iff.mpr mom.posDef
  have hp : 0 < J⁻¹ i i := hi.diag_pos
  have hl : HasLaw (inward J i) (gaussianReal 0 (J⁻¹ i i).toNNReal)
      (multivariateGaussian 0 J) :=
    (measurePreserving_eval_multivariateGaussian (μ := (0 : EuclideanSpace ℝ (Fin d)))
      (i := i) hi.posSemidef).hasLaw.comp (mom.inverse_information_law s)
  have hN : HasLaw (fun z ↦ inward J i z / √(J⁻¹ i i)) (gaussianReal 0 1)
      (multivariateGaussian 0 J) := by
    have h := gaussianReal_div_const hl (√(J⁻¹ i i))
    simp only [zero_div] at h
    convert h using 1
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_div, NNReal.coe_mk, NNReal.coe_one, Real.coe_toNNReal _ hp.le,
      Real.sq_sqrt hp.le]
    exact (div_self hp.ne').symm
  unfold chiBarLaw
  rw [← Face.gaussian_positive_square]
  have h := HasLaw.comp (Y := fun x : ℝ ↦ (max 0 x)^2)
    ⟨(show Measurable (fun x : ℝ ↦ (max 0 x)^2) by fun_prop).aemeasurable,rfl⟩ hN
  apply h.congr
  apply ae_of_all
  intro z
  simp only [Function.comp_apply, NIGNoiseDecision.gain]
  rcases le_total (inward J i z) 0 with ht | ht
  · rw [max_eq_left ht, max_eq_left (div_nonpos_of_nonpos_of_nonneg ht (sqrt_nonneg _))]
    simp
  · rw [max_eq_right ht, max_eq_right (div_nonneg ht (sqrt_nonneg _)), div_pow, sq_sqrt hp.le]

variable {h t : ℝ}
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

open Classical in
def Limit (s : IIDSample P (law h t)) (A : ℕ → Ω → Prop) (X : ℕ → Ω → V)
    (G : ℕ → Ω → ℝ) : Prop :=
  TendstoInDistribution (fun n ω ↦
    (normalizedScore s (score h t) n ω, X n ω, 2 * NIGIGApprox.gain s n ω,
      if A n ω then (1 : ℝ) else 0, 2 * (NIGIGApprox.gain s n ω - G n ω)))
    atTop (fun z ↦ let v := fit (information h t) 3 z
      (z, v, -2 * criterion (op (information h t)) z v,
        if 0 < inward (information h t) 3 z then (1 : ℝ) else 0,
        NIGNoiseDecision.gain (information h t) 3 z))
    (fun _ ↦ P) (multivariateGaussian 0 (information h t))

variable (hh : 0 < h) (ht : 0 < t) {s : IIDSample P (law h t)}
  {A : ℕ → Ω → Prop} {X : ℕ → Ω → V}
include hh ht

theorem joint (hl : NIGIGSelect.Limit s A X) (G : ℕ → Ω → ℝ)
    (hg : ∀ n, AEMeasurable (G n) P)
    (he : TendstoInMeasure P (fun n ω ↦ G n ω + loss s n ω
      (restricted (information h t) 3 (normalizedScore s (score h t) n ω))) atTop (fun _ ↦ 0)) :
    Limit s A X G := by
  classical
  unfold NIGIGSelect.Limit at hl
  let F := fun z : V ↦ criterion (op (information h t)) z (restricted (information h t) 3 z)
  have hF : Continuous F := by
    unfold F criterion restricted inward
    fun_prop
  have hem (n : ℕ) : AEMeasurable (fun ω ↦ G n ω + loss s n ω
      (restricted (information h t) 3 (normalizedScore s (score h t) n ω))) P :=
    (hg n).add (hF.measurable.comp_aemeasurable (hl.forall_aemeasurable n).fst)
  have hj := hl.prodMk_of_tendstoInMeasure_const _ _ _ he hem
  let f := fun w : (V × V × ℝ × ℝ) × ℝ ↦
    (w.1.1, w.1.2.1, w.1.2.2.1, w.1.2.2.2, w.1.2.2.1 + 2 * (F w.1.1 - w.2))
  have hf : Continuous f := by unfold f; fun_prop
  apply (hj.continuous_comp hf).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ by
      simp only [f, F, Function.comp_apply, loss]
      congr 4
      ring
  · apply ae_of_all
    intro z
    have hgain := (NIGNoiseDecision.solution (information_posDef hh ht) 3 z).2.2.2.2.2
    simp only [f, F, Function.comp_apply, ← hgain]
    congr 4
    ring

theorem gain_limit {G : ℕ → Ω → ℝ} (hl : Limit s A X G) :
    TendstoInDistribution (fun n ω ↦ 2 * (NIGIGApprox.gain s n ω - G n ω)) atTop id
      (fun _ ↦ P) chiBarLaw := by
  unfold Limit at hl
  have hj := hl.continuous_comp continuous_snd.snd.snd.snd
  refine ⟨hj.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  convert hj.tendsto using 1
  simp [(gain_law (scoreMoments hh ht) s 3).map_eq, Function.comp_def]

end Asymptotics.NIGIGRestricted
