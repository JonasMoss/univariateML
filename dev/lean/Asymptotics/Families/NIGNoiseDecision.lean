module

public import Asymptotics.Families.NIGLevyScoreHeld
public import Asymptotics.Face.BoundGeometry
public import Asymptotics.Face.Exponential
public import Asymptotics.Basic.InverseInformationLaw
public import Asymptotics.Basic.BinaryDecision
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quadratic noise decision at inverse Gaussian and Lévy truth

A nonnegative noise coefficient is the last regular coordinate in
each of the four oriented charts. Projection retains its positive part
and corrects the other coordinates in the information normal direction.
The gain over zero noise and the exact decision converge jointly.
An additional statistic, such as the normalized sum at a Lévy truth,
can be carried through the decision when its joint limit is available.

## Deviations

The optimization here is for the score quadratic. Likelihood localization
and transfer to the selected global maximizer are separate steps.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.NIGNoiseDecision

variable {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "M" => Matrix (Fin d) (Fin d) ℝ
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

noncomputable def inward (J : M) (i : Fin d) (z : E) : ℝ := (op J⁻¹ z) i

noncomputable def fit (J : M) (i : Fin d) (z : E) : E :=
  let v : E := EuclideanSpace.single i 1
  Face.project v (op J⁻¹ v) (op J⁻¹ z)

noncomputable def restricted (J : M) (i : Fin d) (z : E) : E :=
  op J⁻¹ z + (-inward J i z / J⁻¹ i i) • op J⁻¹ (EuclideanSpace.single i 1)

noncomputable def gain (J : M) (i : Fin d) (z : E) :=
  (max 0 (inward J i z))^2 / J⁻¹ i i

noncomputable def report (J : M) (i : Fin d) (z : E) :=
  (z, fit J i z, gain J i z, if 0 < inward J i z then (1 : ℝ) else 0)

variable {J : Matrix (Fin d) (Fin d) ℝ}

theorem solution (hJ : J.PosDef) (i : Fin d) (z : E) :
    0 ≤ fit J i z i ∧
    IsMinOn (Face.criterion (op J) z) {x : E | 0 ≤ x i} (fit J i z) ∧
    restricted J i z i = 0 ∧
    IsMinOn (Face.criterion (op J) z) {x : E | x i = 0} (restricted J i z) ∧
    fit J i z i = max 0 (inward J i z) ∧
    2 * (Face.criterion (op J) z (restricted J i z) -
      Face.criterion (op J) z (fit J i z)) = gain J i z := by
  let v : E := EuclideanSpace.single i 1
  have hinv (u : E) : op J (op J⁻¹ u) = u := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit),map_one]
    rfl
  have he (x : E) : ⟪v, x⟫ = x i := by simp [v,EuclideanSpace.inner_single_left]
  have hd : op J⁻¹ v i = J⁻¹ i i := by
    rw [Matrix.ofLp_toEuclideanCLM]
    change (J⁻¹ *ᵥ Pi.single i 1) i = J⁻¹ i i
    rw [Matrix.mulVec_single_one]
    rfl
  have hp : 0 < ⟪v, op J⁻¹ v⟫ := by
    rw [he,hd]
    exact (Matrix.posDef_inv_iff.mpr hJ).diag_pos
  have h := Face.halfspace_quadratic (Face.matrixInformation hJ) (hinv z) (hinv v) hp
  dsimp only [v] at h he hd
  unfold fit Face.project restricted gain inward
  simpa only [he,hd,mem_ofPred_eq] using h

theorem unique (hJ : J.PosDef) (i : Fin d) (z x : E) (hx : 0 ≤ x i)
    (hm : IsMinOn (Face.criterion (op J) z) {x : E | 0 ≤ x i} x) :
    x = fit J i z := by
  have hc : Convex ℝ {x : E | 0 ≤ x i} := by
    intro a ha b hb s t hs ht _
    change 0 ≤ s * a i + t * b i
    exact add_nonneg (mul_nonneg hs ha) (mul_nonneg ht hb)
  exact Face.argmax_unique hc (Face.matrixInformation hJ) hx (solution hJ i z).1 hm
    (solution hJ i z).2.1

theorem finite_iff (hJ : J.PosDef) (i : Fin d) (z : E) :
    0 < fit J i z i ↔ 0 < inward J i z := by
  rw [(solution hJ i z).2.2.2.2.1]
  simp

theorem continuous_inward (J : M) (i : Fin d) : Continuous (inward J i) := by
  unfold inward
  fun_prop

theorem continuous_fit (J : M) (i : Fin d) : Continuous (fit J i) :=
  (Face.continuous_project _ _).comp (op J⁻¹).continuous

theorem continuous_gain (J : M) (i : Fin d) : Continuous (gain J i) := by
  have := continuous_inward J i
  unfold gain
  fun_prop

theorem measurable_report (J : M) (i : Fin d) : Measurable (report J i) :=
  measurable_id.prodMk ((continuous_fit J i).measurable.prodMk
    ((continuous_gain J i).measurable.prodMk (Measurable.ite
      (measurableSet_lt measurable_const (continuous_inward J i).measurable)
      measurable_const measurable_const)))

theorem continuousAt_report (i : Fin d) {z : E} (hz : inward J i z ≠ 0) :
    ContinuousAt (report J i) z := by
  refine continuousAt_id.prodMk ((continuous_fit J i).continuousAt.prodMk
    ((continuous_gain J i).continuousAt.prodMk ?_))
  apply (continuous_const (y := (if 0 < inward J i z then (1 : ℝ) else 0))).continuousAt.congr
  rcases lt_or_gt_of_ne hz with h | h
  · filter_upwards [(continuous_inward J i).continuousAt.eventually (gt_mem_nhds h)] with u hu
    change inward J i u < 0 at hu
    simp [h.not_gt,hu.not_gt]
  · filter_upwards [(continuous_inward J i).continuousAt.eventually (lt_mem_nhds h)] with u hu
    change 0 < inward J i u at hu
    simp [h,hu]

variable {Ω A : Type*} [MeasurableSpace Ω] [MeasurableSpace A] {P : Measure Ω}
  [IsProbabilityMeasure P] {ν : Measure A} {S : A → EuclideanSpace ℝ (Fin d)}

theorem signs (s : IIDSample P ν) (mom : ScoreMoments ν S J) (i : Fin d) :
    (∀ᵐ z ∂multivariateGaussian 0 J, inward J i z ≠ 0) ∧
    multivariateGaussian 0 J {z | 0 < inward J i z} = 1/2 := by
  have hi := Matrix.posDef_inv_iff.mpr mom.posDef
  have hl : HasLaw (inward J i) (gaussianReal 0 (J⁻¹ i i).toNNReal)
      (multivariateGaussian 0 J) :=
    (measurePreserving_eval_multivariateGaussian (μ := (0 : E)) (i := i)
      hi.posSemidef).hasLaw.comp (mom.inverse_information_law s)
  have hv : (J⁻¹ i i).toNNReal ≠ 0 := (Real.toNNReal_pos.mpr hi.diag_pos).ne'
  let _ := nullSingletonClass_gaussianReal (μ := 0) hv
  have hn : gaussianReal 0 (J⁻¹ i i).toNNReal {0} = 0 := measure_singleton _
  rw [← hl.map_eq,Measure.map_apply_of_aemeasurable hl.aemeasurable
    (measurableSet_singleton _)] at hn
  have hp : gaussianReal 0 (J⁻¹ i i).toNNReal (Ioi 0) = 1/2 := by
    rw [← compl_Iic,prob_compl_eq_one_sub measurableSet_Iic,Face.gaussian_half_nonpositive _ hv,
      ENNReal.sub_half ENNReal.one_ne_top]
  rw [← hl.map_eq,Measure.map_apply_of_aemeasurable hl.aemeasurable measurableSet_Ioi] at hp
  refine ⟨?_,hp⟩
  rw [ae_iff]
  simp only [ne_eq,not_not]
  exact hn

theorem score_limit (s : IIDSample P ν) (mom : ScoreMoments ν S J) (i : Fin d) :
    TendstoInDistribution (fun n ω ↦ report J i (normalizedScore s S n ω)) atTop
      (report J i) (fun _ ↦ P) (multivariateGaussian 0 J) := by
  apply (mom.clt s).comp_of_ae_continuousAt_eval (measurable_report J i)
  filter_upwards [(signs s mom i).1] with z hz
  exact continuousAt_report i hz

theorem probability (s : IIDSample P ν) (mom : ScoreMoments ν S J) (i : Fin d) :
    Tendsto (fun n ↦ P {ω | 0 < inward J i (normalizedScore s S n ω)}) atTop (𝓝 (1/2)) := by
  rw [← (signs s mom i).2]
  apply BinaryDecision.indicator_tendsto
  exact (score_limit s mom i).continuous_comp continuous_snd.snd.snd

theorem joint (s : IIDSample P ν) (mom : ScoreMoments ν S J) (i : Fin d)
    {X : ℕ → Ω → ℝ} {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hlim : TendstoInDistribution (fun n ω ↦ (X n ω, normalizedScore s S n ω)) atTop id
      (fun _ ↦ P) (Q.prod (multivariateGaussian 0 J))) :
    TendstoInDistribution (fun n ω ↦ (X n ω, report J i (normalizedScore s S n ω))) atTop
      (fun z ↦ (z.1, report J i z.2)) (fun _ ↦ P) (Q.prod (multivariateGaussian 0 J)) := by
  apply hlim.comp_of_ae_continuousAt_eval
    (measurable_fst.prodMk ((measurable_report J i).comp measurable_snd))
  filter_upwards [Measure.quasiMeasurePreserving_snd.ae (signs s mom i).1] with z hz
  exact continuousAt_fst.prodMk ((continuousAt_report i hz).comp continuousAt_snd)

section PositiveRate
open NIGContinuationIGLaw NIGContinuationIGScoreMoments

variable {h t : ℝ} (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
include hh ht

theorem ig :
    TendstoInDistribution
      (fun n ω ↦ report (information h t) 3 (normalizedScore s (score h t) n ω))
      atTop (report (information h t) 3) (fun _ ↦ P) (multivariateGaussian 0 (information h t)) ∧
    Tendsto (fun n ↦ P {ω | 0 < inward (information h t) 3 (normalizedScore s (score h t) n ω)})
      atTop (𝓝 (1/2)) :=
  ⟨score_limit s (scoreMoments hh ht) 3,probability s (scoreMoments hh ht) 3⟩

theorem ig_held :
    TendstoInDistribution
      (fun n ω ↦ report (heldInformation h t) 2 (normalizedScore s (heldScore h t) n ω))
      atTop (report (heldInformation h t) 2) (fun _ ↦ P)
        (multivariateGaussian 0 (heldInformation h t)) ∧
    Tendsto (fun n ↦ P {ω |
      0 < inward (heldInformation h t) 2 (normalizedScore s (heldScore h t) n ω)})
      atTop (𝓝 (1/2)) :=
  ⟨score_limit s (held_scoreMoments hh ht) 2,probability s (held_scoreMoments hh ht) 2⟩

end PositiveRate
end Asymptotics.NIGNoiseDecision
