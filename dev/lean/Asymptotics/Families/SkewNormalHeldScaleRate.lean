module

public import Asymptotics.Singular.SkewNormalLimit
import all Asymptotics.Singular.SkewNormalLimit
public import Asymptotics.Families.SingularAliases
import all Asymptotics.Singular.SkewNormalConsistency
import all Asymptotics.Singular.SkewNormalExpectation
import all Asymptotics.Singular.SkewNormalMoments

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace
open Real
open Matrix

namespace Asymptotics.SkewNormalHeldScaleRate

open Singular.SkewNormal Chaining
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Competitiveness against the truth is enough for global consistency:
it does not require the full centered model to be the fitted domain. -/
theorem competitive_consistent (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}) atTop (𝓝 0)) :
    Consistent P m.estimate truth := by
  obtain ⟨M,hM,G,hG,hconf⟩ := competitive_confinement sample
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε he
  let A := rectangle M ∩ {p : V | ε ≤ dist (toCentered p) truth}
  have hA : IsCompact A := (rectangle_compact hM).inter_right
    (isClosed_le continuous_const (continuous_toCentered.dist continuous_const))
  have ht : truth ∉ A := by
    intro h
    have hh := h.2
    change ε ≤ dist (toCentered truth) truth at hh
    rw [toCentered_truth,dist_self] at hh
    linarith
  obtain ⟨H,hH,hsep⟩ := compact_wald_separation sample hA inter_subset_left ht
  let F (n : ℕ) : Set Ω := {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hfit
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hG.add hH).add hF)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  have hsub : {w | ε ≤ dist (m.estimate n w) truth} ⊆ ((G n)ᶜ ∪ (H n)ᶜ) ∪ F n := by
    intro w hw
    by_contra hb
    have hg : w ∈ G n := not_not.mp fun h ↦ hb (Or.inl (Or.inl h))
    have hh : w ∈ H n := not_not.mp fun h ↦ hb (Or.inl (Or.inr h))
    have hf : m.estimate n w ∈ centeredDomain ∧
        sampleLogLikelihood sample logDensity n w truth ≤
          sampleLogLikelihood sample logDensity n w (m.estimate n w) :=
      not_not.mp fun h ↦ hb (Or.inr h)
    let p := toDirect (m.estimate n w)
    have hp : p ∈ directDomain := toDirect_mem hf.1
    have hc : averageLog sample n w truth ≤ averageLog sample n w p := by
      have h := hf.2
      have he : sampleLogLikelihood sample logDensity n w truth =
          sampleLogLikelihood sample directLogDensity n w truth := by
        unfold sampleLogLikelihood
        simp [logDensity,toDirect_truth]
      rw [he] at h
      exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)
    have hK := hconf n w hg p hp hc
    have hA' : p ∈ A := by
      refine ⟨hK,?_⟩
      change ε ≤ dist (toCentered p) truth
      rw [show toCentered p = m.estimate n w from toCentered_toDirect hf.1]
      exact hw
    exact (not_lt_of_ge hc) (hsep n w hh p hA')
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add (measure_union_le _ _) le_rfl))

/-- The shell comparison proves root-n tightness for competitors, before
a constrained argmax theorem is needed. -/
theorem competitive_rootN (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError m.estimate truth) := by
  have hcons := competitive_consistent sample m hfit
  let H := shellLikelihood
  obtain ⟨k,hk,hpos⟩ := exists_quadratic_lower_bound
    (informationEquiv : V →L[ℝ] V) H.positive
  have hclt := scoreMoments.inverse_information_clt sample
  have hu := hclt.continuous_comp (Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)).continuous
  have hscore : BoundedInProbability P (normalizedScore sample score) := by
    have he (v : V) : Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)
        (Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)⁻¹ v)=v := by
      rw [← mul_apply_eq_comp,← map_mul,
        Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef one_pos).isUnit),map_one]
      rfl
    have h := hu.congr (fun n ↦ ae_of_all P fun w ↦ he _) (ae_of_all _ fun _ ↦ rfl)
    exact boundedInProbability_of_limit h
  intro η hη
  have hη4 : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hscore (η/4) hη4
  let ε := k/32
  have hε : 0 < ε := by unfold ε; positivity
  obtain ⟨d1,hd1,hmean⟩ := H.mean_expansion ε hε
  obtain ⟨d2,hd2,hd2H,hstoch⟩ := H.toShellFields.peeling (by decide) (by decide) sample ε hε (η/4) hη4
  let r := min H.radius (min d1 d2)
  have hr : 0 < r := lt_min H.radius_pos (lt_min hd1 hd2)
  have hrH : r ≤ H.radius := min_le_left _ _
  have hr1 : r ≤ d1 := (min_le_right _ _).trans (min_le_left _ _)
  have hr2 : r ≤ d2 := (min_le_right _ _).trans (min_le_right _ _)
  have hnear := ((tendstoInMeasure_iff_norm.mp hcons) r hr).eventually (Iio_mem_nhds hη4)
  refine ⟨max 1 (8*R/k),le_max_left _ _ |>.trans' zero_le_one,?_⟩
  filter_upwards [hRt,hnear,hfit.eventually (Iio_mem_nhds hη4),
    eventually_gt_atTop (0:ℕ)] with n hnR hnnear hnfit hn
  let A := {w | R < ‖normalizedScore sample score n w‖}
  let B := {w | r ≤ ‖m.estimate n w-truth‖}
  let C := {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}
  let D := {w | ¬ ∀ h : V, ‖h‖ ≤ d2 →
    sqrt (n:ℝ)*|empiricalProcess sample (shellResidual logDensity score truth) n h w| ≤
      ε*(1+‖sqrt (n:ℝ) • h‖^2)}
  have hsub : {w | max 1 (8*R/k) < ‖rootNError m.estimate truth n w‖} ⊆ A∪B∪C∪D := by
    intro w hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    let a := rootNError m.estimate truth n w
    have ha : max 1 (8*R/k) < ‖a‖ := hw
    have hnear : ‖m.estimate n w-truth‖ < r := by
      apply not_le.mp; exact hh.1.1.2
    have hU : ‖normalizedScore sample score n w‖ ≤ R := by
      apply not_lt.mp; exact hh.1.1.1
    have hc := (not_not.mp hh.1.2).2
    have hS := not_not.mp hh.2
    have hE := H.relative_expansion sample hn w (m.estimate n w) hε.le
      (hS _ (hnear.le.trans hr2)) (hmean _ (hnear.le.trans hrH) (hnear.trans_le hr1))
    change |(sampleLogLikelihood sample logDensity n w truth -
      sampleLogLikelihood sample logDensity n w (m.estimate n w)) -
        (⟪informationEquiv a,a⟫_ℝ/2-⟪normalizedScore sample score n w,a⟫_ℝ)| ≤
      2*ε*(1+‖a‖^2) at hE
    have hQ := hpos a
    change k*‖a‖^2 ≤ ⟪informationEquiv a,a⟫_ℝ at hQ
    have hlin := (real_inner_le_norm (normalizedScore sample score n w) a).trans
      (mul_le_mul_of_nonneg_right hU (norm_nonneg _))
    have h1 : 1 < ‖a‖ := (le_max_left _ _).trans_lt ha
    have h2 : 8*R < k*‖a‖ := by
      have hh := (le_max_right (1:ℝ) (8*R/k)).trans_lt ha
      have he := (div_lt_iff₀ hk).mp hh
      linarith
    have h3 := mul_lt_mul_of_pos_right h2 (zero_lt_one.trans h1)
    have h4 := (abs_le.mp hE).1
    have h5 : 0 ≤ sampleLogLikelihood sample logDensity n w (m.estimate n w) -
      sampleLogLikelihood sample logDensity n w truth := sub_nonneg.mpr hc
    dsimp [ε] at h4
    have hsq : k ≤ k*‖a‖^2 := by
      have hh := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 1) h1.le 2
      simpa using mul_le_mul_of_nonneg_left hh hk.le
    nlinarith only [h4,h5,hQ,hlin,h3,hsq,hk]
  calc
    _ ≤ P (A∪B∪C∪D) := measure_mono hsub
    _ ≤ P A+P B+P C+P D := (measure_union_le _ _).trans (add_le_add
      ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)
    _ < η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnfit)
        (hstoch n hn)
      have he : η/4+η/4+η/4+η/4=η := by
        calc _ = (η/4)*4 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact hh.trans_le he.le

@[expose] def heldDomain (ω : ℝ) : Set V :=
  {p | p ∈ centeredDomain ∧ toDirect p 1 = ω}

theorem held_truth_mem : truth ∈ heldDomain 1 := by
  exact ⟨truth_mem,by rw [toDirect_truth]; rfl⟩

theorem centered_scale_identity (q : V) (hq : q 1=1) :
    (toCentered q 1)^2*(1+(q 2)^2)=1+c*(q 2)^2 := by
  change (q 1/sqrt (1+(tOfAlpha (q 2))^2))^2*(1+(q 2)^2)=_
  rw [hq,div_pow,sq_sqrt (by positivity),tOfAlpha_sq]
  have hd := alphaDen_pos (q 2)
  have hb : c+b^2=1 := by unfold c; ring
  have he : 1 + (q 2)^2*c + b^2*(q 2)^2 = 1+(q 2)^2 := by
    linear_combination (q 2)^2 * hb
  rw [show 1+b^2*(q 2)^2/(1+c*(q 2)^2) = (1+(q 2)^2)/(1+c*(q 2)^2) by
    apply (eq_div_iff hd.ne').mpr
    rw [add_mul,one_mul,div_mul_cancel₀ _ hd.ne']
    nlinarith only [he]]
  rw [one_pow,div_div_eq_mul_div]
  field_simp [hd.ne', show 1+(q 2)^2 ≠ 0 by positivity]

theorem shape_bound (p : V) (hp : p ∈ heldDomain 1)
    (hn : |p 1-1| ≤ b^2/4) :
    (toDirect p 2)^2 ≤ (4/b^2)*|p 1-1| := by
  let q := toDirect p
  have hq : q 1=1 := hp.2
  have he := centered_scale_identity q hq
  rw [show toCentered q=p from toCentered_toDirect hp.1] at he
  have hσ : 0 < p 1 := hp.1.1
  have hσ1 : p 1 ≤ 1 := by
    have ht : 0 ≤ (q 2)^2 := sq_nonneg _
    have hb : c ≤ 1 := by unfold c; linarith [sq_nonneg b]
    have hh : (p 1)^2*(1+(q 2)^2) ≤ 1+(q 2)^2 := by
      rw [he]
      nlinarith [mul_le_mul_of_nonneg_right hb ht]
    have hp2 : (p 1)^2 ≤ 1 := by
      by_contra! h
      have hh' := mul_lt_mul_of_pos_right h (show 0 < 1+(q 2)^2 by positivity)
      rw [one_mul] at hh'
      exact hh.not_gt hh'
    nlinarith
  have hrel : b^2*(q 2)^2=(1-(p 1)^2)*(1+(q 2)^2) := by
    unfold c at he
    nlinarith only [he]
  have hsmall : 1-(p 1)^2 ≤ b^2/2 := by
    rw [abs_of_nonpos (sub_nonpos.mpr hσ1)] at hn
    nlinarith [sq_nonneg (p 1-1)]
  have hb2 : 0 < b^2 := sq_pos_of_pos b_pos
  have h1 := mul_le_mul_of_nonneg_right hsmall (sq_nonneg (q 2))
  have h2 : b^2/2*(q 2)^2 ≤ 1-(p 1)^2 := by nlinarith only [hrel,h1]
  have h3 : 1-(p 1)^2 ≤ 2*|p 1-1| := by
    rw [abs_of_nonpos (sub_nonpos.mpr hσ1)]
    nlinarith [sq_nonneg (p 1-1)]
  rw [div_mul_eq_mul_div]
  apply (le_div_iff₀ hb2).mpr
  nlinarith only [h2,h3]

/-- Standardized held-scale alpha is tight at the quarter-root rate;
the argument uses only root-n tightness of the centered competitor and
the exact variance constraint. -/
theorem held_quarter_rate (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2)) := by
  have hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ centeredDomain ∧
      sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w))}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono ?_
    intro w hw hf
    exact hw ⟨hf.1.1,hf.2 held_truth_mem⟩
  have hc := competitive_consistent sample m hfit
  have ht := competitive_rootN sample m hfit
  intro η hη
  have hη3 : 0 < η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/3) hη3
  have hb : 0 < b^2/4 := by positivity [b_pos]
  have hnear := ((tendstoInMeasure_iff_norm.mp hc) (b^2/4) hb).eventually (Iio_mem_nhds hη3)
  refine ⟨sqrt ((4/b^2)*R),sqrt_nonneg _,?_⟩
  filter_upwards [hRt,hnear,hm.eventually (Iio_mem_nhds hη3),
    eventually_gt_atTop (0:ℕ)] with n hnR hnnear hnfit hn
  let A := {w | R < ‖rootNError m.estimate truth n w‖}
  let B := {w | b^2/4 ≤ ‖m.estimate n w-truth‖}
  let C := {w | ¬ (m.estimate n w ∈ heldDomain 1 ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))}
  have hsub : {w | sqrt ((4/b^2)*R) < ‖sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2)‖}
      ⊆ A∪B∪C := by
    intro w hw
    by_contra hh
    simp only [mem_union,not_or] at hh
    have hf := not_not.mp hh.2
    have hp : m.estimate n w ∈ heldDomain 1 := hf.1
    have hB : ‖m.estimate n w-truth‖ < b^2/4 := by apply not_le.mp; exact hh.1.2
    have hdiff : |m.estimate n w 1-1| ≤ ‖m.estimate n w-truth‖ := by
      simpa [truth,Real.norm_eq_abs] using PiLp.norm_apply_le (m.estimate n w-truth) 1
    have hs := shape_bound (m.estimate n w) hp (hdiff.trans hB.le)
    have hA : ‖rootNError m.estimate truth n w‖ ≤ R := by apply not_lt.mp; exact hh.1.1
    have hδ : sqrt (n:ℝ)*|m.estimate n w 1-1| ≤ R := by
      have hh := mul_le_mul_of_nonneg_left hdiff (sqrt_nonneg (n:ℝ))
      rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg (n:ℝ))] at hA
      exact hh.trans hA
    have hsq : (sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2))^2 ≤ (4/b^2)*R := by
      rw [mul_pow,sq_sqrt (sqrt_nonneg _)]
      have hh := mul_le_mul_of_nonneg_left hs (sqrt_nonneg (n:ℝ))
      have h' := mul_le_mul_of_nonneg_left hδ (show 0 ≤ 4/b^2 by positivity)
      nlinarith only [hh,h']
    have hle : ‖sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2)‖ ≤ sqrt ((4/b^2)*R) := by
      rw [Real.norm_eq_abs,← sqrt_sq_eq_abs]
      exact sqrt_le_sqrt hsq
    exact hle.not_gt hw
  calc
    _ ≤ P (A∪B∪C) := measure_mono hsub
    _ ≤ P A+P B+P C := (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)
    _ < η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnfit
      have he : η/3+η/3+η/3=η := by
        calc _ = (η/3)*3 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by simp)
      exact hh.trans_le he.le

theorem affine_held_mem (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    affineParam ξ ω p ∈ heldDomain ω ↔ p ∈ heldDomain 1 := by
  change (affineParam ξ ω p ∈ centeredDomain ∧ toDirect (affineParam ξ ω p) 1=ω) ↔ _
  rw [affineParam_mem ξ hω,toDirect_affine]
  change (_ ∧ ω * toDirect p 1=ω) ↔ (_ ∧ toDirect p 1=1)
  constructor
  · rintro ⟨hp,he⟩
    exact ⟨hp, by apply mul_left_cancel₀ hω.ne'; simpa using he⟩
  · rintro ⟨hp,he⟩
    exact ⟨hp,by rw [he,mul_one]⟩

theorem held_quarter_rate_affine {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain ω) m) :
    BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2)) := by
  have hf : MaximizesInProbability (normalizeSample hω sample) logDensity (heldDomain 1)
      (normalizeEstimate ξ ω m) := by
    unfold MaximizesInProbability at *
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    apply hw
    have hp : normalizeParam ξ ω (m.estimate n w) ∈ heldDomain 1 := by
      apply (affine_held_mem ξ hω _).mp
      rw [affineParam_normalizeParam ξ hω]
      exact hfit.1
    refine ⟨hp,?_⟩
    intro q hq
    have h := hfit.2 ((affine_held_mem ξ hω q).mpr hq)
    change sampleLogLikelihood sample logDensity n w (affineParam ξ ω q) ≤
      sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
    rw [← affineParam_normalizeParam ξ hω (m.estimate n w),
      normalized_sampleLog hω sample n w hq.1,normalized_sampleLog hω sample n w hp.1] at h
    change sampleLogLikelihood (normalizeSample hω sample) logDensity n w q ≤
      sampleLogLikelihood (normalizeSample hω sample) logDensity n w (normalizeParam ξ ω (m.estimate n w))
    linarith only [h]
  have ht := held_quarter_rate (normalizeSample hω sample) (normalizeEstimate ξ ω m) hf
  have he (n : ℕ) (w : Ω) : toDirect (m.estimate n w) 2 =
      toDirect ((normalizeEstimate ξ ω m).estimate n w) 2 := by
    change _ = toDirect (normalizeParam ξ ω (m.estimate n w)) 2
    conv_lhs => rw [← affineParam_normalizeParam ξ hω (m.estimate n w),toDirect_affine]
    rfl
  simpa only [he] using ht

theorem held_quarter_rate_reported {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample directLogDensity {q : V | q 1=ω} m) :
    BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*m.estimate n w 2) := by
  let mc : EstimatorSequence Ω V :=
    ⟨fun n w ↦ toCentered (m.estimate n w),
      fun n ↦ continuous_toCentered.measurable.comp (m.measurable_estimate n)⟩
  have hf : MaximizesInProbability sample logDensity (heldDomain ω) mc := by
    unfold MaximizesInProbability at *
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    apply hw
    have hd : m.estimate n w ∈ directDomain := by
      change 0 < m.estimate n w 1
      exact hfit.1 ▸ hω
    refine ⟨⟨toCentered_mem hd,?_⟩,?_⟩
    · change toDirect (toCentered (m.estimate n w)) 1=ω
      rw [toDirect_toCentered]
      exact hfit.1
    · intro q hq
      have he := hfit.2 (show toDirect q ∈ {q : V | q 1=ω} from hq.2)
      simpa [sampleLogLikelihood,logDensity,mc,toDirect_toCentered] using he
  simpa [mc,toDirect_toCentered] using held_quarter_rate_affine hω sample mc hf

end Asymptotics.SkewNormalHeldScaleRate
end
