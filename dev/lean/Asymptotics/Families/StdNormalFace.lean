module

public import Asymptotics.Face.StudentTUnconditional
import all Asymptotics.Face.StudentTUnconditional
import all Asymptotics.Face.StudentT
import all Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Families.StudentReported
import all Asymptotics.Families.StudentReported
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.StdNormalFace
noncomputable section
open Face StudentT Real
local notation "V" => EuclideanSpace ℝ (Fin 3)

-- The coordinate triple is location, ordinary log scale, inverse df.
-- Strictly finite variance when inverse df is positive.
def alternative : Set V := {p | 0 ≤ p 2 ∧ p 2 < 1/2}
def null : Set V := {p | p 2 = 0}

theorem alt_sub : alternative ⊆ domain := fun _ h ↦ ⟨h.1,by linarith [h.2]⟩
theorem null_sub : null ⊆ domain := by
  intro p hp
  change p 2=0 at hp
  simp [domain,hp]

theorem alt_zero : (0:V) ∈ alternative := by norm_num [alternative]
theorem null_zero : (0:V) ∈ null := rfl

theorem alt_convex : Convex ℝ alternative := by
  intro x hx y hy a b ha hb hab
  change 0 ≤ x 2 ∧ x 2 < 1/2 at hx
  change 0 ≤ y 2 ∧ y 2 < 1/2 at hy
  change 0 ≤ a*x 2+b*y 2 ∧ a*x 2+b*y 2 < 1/2
  constructor
  · exact add_nonneg (mul_nonneg ha hx.1) (mul_nonneg hb hy.1)
  · rcases ha.eq_or_lt with h|h
    · have he : a=0 := h.symm
      have hb1 : b=1 := by linarith
      simpa [he,hb1] using hy.2
    · nlinarith [mul_pos h (sub_pos.mpr hx.2),mul_nonneg hb (sub_nonneg.mpr hy.2.le)]

theorem null_convex : Convex ℝ null :=
  (convex_singleton (0:ℝ)).linear_preimage
    ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 2).toLinearMap)

theorem alt_tangent : tangent alternative (0:V) = {h | 0 ≤ ⟪axis 2,h⟫} := by
  apply Subset.antisymm
  · rw [← tangent_eq]
    apply closure_mono
    exact iUnion_mono fun _ ↦ fun _ h ↦ alt_sub h
  · intro h hh
    rw [mem_ofPred_eq,axis_inner] at hh
    have ht := tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    have hm : Tendsto (fun n : ℕ ↦ (Real.sqrt (n:ℝ))⁻¹*h 2) atTop (𝓝 0) := by
      simpa using ht.mul_const (h 2)
    obtain ⟨n,hn,hlt⟩ := ((eventually_gt_atTop (0:ℕ)).and
      (hm.eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2)))).exists
    apply subset_closure
    refine mem_iUnion.mpr ⟨n,?_⟩
    change 0 ≤ (0:V) 2+(scale n)⁻¹*h 2 ∧ (0:V) 2+(scale n)⁻¹*h 2 < 1/2
    simp only [PiLp.zero_apply,zero_add]
    exact ⟨mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hh,by simpa only [scale_eq hn] using hlt⟩

theorem null_tangent : tangent null (0:V) = {h | ⟪axis 2,h⟫ = 0} := by
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (continuous_const.inner continuous_id) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    change (0:V) 2+(scale n)⁻¹*h 2=0 at hn
    simp only [PiLp.zero_apply,zero_add] at hn
    rw [mem_ofPred_eq,axis_inner]
    exact (mul_eq_zero.mp hn).resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    rw [mem_ofPred_eq,axis_inner] at hh
    apply subset_closure
    refine mem_iUnion.mpr ⟨0,?_⟩
    change (0:V) 2+(scale 0)⁻¹*h 2=0
    simp [hh]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem restricted_consistent (s : IIDSample P (gaussianReal 0 1)) {D : Set V}
    (hD : D ⊆ domain) (h0 : (0:V) ∈ D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    Consistent P m.estimate 0 := by
  obtain ⟨R,hR,hE⟩ := compact_exclusion s
  let K := domain ∩ Metric.closedBall (0:V) R
  have hK : IsCompact K := (isCompact_closedBall (0:V) R).of_isClosed_subset
    (domain_closed.inter Metric.isClosed_closedBall) inter_subset_right
  refine consistent_of_positive_excludes (K:=K) (slack:=fun _ _ ↦ 0) m
    ⟨1,one_pos,hE.mono (fun q hq ↦ ⟨hD hq.1,fun hb ↦ hq.2 ⟨hD hq.1,hb⟩⟩) le_rfl⟩
    ?_ (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) ?_
  · intro ε hε
    let A := K ∩ {q | ε ≤ dist q (0:V)}
    have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    obtain ⟨C,hC,hb⟩ := compact_logDensity_envelope R hR
    have h0A : (0:V) ∉ A := by simp [A,hε.not_ge]
    apply compact_excludes_of_continuous s hA inter_subset_left h0A
      (logDensity_measurable.comp (measurable_id.prodMk measurable_const))
      (logDensity_integrable truth_mem)
    · intro q _
      exact logDensity_measurable.comp (measurable_id.prodMk measurable_const)
    · intro q hq
      exact logDensity_integrable hq.1
    · intro x
      exact (logDensity_continuousOn x).mono inter_subset_left
    · intro q hq
      refine ⟨univ,fun x ↦ C*(1+x^2),isOpen_univ,mem_univ _,
        ((integrable_const 1).add (gaussian_power_integrable 2)).const_mul C,?_⟩
      exact ae_of_all _ fun x w hw ↦ (le_abs_self _).trans
        (hb x w hw.1.1 (by simpa [Metric.mem_closedBall,dist_zero_right] using hw.1.2))
    · intro q hq hne
      exact population_strict hq.1 hne
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hf
    apply hw
    refine ⟨hf.1,?_⟩
    unfold meanGap empiricalMean
    have h := mul_le_mul_of_nonneg_left (hf.2 h0) (by positivity : 0 ≤ (n:ℝ)⁻¹)
    unfold sampleLogLikelihood at h
    simp only [smul_eq_mul]
    linarith

theorem restricted_expansions (s : IIDSample P (gaussianReal 0 1)) {D : Set V}
    (hD : D ⊆ domain) :
    UniformExpansion P (localDomain D 0) (contrast s logDensity 0)
      information (normalizedScore s score) ∧
    RelativeExpansion P (localDomain D 0) (contrast s logDensity 0)
      information (normalizedScore s score) positiveInformation.curvature := by
  obtain ⟨hu,hr⟩ := joint_expansions s
  constructor
  · intro R ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hu R ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun _ ⟨h,hh,hR,he⟩ ↦ ⟨h,hD hh,hR,he⟩)
  · obtain ⟨r,hr0,hr⟩ := hr
    refine ⟨r,hr0,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hr
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun _ ⟨h,hh,hp,hR,he⟩ ↦ ⟨h,hD hh,hp,hR,he⟩)

theorem restricted_bounded (s : IIDSample P (gaussianReal 0 1)) {D : Set V}
    (hD : D ⊆ domain) (h0 : (0:V)∈D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    BoundedInProbability P (rootNError m.estimate 0) :=
  bounded_of_consistent h0 positiveInformation
    (boundedInProbability_of_limit (normalizedScore_clt s))
    (restricted_expansions s hD).2 m hm (restricted_consistent s hD h0 m hm)

theorem mle_limit (s : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity alternative m) :
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P) gaussianScoreLaw := by
  have he := restricted_expansions s alt_sub
  have hc := restricted_consistent s alt_sub alt_zero m hm
  have hl := Face.local_mle_limit alt_convex alt_zero positiveInformation
    (normalizedScore_clt s) he.1 he.2 m hm hc (fitted_contrast_measurable s m)
  refine ⟨hc,hl.1.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ ?_)⟩
  change argmax (C:=tangent alternative 0) isClosed_closure
    (zero_mem_tangent _ _ alt_zero) positiveInformation z = projected z
  have heq : tangent alternative (0:V)=tangent domain (0:V) := alt_tangent.trans tangent_eq.symm
  have ha := argmax_spec (C:=tangent alternative (0:V)) isClosed_closure (zero_mem_tangent _ _ alt_zero) positiveInformation z
  have hb := argmax_spec (C:=tangent domain (0:V)) isClosed_closure (zero_mem_tangent _ _ truth_mem) positiveInformation z
  rw [projected_eq z] at hb
  exact argmax_unique (tangent_convex _ _ alt_convex alt_zero) positiveInformation ha.1
    (heq.symm ▸ hb.1) ha.2 (heq.symm ▸ hb.2)

/-- Standard deviation, unlike ordinary t scale, has a regular Gaussian
limit at the face.  The transverse shift cancels in its derivative. -/
def sd (q : V) : ℝ := Real.exp (q 1)/Real.sqrt (1-2*q 2)

private theorem coordD (i : Fin 3) : HasFDerivAt (fun q : V ↦ q i) (innerSL ℝ (axis i)) (0:V) := by
  have he : (innerSL ℝ (axis i) : V →L[ℝ] ℝ) = PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i := by
    ext v
    exact axis_inner i v
  rw [he]
  exact (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).hasFDerivAt

theorem sd_hasFDerivAt :
    HasFDerivAt sd (innerSL ℝ (axis 1+axis 2)) (0:V) := by
  have harg := ((coordD 2).const_mul (2:ℝ)).const_sub 1
  have h0 : 1-2*(0:V) 2=1 := by simp
  have hs : HasDerivAt Real.sqrt (1/2) (1-2*(0:V) 2) := by
    rw [h0]
    simpa using (hasDerivAt_sqrt (by norm_num : (1:ℝ)≠0))
  have hsqrt := hs.comp_hasFDerivAt (0:V) harg
  have he := (coordD 1).exp
  have hi : HasDerivAt (fun x : ℝ ↦ x⁻¹) (-1) (Real.sqrt (1-2*(0:V) 2)) := by
    rw [h0,Real.sqrt_one]
    simpa using (hasDerivAt_inv (by norm_num : (1:ℝ)≠0))
  have hinv := hi.comp_hasFDerivAt (0:V) hsqrt
  have hh := he.mul hinv
  have hEq : sd = fun q : V ↦ Real.exp (q 1)*(Real.sqrt (1-2*q 2))⁻¹ := by
    funext q
    simp [sd,div_eq_mul_inv]
  rw [hEq]
  convert hh using 1
  case e'_11 => rfl
  case e'_12 =>
    apply ContinuousLinearMap.ext
    intro v
    simp [axis_inner,add_comm]

theorem sd_limit (s : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity alternative m) :
    TendstoInDistribution
      (fun (n:ℕ) ω ↦ Real.sqrt (n:ℝ)*(sd (m.estimate n ω)-1))
      atTop (fun z : V ↦ z 1/2) (fun _ ↦ P) gaussianScoreLaw := by
  have h := Reparam.delta_method sd_hasFDerivAt (show Measurable sd by unfold sd; fun_prop)
    (mle_limit s m hm).2
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun z ↦ ?_)
  · simp [rootNError,sd]
  · simp [Function.comp_def,innerSL_apply_apply,inner_add_left,axis_inner,projected]

theorem profile_lr (s : IIDSample P (gaussianReal 0 1)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity alternative m)
    (hf : MaximizesInProbability s logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood s logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw := by
  have hmeas (n : ℕ) (g : EstimatorSequence Ω V) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood s logDensity n ω (g.estimate n ω)) P := by
    unfold sampleLogLikelihood
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦ logDensity_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk (g.measurable_estimate n).aemeasurable)
  have hl := likelihood_ratio_limit alt_convex null_convex alt_zero null_zero positiveInformation
    (normalizedScore_clt s) (restricted_expansions s alt_sub).1 (restricted_expansions s null_sub).1
    m f hm hf (restricted_bounded s alt_sub alt_zero m hm)
    (restricted_bounded s null_sub null_zero f hf) (fun n ↦ (hmeas n m).sub (hmeas n f))
  have hv : 0 < ⟪axis 2,inverseScore (axis 2)⟫ := by
    rw [axis_inner]
    norm_num [inverseScore,axis]
  have hN : HasLaw (fun z : V ↦ ⟪axis 2,inverseScore z⟫ / Real.sqrt ⟪axis 2,inverseScore (axis 2)⟫)
      (gaussianReal 0 1) gaussianScoreLaw := by
    have h := gaussian_standardized_coordinate informationMatrix_posDef.posSemidef
      (v:=shapeAxis) (by
        rw [informationMatrix_operator,real_inner_comm,information_inner]
        norm_num [shapeAxis,axis])
    apply h.congr
    exact ae_of_all _ fun z ↦ by
      dsimp only
      have hshape : inverseScore (axis 2)=shapeAxis := by
        ext i
        fin_cases i <;> simp [inverseScore,shapeAxis,axis]
      have hI : information shapeAxis=axis 2 := hshape ▸ information_inverseScore (axis 2)
      rw [informationMatrix_operator,hI,hshape,real_inner_comm (axis 2) shapeAxis]
      congr 1
      rw [← hI,positiveInformation.symmetric,information_inverseScore,real_inner_comm]
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ alt_convex alt_zero) (tangent_convex _ _ null_convex null_zero)
    (zero_mem_tangent _ _ alt_zero) (zero_mem_tangent _ _ null_zero)
    positiveInformation alt_tangent null_tangent information_inverseScore
    (information_inverseScore (axis 2)) hv hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:V) informationMatrix).map
      (fun z : V ↦ 2*(criterion information z
        (argmax (C:=tangent null 0) isClosed_closure (zero_mem_tangent _ _ null_zero) positiveInformation z) -
        criterion information z
        (argmax (C:=tangent alternative 0) isClosed_closure (zero_mem_tangent _ _ alt_zero) positiveInformation z))) = FaceHessianCommon.chiBarLaw := hLaw.map_eq
  simpa only [id_eq,Measure.map_id,he] using hl.tendsto

/-- Exact face membership follows from the uniform gradient expansion,
tightness and the atomless efficient score, not from the atom in the
weak limit of the estimator. -/
theorem efficient_bridge {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity alternative m) :
    Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ efficientScoreStat sample n ω ≤ 0)})
      atTop (𝓝 0) :=
  efficient_bridge_of sample m alt_sub alt_convex (fun _ h0 h1 ↦ show _ ∧ _ from ⟨h0, h1⟩)
    hmax (mle_limit sample m hmax).2

theorem escape_probability (s : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity alternative m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2=0}) atTop (𝓝 (1/2)) :=
  StudentT.escape_probability (efficientScoreStat s) m (by norm_num)
    (efficientScoreStat_clt s) (efficient_bridge s m hm)

private theorem normalParamEquiv_alt (m η : ℝ) (p : V) :
    normalParamEquiv m η p ∈ alternative ↔ p ∈ alternative := by
  change (0 ≤ (normalTruth m η+normalJacobian (-η) p) 2 ∧
    (normalTruth m η+normalJacobian (-η) p) 2 < 1/2) ↔ _
  simp [PiLp.add_apply,jacobian_coord,normalTruth,alternative]

private theorem normalParamEquiv_null (m η : ℝ) (p : V) :
    normalParamEquiv m η p ∈ null ↔ p ∈ null := by
  change (normalTruth m η+normalJacobian (-η) p) 2 = 0 ↔ _
  simp [PiLp.add_apply,jacobian_coord,normalTruth,null]

/-- Normal truth of arbitrary location and SD. The inverse-df coordinate
does not change under the equivariance. -/
theorem mle_normal {m η : ℝ} (sample : IIDSample P (normalLaw m η))
    (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est) :
    Consistent P est.estimate (normalTruth m η) ∧
    TendstoInDistribution (rootNError est.estimate (normalTruth m η)) atTop
      (fun z ↦ normalJacobian (-η) (projected z)) (fun _ ↦ P) gaussianScoreLaw ∧
    Tendsto (fun n ↦ P {w | est.estimate n w 2=0}) atTop (𝓝 (1/2)) := by
  let s := standardSample sample
  let u := standardEstimator m η est
  have hu := standard_maximizes sample est (normalParamEquiv_alt m η) hm
  obtain ⟨hc,hl⟩ := mle_limit s u hu
  have hface := escape_probability s u hu
  have he (n : ℕ) (w : Ω) :
      normalTruth m η+normalJacobian (-η) (u.estimate n w) = est.estimate n w :=
    (normalParamEquiv m η).right_inv _
  have hco := Equivariance.consistent_affine (normalJacobian (-η)) (normalTruth m η) hc
  have hlo := Equivariance.affine_limit u.estimate (0:V) (fun n ↦ Real.sqrt (n:ℝ))
    (normalJacobian (-η)) (normalTruth m η) projected hl
  have hcoord (n : ℕ) (w : Ω) : u.estimate n w 2 = est.estimate n w 2 := rfl
  refine ⟨?_,?_,?_⟩
  · exact hco.congr (fun n ↦ ae_of_all _ fun w ↦ (he n w))
      (ae_of_all _ fun _ ↦ by simp)
  · refine hlo.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp only [rootNError,map_zero,add_zero,he]
  · simpa only [hcoord] using hface

theorem profile_lr_normal {m η : ℝ} (sample : IIDSample P (normalLaw m η))
    (est f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est)
    (hf : MaximizesInProbability sample logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw := by
  let s := standardSample sample
  let u := standardEstimator m η est
  let g := standardEstimator m η f
  have h := profile_lr s u g
    (standard_maximizes sample est (normalParamEquiv_alt m η) hm)
    (standard_maximizes sample f (normalParamEquiv_null m η) hf)
  refine h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have hs (q : V) : sampleLogLikelihood sample logDensity n w q =
      sampleLogLikelihood s logDensity n w (standardizeParameter m η q) -(n:ℝ)*η := by
    unfold sampleLogLikelihood
    have he : (∑ i∈Finset.range n,logDensity (sample.obs i w) q) =
        ∑ i∈Finset.range n,(logDensity (s.obs i w) (standardizeParameter m η q)-η) := by
      apply Finset.sum_congr rfl
      intro i hi
      exact logDensity_standardize m η (sample.obs i w) q
    rw [he,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  dsimp only
  rw [hs,hs]
  simp only [u,g,standardEstimator,sub_sub_sub_cancel_right]

/-- Every finite standardized Student competitor has a point in the seam
chart and every positive inverse-df point of that chart is such a competitor. -/
theorem reported_chart_covers {q : V} (hq : q∈alternative) (ht : 0<q 2) :
    StudentCommon.stdReport q∈StudentCommon.stdDomain ∧
    StudentCommon.stdChart (StudentCommon.stdReport q)=q := by
  have hh : q∈StudentCommon.regularDomain := ⟨ht,hq.2⟩
  exact ⟨StudentCommon.stdReport_mem hh,StudentCommon.stdChart_report hh⟩

theorem reported_chart_mem {p : V} (hp : p∈StudentCommon.stdDomain) :
    StudentCommon.stdChart p∈alternative ∧ 0<StudentCommon.stdChart p 2 := by
  have hh := StudentCommon.stdChart_mem hp
  exact ⟨⟨hh.1.le,hh.2⟩,hh.1⟩

end
end Asymptotics.StdNormalFace
end
