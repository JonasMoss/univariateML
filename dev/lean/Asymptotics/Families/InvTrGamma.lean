module

public import Asymptotics.Families.TrGammaLocal
public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Inverse transformed gamma by reflected log data and reciprocal scale -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.InvTrGamma

noncomputable section

abbrev Parameter := TrGamma.Parameter
def domain : Set Parameter := TrGamma.domain

def flip (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![p 0,p 1,(p 2)⁻¹]

theorem flip_flip (p : Parameter) : flip (flip p) = p := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · rfl
  · exact inv_inv _

theorem flip_mem {p : Parameter} (hp : p ∈ domain) : flip p ∈ TrGamma.domain :=
  ⟨hp.1,hp.2.1,inv_pos.mpr hp.2.2⟩

theorem flip_mem_iff {p : Parameter} : flip p ∈ domain ↔ p ∈ domain := by
  constructor
  · intro hp
    have h := flip_mem hp
    rw [flip_flip] at h
    exact h
  · exact flip_mem

theorem measurable_flip : Measurable flip := by
  unfold flip
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> fun_prop

theorem continuousOn_flip : ContinuousOn flip domain := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact (PiLp.continuous_apply 2 _ 0).continuousOn
  · exact (PiLp.continuous_apply 2 _ 1).continuousOn
  · exact (PiLp.continuous_apply 2 _ 2).continuousOn.inv₀ (fun p hp ↦ hp.2.2.ne')

def logDensity (y : ℝ) (p : Parameter) : ℝ :=
  Real.log (p 1)-Real.log (Real.Gamma (p 0))-
    UnivariateML.TransformedGamma.loss (p 0) (p 1*(Real.log (p 2)-y))

theorem logDensity_eq_flip (y : ℝ) (p : Parameter) :
    logDensity y p = TrGamma.logDensity (-y) (flip p) := by
  unfold logDensity TrGamma.logDensity UnivariateML.TransformedGamma.loss
  change _ = Real.log (p 1)-Real.log (Real.Gamma (p 0))-
    (Real.exp (p 1*(-y-Real.log (p 2)⁻¹))-p 0*(p 1*(-y-Real.log (p 2)⁻¹)))
  rw [Real.log_inv]
  ring_nf

def law (p : Parameter) : Measure ℝ := (TrGamma.law (flip p)).map (fun y ↦ -y)

theorem law_map_neg (p : Parameter) :
    (law p).map (fun y ↦ -y) = TrGamma.law (flip p) := by
  rw [law,Measure.map_map (by fun_prop) (by fun_prop)]
  simp

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  let := TrGamma.law_isProbabilityMeasure (flip_mem hp)
  exact (Measure.isProbabilityMeasure_map_iff (by fun_prop)).mpr inferInstance

def jacobian (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  !![1,0,0;0,1,0;0,0,-((p 2)^2)⁻¹]

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

theorem hasFDerivAt_flip {p : Parameter} (hp : p ∈ domain) :
    HasFDerivAt flip (op (jacobian p)) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (pr 0).hasFDerivAt.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change v 0 = (op (jacobian p) v) 0
    rw [show (op (jacobian p) v) 0 = (jacobian p *ᵥ v.ofLp) 0 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three]
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (pr 1).hasFDerivAt.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change v 1 = (op (jacobian p) v) 1
    rw [show (op (jacobian p) v) 1 = (jacobian p *ᵥ v.ofLp) 1 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three]
  · apply HasFDerivAt.hasFDerivWithinAt
    have hd := (hasDerivAt_inv hp.2.2.ne').comp_hasFDerivAt p (pr 2).hasFDerivAt
    refine hd.congr_fderiv ?_
    apply ContinuousLinearMap.ext
    intro v
    change _ = (op (jacobian p) v) 2
    rw [show (op (jacobian p) v) 2 = (jacobian p *ᵥ v.ofLp) 2 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_three,smul_apply]

theorem jacobian_mul_flip {p : Parameter} (hp : p ∈ domain) :
    jacobian p * jacobian (flip p) = 1 := by
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp [jacobian,Matrix.mul_apply,Fin.sum_univ_three,flip];
    field_simp [hp.2.2.ne']

theorem jacobian_isUnit {p : Parameter} (hp : p ∈ domain) : IsUnit (jacobian p) := by
  refine ⟨⟨jacobian p,jacobian (flip p),jacobian_mul_flip hp,?_⟩,rfl⟩
  simpa only [flip_flip] using jacobian_mul_flip (flip_mem hp)

def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  Reparam.targetInformation (jacobian (flip p)) (TrGamma.information (flip p))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def reflectedSample {p : Parameter} (sample : IIDSample P (law p)) :
    IIDSample P (TrGamma.law (flip p)) where
  obs i := (fun y : ℝ ↦ -y) ∘ sample.obs i
  independent := sample.independent.comp (fun _ y ↦ -y) (fun _ ↦ by fun_prop)
  law i := by
    have h := (sample.mapObservations (e := fun y : ℝ ↦ -y) (by fun_prop)).law i
    change HasLaw ((fun y : ℝ ↦ -y) ∘ sample.obs i) ((law p).map (fun y ↦ -y)) P at h
    rw [law_map_neg] at h
    exact h

def flippedEstimator (m : EstimatorSequence Ω Parameter) : EstimatorSequence Ω Parameter where
  estimate n := flip ∘ m.estimate n
  measurable_estimate n := measurable_flip.comp (m.measurable_estimate n)

theorem reflectedSample_obs {p : Parameter} (sample : IIDSample P (law p)) (i : ℕ) (ω : Ω) :
    (reflectedSample sample).obs i ω = -sample.obs i ω := rfl

theorem sampleLogLikelihood_eq {p : Parameter} (sample : IIDSample P (law p))
    (n : ℕ) (ω : Ω) (q : Parameter) :
    sampleLogLikelihood sample logDensity n ω q =
      sampleLogLikelihood (reflectedSample sample) TrGamma.logDensity n ω (flip q) := by
  unfold sampleLogLikelihood
  simp_rw [reflectedSample_obs,← logDensity_eq_flip]

theorem maximizes_transfer {p : Parameter} (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    MaximizesInProbability (reflectedSample sample) TrGamma.logDensity TrGamma.domain (flippedEstimator m) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨flip_mem hf.1,?_⟩
  intro q hq
  have h := hf.2 (flip_mem hq)
  change sampleLogLikelihood sample logDensity n ω (flip q) ≤
    sampleLogLikelihood sample logDensity n ω (m.estimate n ω) at h
  rw [sampleLogLikelihood_eq, sampleLogLikelihood_eq, flip_flip] at h
  exact h

theorem meanGap_eq {p : Parameter} (sample : IIDSample P (law p)) (n : ℕ)
    (ω : Ω) (q : Parameter) :
    meanGap sample logDensity p n ω q =
      meanGap (reflectedSample sample) TrGamma.logDensity (flip p) n ω (flip q) := by
  unfold meanGap empiricalMean
  simp_rw [reflectedSample_obs,← logDensity_eq_flip]

/-- The compact confinement set and the positive exclusion margin transfer
over the full reported-coordinate fit domain. -/
theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ K) δ := by
  obtain ⟨K,hK,hKD,δ,hδ,G,hG,hE⟩ := TrGamma.confine (flip_mem hp) (reflectedSample sample)
  refine ⟨flip '' K,hK.image_of_continuousOn (continuousOn_flip.mono hKD),?_,δ,hδ,G,hG,?_⟩
  · rintro q ⟨r,hr,rfl⟩
    exact flip_mem (hKD hr)
  · intro n ω hw q hq
    rw [meanGap_eq]
    apply hE n ω hw (flip q)
    refine ⟨flip_mem hq.1,?_⟩
    intro hr
    exact hq.2 ⟨flip q,hr,flip_flip q⟩

theorem compact_excludes [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {K A : Set Parameter}
    (hK : IsCompact K) (hKD : K ⊆ domain) (hA : IsCompact A) (hAK : A ⊆ K)
    (hpA : p ∉ A) : ∃ δ > 0, Excludes P (meanGap sample logDensity p) A δ := by
  have hK' := hK.image_of_continuousOn (continuousOn_flip.mono hKD)
  have hA' := hA.image_of_continuousOn (continuousOn_flip.mono (hAK.trans hKD))
  have hK'D : flip '' K ⊆ TrGamma.domain := by
    rintro q ⟨r,hr,rfl⟩
    exact flip_mem (hKD hr)
  have hpA' : flip p ∉ flip '' A := by
    rintro ⟨q,hq,he⟩
    have hh := congrArg flip he
    rw [flip_flip,flip_flip] at hh
    exact hpA (hh ▸ hq)
  obtain ⟨δ,hδ,G,hG,hE⟩ := TrGamma.compact_excludes (flip_mem hp)
    (reflectedSample sample) hK' hK'D hA' (image_mono hAK) hpA'
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n ω hw q hq
  rw [meanGap_eq]
  exact hE n ω hw (flip q) (mem_image_of_mem _ hq)

theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKD,hE⟩ := confine hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  intro ε hε
  apply compact_excludes hp sample hK hKD
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh


theorem jacobian_inv_flip {p : Parameter} (hp : p ∈ domain) :
    (jacobian (flip p))⁻¹ = jacobian p := Matrix.inv_eq_left_inv (jacobian_mul_flip hp)

theorem information_eq {p : Parameter} (hp : p ∈ domain) :
    information p = (jacobian p)ᵀ * TrGamma.information (flip p) * jacobian p := by
  unfold information Reparam.targetInformation
  rw [jacobian_inv_flip hp]

theorem information_posDef {p : Parameter} (hp : p ∈ domain) : (information p).PosDef := by
  rw [information_eq hp]
  exact (Matrix.IsUnit.posDef_star_left_conjugate_iff (jacobian_isUnit hp)).mpr
    (TrGamma.information_posDef (flip_mem hp))

def score (y : ℝ) (p : Parameter) : Parameter :=
  (op (jacobian p)).adjoint (TrGamma.score (-y) (flip p))

theorem fisher_information {p : Parameter} (hp : p ∈ domain) :
    (∀ y, HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p) ∧
      ∀ v, Var[fun y ↦ ⟪score y p,v⟫_ℝ; law p] = ⟪v,op (information p) v⟫_ℝ := by
  let A := jacobian (flip p)
  have hψ : HasFDerivAt flip (op A⁻¹) p := by
    rw [show A⁻¹ = jacobian p from jacobian_inv_flip hp]
    exact hasFDerivAt_flip hp
  have hData : MeasurePreserving (fun y : ℝ ↦ -y) (law p) (TrGamma.law (flip p)) :=
    ⟨by fun_prop,law_map_neg p⟩
  have hv (v : Parameter) :
      Var[fun y ↦ ⟪TrGamma.score (-y) (flip p),v⟫_ℝ; law p] =
        ⟪v,op (TrGamma.information (flip p)) v⟫_ℝ := by
    rw [hData.variance_fun_comp (((TrGamma.continuous_score (flip p)).inner
      continuous_const).measurable.aemeasurable),
      TrGamma.score_variance (flip_mem hp),real_inner_comm]
  obtain ⟨hder,hvar⟩ := Reparam.fisher_chain_rule
    (L := fun y q ↦ TrGamma.logDensity (-y) q)
    (score := fun y ↦ TrGamma.score (-y) (flip p))
    (ν := law p) (I := TrGamma.information (flip p)) hψ
    (fun y ↦ TrGamma.hasFDerivAt_logDensity (flip_mem hp) (-y)) hv
  constructor
  · intro y
    have hh := hder y
    rw [show A⁻¹ = jacobian p from jacobian_inv_flip hp] at hh
    rw [show logDensity y = (fun q ↦ TrGamma.logDensity (-y) q) ∘ flip from funext (logDensity_eq_flip y)]
    exact hh
  · intro v
    have hh := hvar v
    rw [show A⁻¹ = jacobian p from jacobian_inv_flip hp] at hh
    exact hh


theorem score_projection_eq {p : Parameter} (y : ℝ) (v : Parameter) :
    ⟪score y p,v⟫_ℝ = ⟪TrGamma.score (-y) (flip p),op (jacobian p) v⟫_ℝ := by
  unfold score
  rw [ContinuousLinearMap.adjoint_inner_left]

theorem continuous_score (p : Parameter) : Continuous (fun y ↦ score y p) :=
  (op (jacobian p)).adjoint.continuous.comp
    ((TrGamma.continuous_score (flip p)).comp continuous_neg)

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p) := by
  let := law_isProbabilityMeasure hp
  let f : ℝ ≃ᵐ ℝ := MeasurableEquiv.neg ℝ
  have hData : MeasurePreserving f (law p) (TrGamma.law (flip p)) :=
    ⟨f.measurable,law_map_neg p⟩
  refine ⟨information_posDef hp,(continuous_score p).measurable,?_,?_,?_⟩
  · intro v
    simp_rw [score_projection_eq]
    exact (TrGamma.score_projection_memLp (flip_mem hp) (op (jacobian p) v)).comp_measurePreserving hData
  · intro v
    simp_rw [score_projection_eq]
    change (∫ y, ⟪TrGamma.score (f y) (flip p),op (jacobian p) v⟫_ℝ ∂law p) = 0
    rw [hData.integral_comp' (fun y ↦ ⟪TrGamma.score y (flip p),op (jacobian p) v⟫_ℝ)]
    exact TrGamma.score_mean (flip_mem hp) _
  · intro v
    rw [(fisher_information hp).2 v,real_inner_comm]

theorem inverse_information_score_clt [IsProbabilityMeasure P] {p : Parameter}
    (hp : p ∈ domain) (sample : IIDSample P (law p)) :
    TendstoInDistribution
      (fun n ω ↦ op (information p)⁻¹ (normalizedScore sample (fun y ↦ score y p) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information p)⁻¹) :=
  (scoreMoments hp).inverse_information_clt sample

theorem mean_logDensity_eq_logLik {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (p : Parameter) :
    (∑ i, logDensity (Real.log (x i)) p) / n =
      UnivariateML.InverseTransformedGamma.logLik x (p 0) (p 1) (p 2) +
      UnivariateML.Gamma.avgLog x := by
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  unfold logDensity UnivariateML.InverseTransformedGamma.logLik UnivariateML.Gamma.avg
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
    nsmul_eq_mul]
  field_simp
  ring


/-- The reciprocal-scale delta method transfers the entire exact-MLE limit. -/
theorem mle_limit [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have h := TrGamma.mle_limit (flip_mem hp) (reflectedSample sample) (flippedEstimator m)
    (maximizes_transfer sample m hmax)
  have he := Reparam.efficient_map (hasFDerivAt_flip (flip_mem hp)) measurable_flip
    (jacobian_isUnit (flip_mem hp)) h.2
  have heq : (fun n ↦ flip ∘ (flippedEstimator m).estimate n) = m.estimate := by
    funext n ω
    exact flip_flip _
  rw [heq,flip_flip] at he
  exact ⟨consistent_of_rootN_limit he.2,he⟩

end

end Asymptotics.InvTrGamma
