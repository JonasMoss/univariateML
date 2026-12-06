module

public import Asymptotics.Families.LeftPGWMeanHessian
public import Asymptotics.Families.LeftFeasibleTaylor
public import Asymptotics.Families.GammaFaceLimit
public import Asymptotics.LocScale.Model

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.LeftPGWCone
open LeftPGWHessian LeftPGWInformation LeftPGWMeanHessian Face
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "ν" => PGWGompertzFaceConfine.law (1,1,0)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem domain_convex : Convex ℝ domain := by
  have h : domain={p : V | 0<p 0} ∩ FaceHessianCommon.coordinateDomain 2 := rfl
  rw [h]
  exact ((convex_Ioi (0:ℝ)).linear_preimage (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 0).toLinearMap).inter
    (FaceHessianCommon.coordinateDomain_convex 2)

theorem ball_bounds {q : V} (hq : q∈Metric.closedBall truth (1/2)) :
    1/2≤q 0 ∧ q 0≤2 ∧ q 1≤1 ∧ q 2≤1 := by
  have H := Metric.mem_closedBall.mp hq
  rw [dist_eq_norm] at H
  have h (i : Fin 3) : |q i-truth i|≤1/2 := by
    have H' := (PiLp.norm_apply_le (q-truth) i).trans H
    simpa only [Real.norm_eq_abs,PiLp.sub_apply] using H'
  have h0 := abs_le.mp (h 0)
  have h1 := abs_le.mp (h 1)
  have h2 := abs_le.mp (h 2)
  simp [truth] at h0 h1 h2
  exact ⟨by linarith [h0.1],by linarith [h0.2],by linarith [h1.2],by linarith [h2.2]⟩

theorem ball_compact : IsCompact (domain∩Metric.closedBall truth (1/2)) := by
  have h : domain∩Metric.closedBall truth (1/2)=
      FaceHessianCommon.coordinateDomain 2∩Metric.closedBall truth (1/2) := by
    ext q
    constructor
    · exact fun h ↦ ⟨h.1.2,h.2⟩
    · intro h
      exact ⟨⟨(by norm_num : (0:ℝ)<1/2).trans_le (ball_bounds h.2).1,h.1⟩,h.2⟩
  rw [h]
  exact (isCompact_closedBall _ _).inter_left (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2))

theorem expansions (s : IIDSample P ν) :
    UniformExpansion P (localDomain domain truth) (contrast s L truth) (op information)
      (normalizedScore s (fun y ↦ score y truth)) ∧
    RelativeExpansion P (localDomain domain truth) (contrast s L truth) (op information)
      (normalizedScore s (fun y ↦ score y truth)) (matrixInformation information_posDef).curvature := by
  apply LeftFeasibleTaylor.joint_expansions domain_convex truth_mem (by norm_num : (0:ℝ)<1/2) ball_compact
    (fun y q hq ↦ L_deriv y hq.1) (fun y q hq ↦ score_deriv y hq.1)
    (fun y ↦ (hessian_continuousOn y).mono inter_subset_left)
    (fun q hq ↦ (hessian_continuous_y hq.1).measurable) envelope_integrable ?_ mean_hessian
    (matrixInformation information_posDef) s
  intro y q hq
  obtain ⟨h0,h1,h2,h3⟩ := ball_bounds hq.2
  exact envelope_bound y hq.1 h0 h1 h2 h3

noncomputable def physical (p : V) : PGW.Param := (p 0,exp (p 1),p 2)
noncomputable def vector (p : PGW.Param) : V := WithLp.toLp 2 ![p.1,log p.2.1,p.2.2]

theorem physical_measurable : Measurable physical := by unfold physical; fun_prop
theorem vector_measurable : Measurable vector := by unfold vector; fun_prop

theorem vector_physical (p : V) : vector (physical p)=p := by
  unfold vector physical
  simp only [log_exp]
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> rfl
theorem physical_vector {p : PGW.Param} (hp : p∈UnivariateML.PGWEnvelope.chartDomain) :
    physical (vector p)=p := by
  unfold physical vector
  change (p.1,exp (log p.2.1),p.2.2)=p
  rw [exp_log hp.2.1]
theorem physical_mem {p : V} (hp : p∈domain) :
    physical p∈UnivariateML.PGWEnvelope.chartDomain := ⟨hp.1,exp_pos _,hp.2⟩
theorem vector_mem {p : PGW.Param} (hp : p∈UnivariateML.PGWEnvelope.chartDomain) :
    vector p∈domain := ⟨hp.1,hp.2.2⟩

theorem vector_continuousAt : ContinuousAt vector (1,1,0) := by
  unfold vector
  have h : ContinuousAt (fun p : PGW.Param ↦ log p.2.1) (1,1,0) :=
    continuous_snd.fst.continuousAt.log (by norm_num)
  fun_prop

theorem mle_consistent (s : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L domain m) : Consistent P m.estimate truth := by
  let M : EstimatorSequence Ω PGW.Param := ⟨fun n w ↦ physical (m.estimate n w),
    fun n ↦ physical_measurable.comp (m.measurable_estimate n)⟩
  have hM : MaximizesInProbability s PGW.closedLog UnivariateML.PGWEnvelope.chartDomain M := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      refine ⟨physical_mem hgood.1,?_⟩
      intro q hq
      have H := hgood.2 (vector_mem hq)
      change sampleLogLikelihood s L n w (vector q)≤sampleLogLikelihood s L n w (m.estimate n w) at H
      unfold sampleLogLikelihood at H
      simp_rw [closed_eq (vector_mem hq),closed_eq hgood.1] at H
      change sampleLogLikelihood s PGW.closedLog n w q≤sampleLogLikelihood s PGW.closedLog n w (M.estimate n w)
      unfold sampleLogLikelihood M
      simp_rw [show (vector q 0,exp (vector q 1),vector q 2)=q from physical_vector hq] at H
      exact H)
  have H := PGWGompertzFaceConfine.mle_consistent standard_mem s M hM
  rw [Consistent,tendstoInMeasure_iff_dist] at H ⊢
  intro ε hε
  obtain ⟨δ,hδ,hB⟩ := Metric.continuousAt_iff.mp vector_continuousAt ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (H δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
    by_contra! h
    have hh := hB (not_le.mp (show ¬ δ≤dist (M.estimate n w) (1,1,0) from h))
    change dist (vector (physical (m.estimate n w))) (vector (1,1,0))<ε at hh
    rw [vector_physical] at hh
    have he : vector (1,1,0)=truth := by simp [vector,truth]
    rw [he] at hh
    exact hh.not_ge hw)

theorem L_measurable : Measurable (fun z : ℝ×V ↦ L z.1 z.2) := by
  have hq : Measurable Binet.logQuot := GammaFace.measurable_logQuot
  unfold L H x t z
  fun_prop

theorem tangent_eq :
    tangent domain truth=FaceHessianCommon.coordinateDomain 2 := by
  let C : Set V := FaceHessianCommon.coordinateDomain 2
  have hclosed : IsClosed C := isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)
  have hsub : (⋃ n,localDomain domain truth n)⊆C := by
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have H : 0≤(localMap truth n h) 2 := hn.2
    change 0≤0+(Face.scale n)⁻¹*h 2 at H
    exact (mul_nonneg_iff_of_pos_left (inv_pos.mpr (Face.scale_pos n))).mp (by simpa using H)
  unfold tangent
  refine le_antisymm (closure_minimal hsub hclosed) ?_
  intro h hh
  apply subset_closure
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  obtain ⟨n,hn⟩ := (hscale.eventually (eventually_gt_atTop (|h 0|+1))).exists
  refine mem_iUnion.mpr ⟨n,?_⟩
  change 0<1+(Face.scale n)⁻¹*h 0 ∧ 0≤0+(Face.scale n)⁻¹*h 2
  constructor
  · rw [inv_mul_eq_div,show 1+h 0/Face.scale n=(Face.scale n+h 0)/Face.scale n by field_simp [(Face.scale_pos n).ne']]
    exact div_pos (by linarith [neg_abs_le (h 0)]) (Face.scale_pos n)
  · simp only [zero_add]
    exact mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hh

/-- Standardized all-free PGW Gompertz face. The rate is root-n in
(b, log r, h=1/c), and the limit is the information-metric projection
of the unconstrained normal onto h≥0. -/
theorem cone_limit (s : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L domain m) :
    let I := matrixInformation information_posDef
    let b := argmax (C:=tangent domain truth) isClosed_closure (zero_mem_tangent domain truth truth_mem) I
    TendstoInDistribution (rootNError m.estimate truth) atTop
      (b ∘ (op information : V→V)) (fun _ ↦ P) (multivariateGaussian 0 information⁻¹) := by
  have hs := FaceHessianCommon.score_clt (p:=truth) (g:=score) scoreMoments s
  obtain ⟨hU,hR⟩ := expansions s
  have hmeas (n : ℕ) : AEMeasurable (fun w ↦ sampleLogLikelihood s L n w (m.estimate n w)-
      sampleLogLikelihood s L n w truth) P := by
    unfold sampleLogLikelihood
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ L_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)).sub
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ L_measurable.comp_aemeasurable
        ((s.law i).aemeasurable.prodMk aemeasurable_const))
  exact (Face.local_mle_limit domain_convex truth_mem (matrixInformation information_posDef)
    hs hU hR m hm (mle_consistent s m hm) hmeas).1

#print axioms cone_limit

/-- The standardizing affine transformation of log observations. -/
noncomputable def standardize (b r y : ℝ) := b*y+log r

theorem standardize_law {b r : ℝ} (hb : 0<b) (hr : 0<r) :
    (PGWGompertzFaceConfine.law (b,r,0)).map (standardize b r)=ν := by
  have hdom : (b,r,0)∈UnivariateML.PGWEnvelope.chartDomain := ⟨hb,hr,le_rfl⟩
  letI := PGWGompertzFaceConfine.law_probability hdom
  let g (y : ℝ) := -PGW.closedLog y (1,1,0)
  let p : EuclideanSpace ℝ (Fin 2) := WithLp.toLp 2 ![-log r/b,b⁻¹]
  have hp : p∈LocScale.domain := inv_pos.mpr hb
  have he (y : ℝ) : ((y-p 0)/p 1)=standardize b r y := by
    change (y-(-log r/b))/b⁻¹=_
    unfold standardize
    field_simp
    ring
  have hL (y : ℝ) : PGW.closedLog y (b,r,0)=LocScale.logDensity g y p := by
    rw [PGW.closedLog_zero rfl hdom,LocScale.logDensity,he]
    unfold g standardize
    rw [LeftPGWScore.standard_log,exp_add,exp_log hr]
    change log b+log r+b*y+UnivariateML.PGWEnvelope.loss (r*exp (b*y))=
      -log b⁻¹-(-(b*y+log r+exp (b*y)*r+1-exp (exp (b*y)*r)))
    rw [log_inv]
    unfold UnivariateML.PGWEnvelope.loss
    ring_nf
  have hν : PGWGompertzFaceConfine.law (b,r,0)=LocScale.law g p := by
    unfold PGWGompertzFaceConfine.law LocScale.law
    simp_rw [hL]
  have hg : Continuous g := (PGW.closedLog_continuous standard_mem).neg
  have hmap : Measurable (standardize b r) := by unfold standardize; fun_prop
  ext A hA
  apply (ENNReal.toReal_eq_toReal_iff' (measure_ne_top _ _) (measure_ne_top _ _)).mp
  rw [← measureReal_def,← measureReal_def,← integral_indicator_one hA,← integral_indicator_one hA]
  change (∫ x, A.indicator (fun _ : ℝ ↦ (1:ℝ)) x ∂((PGWGompertzFaceConfine.law (b,r,0)).map (standardize b r)))=_
  rw [integral_map hmap.aemeasurable (measurable_const.indicator hA).aestronglyMeasurable,hν]
  simp_rw [← he]
  rw [LocScale.integral_standardized hp hg,PGWGompertzFaceConfine.law,
    integral_withDensity_eq_integral_toReal_smul
      (PGW.closedLog_continuous standard_mem).measurable.exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp [g,ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
  rfl

noncomputable def normalize (b r : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![p 0/b,p 1-(p 0/b)*log r,p 2]

noncomputable def denormalize (b r : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![b*p 0,p 1+p 0*log r,p 2]

theorem normalize_measurable (b r : ℝ) : Measurable (normalize b r) := by unfold normalize; fun_prop
theorem normalize_mem {b r : ℝ} (hb : 0<b) {p : V} (hp : p∈domain) :
    normalize b r p∈domain := ⟨div_pos hp.1 hb,hp.2⟩
theorem denormalize_mem {b r : ℝ} (hb : 0<b) {p : V} (hp : p∈domain) :
    denormalize b r p∈domain := ⟨mul_pos hb hp.1,hp.2⟩
theorem normalize_back {b r : ℝ} (hb : 0<b) (p : V) :
    normalize b r (denormalize b r p)=p := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · change b*p 0/b=p 0; field_simp
  · change p 1+p 0*log r-b*p 0/b*log r=p 1; field_simp; ring
  · rfl

theorem normalize_logDensity {b r : ℝ} (hb : 0<b) (y : ℝ) {p : V} (hp : p∈domain) :
    L y p=L (standardize b r y) (normalize b r p)+log b := by
  have hz : z (standardize b r y) (normalize b r p)=z y p := by
    unfold z standardize normalize
    change p 1-p 0/b*log r+p 0/b*(b*y+log r)=p 1+p 0*y
    field_simp
    ring
  have hh : H (standardize b r y) (normalize b r p)=H y p := by
    unfold H x t
    rw [hz]
    rfl
  unfold L
  rw [hz,hh]
  change _=log (p 0/b)+z y p+(1-p 2)*H y p+1-exp (H y p)+log b
  rw [log_div hp.1.ne' hb.ne']
  ring

noncomputable def normalizedSample {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0))) : IIDSample P ν := by
  let f := standardize b r
  have hf : Measurable f := by unfold f standardize; fun_prop
  refine ⟨fun i w ↦ f (s.obs i w),s.independent.comp (fun _ ↦ f) (fun _ ↦ hf),?_⟩
  intro i
  exact ⟨hf.comp_aemeasurable (s.law i).aemeasurable,by
    change P.map (f ∘ s.obs i)=_
    rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable (s.law i).aemeasurable,
      (s.law i).map_eq,standardize_law hb hr]⟩

theorem normalize_max {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0)))
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s L domain m) :
    MaximizesInProbability (normalizedSample hb hr s) L domain
      ⟨fun n w ↦ normalize b r (m.estimate n w),fun n ↦ (normalize_measurable b r).comp (m.measurable_estimate n)⟩ := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
    apply hw
    refine ⟨normalize_mem hb hgood.1,?_⟩
    intro q hq
    have H := hgood.2 (denormalize_mem (r:=r) hb hq)
    change sampleLogLikelihood s L n w (denormalize b r q)≤sampleLogLikelihood s L n w (m.estimate n w) at H
    unfold sampleLogLikelihood at H
    simp_rw [normalize_logDensity (r:=r) hb _ (denormalize_mem (r:=r) hb hq),normalize_logDensity (r:=r) hb _ hgood.1,normalize_back (r:=r) hb,
      Finset.sum_add_distrib,Finset.sum_const] at H
    change (∑ i∈Finset.range n,L (standardize b r (s.obs i w)) q)≤
      ∑ i∈Finset.range n,L (standardize b r (s.obs i w)) (normalize b r (m.estimate n w))
    linarith)

/-- All Gompertz truths, in normalized reported coordinates
(b/b₀, log r−(b/b₀)log r₀, h). -/
theorem normalized_cone_limit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0)))
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s L domain m) :
    let I := matrixInformation information_posDef
    let a := argmax (C:=tangent domain truth) isClosed_closure (zero_mem_tangent domain truth truth_mem) I
    TendstoInDistribution (rootNError (fun n w ↦ normalize b r (m.estimate n w)) truth) atTop
      (a ∘ (op information : V→V)) (fun _ ↦ P) (multivariateGaussian 0 information⁻¹) :=
  cone_limit (normalizedSample hb hr s) _ (normalize_max hb hr s m hm)

#print axioms normalized_cone_limit
end Asymptotics.LeftPGWCone
