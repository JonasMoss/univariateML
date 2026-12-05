module

public import Asymptotics.Families.GenBetaFreeNuisance
public import Asymptotics.Families.NSBetaMixedScores
import all Asymptotics.Families.Beta
import all Asymptotics.Edge.General
import all Asymptotics.Endpoint.TriangCharacteristic

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GenBetaPoweredNuisance

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaConditionalTransfer
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def distance (c y : ℝ) := -log (1-y)/c

theorem distance_measurable (c : ℝ) : Measurable (distance c) := by unfold distance; fun_prop

theorem distance_transform {c : ℝ} (hc : 0<c) (x : ℝ) :
    distance c (transform c x)=x := by
  unfold distance transform
  rw [show 1-(1-exp (-(c*x)))=exp (-(c*x)) by ring,log_exp,neg_neg]
  field_simp [hc.ne']

theorem transform_distance {c : ℝ} (hc : 0<c) {y : ℝ} (hy : y<1) :
    transform c (distance c y)=y := by
  unfold transform distance
  rw [show -(c*(-log (1-y)/c))=log (1-y) by field_simp [hc.ne'],exp_log (sub_pos.mpr hy)]
  ring

theorem distance_pos {c y : ℝ} (hc : 0<c) (hy : y∈Ioo (0:ℝ) 1) :
    0<distance c y := div_pos (neg_pos.mpr (log_neg (by linarith [hy.2]) (by linarith [hy.1]))) hc

theorem distance_map {p : V} (hp : p∈positiveDomain) :
    (betaMeasure (p 2) (p 1)).map (distance (p 0))=physicalLaw 0 p := by
  rw [← GenBetaEdge.powered_distance_law hp,Measure.map_map (distance_measurable _) (by fun_prop)]
  have he : distance (p 0) ∘ transform (p 0)=id := funext (distance_transform hp.1)
  change (physicalLaw 0 p).map (distance (p 0) ∘ transform (p 0))=_
  rw [he,Measure.map_id]

noncomputable def poweredInfluence (p : V) (e : Fin k ↪ Fin 3) (y : ℝ) :=
  influence p e (distance (p 0) y)

theorem poweredInfluence_measurable {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3) :
    Measurable (poweredInfluence p e) :=
  (influence_measurable hp e).comp (distance_measurable _)

theorem poweredInfluence_memLp {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3) :
    MemLp (poweredInfluence p e) 2 (betaMeasure (p 2) (p 1)) := by
  have H := influence_memLp hp e
  rw [← distance_map hp.1,memLp_map_measure_iff (influence_measurable hp e).aestronglyMeasurable
    (distance_measurable _).aemeasurable] at H
  exact H

theorem normalized_powered_eq {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) (n : ℕ) (w : Ω) :
    normalizedScore (GenBetaEdge.poweredSample hp.1 s) (poweredInfluence p e) n w=
      normalizedScore s (influence p e) n w := by
  unfold normalizedScore poweredInfluence
  simp_rw [GenBetaEdge.poweredSample_obs]
  change (sqrt (n:ℝ))⁻¹ • (∑ i ∈ Finset.range n,influence p e
    (distance (p 0) (transform (p 0) (s.obs i w)))) =_
  simp only [distance_transform hp.1.1]

theorem poweredInfluence_clt {p : V} (hp : p∈GenBetaPowerLocal.domain) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (normalizedScore (GenBetaEdge.poweredSample hp.1 s) (poweredInfluence p e))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (freeInformation p e)⁻¹) := by
  apply (influence_clt hp e s).congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ (normalized_powered_eq hp e s n w).symm

/-- The held-power endpoint oracle has a product limit with the full
free-power regular block, not merely with beta shape scores. -/
theorem fractional_oracle_limit {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : 1<p 2) (ha2 : p 2<2) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    TendstoInDistribution (fun n w ↦
      (NSBetaEdge.widthStatistic (GenBetaEdge.poweredSample hp.1 s)
        (NSBetaFractionalClearance.rate (p 2) (p 1)) n w,normalizedScore s (influence p e) n w))
      atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 2)))
  have H := NSBetaMixedScores.fractional_fit_score_joint ha ha2 hp.1.2.1
    (GenBetaEdge.poweredSample hp.1 s) (poweredInfluence p e)
    (poweredInfluence_measurable hp e) (poweredInfluence_memLp hp e) (poweredInfluence_clt hp e s)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ Prod.ext rfl (normalized_powered_eq hp e s n w)


/-- Every fixed GenBeta nuisance score is integrable even under the
beta law with the upper exponent reduced by one. This verifies the
cross moment used for critical independence. -/
theorem score_integrable_shifted {p : V} (hp : p∈positiveDomain)
    {a b : ℝ} (ha : 0<a) (hb : 0<b) (v : V) :
    Integrable (fun y ↦ ⟪nuisanceScore p (distance (p 0) y),v⟫)
      (betaMeasure a b) := by
  let ν := betaMeasure a b
  let := isProbabilityMeasureBeta ha hb
  have hlog : Integrable log ν := by
    have H := (Beta.directional_partition_moments (p:=(a,b)) ⟨ha,hb⟩ (1,0)).1.integrable (by norm_num)
    convert H using 1
    funext x
    simp [Beta.directionStatistic]
  have hlog' : Integrable (fun y : ℝ ↦ log (1-y)) ν := by
    have H := (Beta.directional_partition_moments (p:=(a,b)) ⟨ha,hb⟩ (0,1)).1.integrable (by norm_num)
    convert H using 1
    funext x
    simp [Beta.directionStatistic]
  have hDist : Integrable (distance (p 0)) ν := by
    unfold distance
    exact hlog'.neg.div_const _
  have hR : Integrable (fun y ↦ Kumar.r (p 0) (log (distance (p 0) y))) ν := by
    refine ⟨?_,HasFiniteIntegral.of_bounded (C:=(p 0)⁻¹) ?_⟩
    · have hm : Measurable (fun z : ℝ ↦ Kumar.r (p 0) z) := by unfold Kumar.r Kumar.base; fun_prop
      exact (hm.comp (measurable_log.comp (distance_measurable _))).aestronglyMeasurable
    · apply ae_of_all
      intro y
      rw [Real.norm_of_nonneg (Kumar.r_nonneg hp.1 _)]
      exact Kumar.r_le hp.1 _
  have hsupport := Beta.beta_ae_interior a b
  have h0 : Integrable (fun y ↦ nuisanceScore p (distance (p 0) y) 0) ν := by
    apply (((integrable_const ((p 0)⁻¹)).sub (hDist.const_mul (p 1))).add (hR.const_mul (p 2-1))).congr
    filter_upwards [hsupport] with y hy
    simp [nuisanceScore,score,exp_log (distance_pos hp.1 hy),mul_comm]
  have h1 : Integrable (fun y ↦ nuisanceScore p (distance (p 0) y) 1) ν := by
    apply ((integrable_const (TrGamma.psi (p 1+p 2)-TrGamma.psi (p 1))).sub (hDist.const_mul (p 0))).congr
    filter_upwards [hsupport] with y hy
    simp [nuisanceScore,score,exp_log (distance_pos hp.1 hy),mul_comm]
  have h2 : Integrable (fun y ↦ nuisanceScore p (distance (p 0) y) 2) ν := by
    apply ((integrable_const (TrGamma.psi (p 1+p 2)-TrGamma.psi (p 2))).add hlog).congr
    filter_upwards [hsupport] with y hy
    have hd : 0<distance (p 0) y := distance_pos hp.1 hy
    have he : Kumar.base (p 0) (log (distance (p 0) y))=y := by
      unfold Kumar.base
      rw [exp_log hd]
      exact transform_distance hp.1 hy.2
    simp [nuisanceScore,score,he]
  have H := ((h0.mul_const (v 0)).add (h1.mul_const (v 1))).add (h2.mul_const (v 2))
  convert H using 1
  funext y
  simp [PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply]
  ring

theorem critical_cross_integrable {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : p 2=2) (e : Fin k ↪ Fin 3) (v : F) :
    Integrable (fun y ↦ |y⁻¹-(p 2+p 1-1)/(p 2-1)| * |⟪poweredInfluence p e y,v⟫|)
      (betaMeasure (p 2) (p 1)) := by
  let ν := betaMeasure (p 2) (p 1)
  let ν' := betaMeasure (p 2-1) (p 1)
  have ha1 : 1<p 2 := by linarith
  let A := Held.includeCoordinates e
  let B := op (freeInformation p e)⁻¹
  let f (d : ℝ) := ⟪poweredInfluence p e d,v⟫_ℝ
  have hf : Measurable f := continuous_inner.measurable.comp ((poweredInfluence_measurable hp e).prodMk measurable_const)
  have he (d : ℝ) : f d=⟪nuisanceScore p (distance (p 0) d),A (B.adjoint v)⟫ := by
    unfold f poweredInfluence influence freeScore
    rw [← ContinuousLinearMap.adjoint_inner_right,ContinuousLinearMap.adjoint_inner_left]
  have hi : Integrable f ν := by convert score_integrable_shifted hp.1 hp.1.2.2 hp.1.2.1 (A (B.adjoint v)) using 1; exact funext he
  have hi' : Integrable f ν' := by convert score_integrable_shifted hp.1 (a:=p 2-1) (by linarith) hp.1.2.1 (A (B.adjoint v)) using 1; exact funext he
  have hW := (NSBetaMixedScores.inverse_weighted_integrable ha1 hp.1.2.1 hf hi').abs
  have hI := hW.add (hi.abs.const_mul |(p 2+p 1-1)/(p 2-1)|)
  have hG : Measurable (fun d : ℝ ↦ |d⁻¹-(p 2+p 1-1)/(p 2-1)|) := continuous_abs.measurable.comp (measurable_id.inv.sub_const _)
  apply hI.mono' ((hG.mul (continuous_abs.measurable.comp hf)).aestronglyMeasurable)
  exact ae_of_all _ fun d ↦ by
    change ‖|d⁻¹-(p 2+p 1-1)/(p 2-1)| * |f d|‖≤|d⁻¹*f d|+|(p 2+p 1-1)/(p 2-1)| * |f d|
    rw [Real.norm_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _))]
    rw [abs_mul]
    calc
      _ ≤ (|d⁻¹|+|(p 2+p 1-1)/(p 2-1)|)* |f d| :=
        mul_le_mul_of_nonneg_right (abs_sub _ _) (abs_nonneg _)
      _ = _ := by ring


theorem critical_score_joint {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2=2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (fun n w ↦
      ((∑ i ∈ Finset.range n,(((GenBetaEdge.poweredSample hp.1 s).obs i w)⁻¹-(p 2+p 1-1)/(p 2-1)))/Endpoint.criticalRate n,
        normalizedScore s (influence p e) n w)) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (NSBetaEdge.coefficient (p 2) (p 1)/2).toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let bs := GenBetaEdge.poweredSample hp.1 s
  let ν := betaMeasure (p 2) (p 1)
  have ha' : 0<p 2 := by linarith
  let := isProbabilityMeasureBeta ha' hp.1.2.1
  let f (d : ℝ) := d⁻¹-(p 2+p 1-1)/(p 2-1)
  have hf : Measurable f := by unfold f; fun_prop
  have hE := NSBetaEdge.edge ha' hp.1.2.1
  have he : Edge.EdgeLaw ν (NSBetaEdge.coefficient (p 2) (p 1)/2) 2 := by
    simpa only [ν,ha] using hE.1
  have hD : Edge.EdgeDensity ν (NSBetaEdge.coefficient (p 2) (p 1)/2) 2 (betaPDFReal (p 2) (p 1)) := by
    simpa only [ν,ha] using hE.2
  have hi := Edge.inverse_moment_integrable he hD 1 (by norm_num)
  simp only [pow_one] at hi
  have hfi : Integrable f ν := hi.sub (integrable_const _)
  have hcross (v : F) : Integrable (fun d ↦ |f d| * |⟪poweredInfluence p e d,v⟫|) ν :=
    critical_cross_integrable hp ha e v
  have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|(Endpoint.criticalRate n)⁻¹| * |(sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0) := by
    apply Endpoint.GPDJoint.critical_sqrt_ratio.congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (by linarith)
    have hR : 0<Endpoint.criticalRate n := sqrt_pos.mpr (mul_pos (by linarith) (log_pos hn'))
    rw [abs_of_pos (inv_pos.mpr hs),abs_of_pos (inv_pos.mpr hR)]
    field_simp [hs.ne',hR.ne']
    nlinarith [sq_sqrt (show 0≤(n:ℝ) by positivity)]
  have hF := Edge.Gaussian.critical_truth_clt he hD bs
  have hF' : TendstoInDistribution (Endpoint.Triang.rowSum bs f (fun n ↦ (Endpoint.criticalRate n)⁻¹))
      atTop id (fun _ ↦ P) (gaussianReal 0 (NSBetaEdge.coefficient (p 2) (p 1)/2).toNNReal) := by
    have hmean := NSBetaEdge.inverse_mean (a:=p 2) (b:=p 1) (by linarith) hp.1.2.1
    have hmean' : (∫ x,x⁻¹ ∂ν)=(p 2+p 1-1)/(p 2-1) := (eq_div_iff (by linarith : p 2-1≠0)).mpr (by linarith)
    apply hF.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      change Edge.score ν 2 (Endpoint.criticalRate n) n (fun i ↦ bs.obs i w) 0=Endpoint.Triang.rowSum bs f (fun n ↦ (Endpoint.criticalRate n)⁻¹) n w
      unfold Edge.score Endpoint.Triang.rowSum f
      rw [hmean']
      simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,Finset.sum_sub_distrib,
        Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
      ring
  have H := SupportMixed.critical_mixed_rows bs hf (poweredInfluence_measurable hp e) hfi
    ((poweredInfluence_memLp hp e).integrable (by norm_num)) hcross _ hr hF' (poweredInfluence_clt hp e s)
  apply H.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  exact ae_of_all _ fun w ↦ by
    apply Prod.ext
    · unfold Endpoint.Triang.rowSum f
      ring
    · exact normalized_powered_eq hp e s n w



end Asymptotics.GenBetaPoweredNuisance
