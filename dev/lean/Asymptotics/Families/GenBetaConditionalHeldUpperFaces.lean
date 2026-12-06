module

public import Asymptotics.Families.GenBetaConditionalHeldUpperBounds

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaConditionalHeldUpperFaces
open GenBetaPowerLocal GenBetaConditionalHeldUpperBounds

theorem gammaFace_eq {c r : ℝ} (hc : 0<c) (hr : 0<r) (z : ℝ) :
    gammaFace c r z = TrGamma.logDensity z (WithLp.toLp 2 ![c,1,r⁻¹]) := by
  unfold gammaFace TrGamma.logDensity UnivariateML.TransformedGamma.loss
  change c*log r-log (Gamma c)-r*exp z+c*z =
    log 1-log (Gamma c)-(exp (1*(z-log r⁻¹))-c*(1*(z-log r⁻¹)))
  rw [log_one,one_mul,log_inv,sub_neg_eq_add,exp_add,exp_log hr]
  ring

theorem gammaFace_normalized {c r : ℝ} (hc : 0<c) (hr : 0<r) :
    IsProbabilityMeasure (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (gammaFace c r z)))) := by
  let q : TrGamma.Parameter := WithLp.toLp 2 ![c,1,r⁻¹]
  have hq : q∈TrGamma.domain := ⟨hc,one_pos,inv_pos.mpr hr⟩
  have he : (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (gammaFace c r z))))=TrGamma.law q := by
    unfold TrGamma.law GenGamma.law
    congr 1
    funext z
    rw [gammaFace_eq hc hr,TrGamma.logDensity_eq_chart hq]
  rw [he]
  exact TrGamma.law_isProbabilityMeasure hq

theorem exponentialFace_eq (r z : ℝ) : exponentialFace r z=gammaFace 1 r z := by
  simp [exponentialFace,gammaFace,Gamma_one]

/-- The finite nonunit law is distinct from every gamma face, including
the shape-one exponential. First the exponential tail rate is
identified, then the linear term in the log-distance tail. -/
theorem distinct_gamma {p : V} (hp : p∈positiveDomain) {c r : ℝ} (hc : 0<c) (hc1 : c<1) (hr : 0<r) :
    (fun z ↦ logDensity z p) ≠ gammaFace c r := by
  intro he
  let K := log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-c*log r+log (Gamma c)
  have hEq (z : ℝ) : K+(r-tailRate p)*exp z+(p 2-1)*log (Kumar.base (p 0) z)+(1-c)*z=0 := by
    have H := congrFun he z
    unfold logDensity gammaFace at H
    dsimp [K,tailRate]
    linarith
  have hz : Tendsto (fun z : ℝ ↦ z*exp (-z)) atTop (𝓝 0) := by
    simpa using Real.tendsto_pow_mul_exp_neg_atTop_nhds_zero 1
  have hL := log_base_tendsto_zero hp.1
  have H := (((Real.tendsto_exp_neg_atTop_nhds_zero.const_mul K).add
    (tendsto_const_nhds (x:=r-tailRate p))).add
    ((hL.const_mul (p 2-1)).mul Real.tendsto_exp_neg_atTop_nhds_zero)).add
    (hz.const_mul (1-c))
  simp only [mul_zero,zero_add,add_zero] at H
  have H' : Tendsto (fun z : ℝ ↦ (K+(r-tailRate p)*exp z+(p 2-1)*log (Kumar.base (p 0) z)+(1-c)*z)*exp (-z))
      atTop (𝓝 (r-tailRate p)) := by
    apply H.congr
    intro z
    rw [exp_neg]
    field_simp [exp_ne_zero z]
  have H0 : Tendsto (fun z : ℝ ↦ (K+(r-tailRate p)*exp z+(p 2-1)*log (Kumar.base (p 0) z)+(1-c)*z)*exp (-z))
      atTop (𝓝 0) := by simpa only [hEq,zero_mul] using (tendsto_const_nhds (x:=(0:ℝ)))
  have hrate : r-tailRate p=0 := tendsto_nhds_unique H' H0
  have hE (z : ℝ) : (1-c)*z= -K-(p 2-1)*log (Kumar.base (p 0) z) := by
    have h := hEq z
    rw [hrate,zero_mul,add_zero] at h
    linarith
  have hBound := (hL.const_mul (p 2-1)).const_sub (-K)
  have hTop : Tendsto (fun z : ℝ ↦ (1-c)*z) atTop atTop :=
    tendsto_id.const_mul_atTop (by linarith)
  have hlim : Tendsto (fun z : ℝ ↦ (1-c)*z) atTop (𝓝 (-K)) := by
    simpa using hBound.congr (fun z ↦ (hE z).symm)
  exact not_tendsto_atTop_of_tendsto_nhds hlim hTop

theorem distinct_exponential {p : V} (hp : p∈positiveDomain) (ha : p 2<1) {r : ℝ} (hr : 0<r) :
    (fun z ↦ logDensity z p) ≠ exponentialFace r := by
  intro he
  have h (z : ℝ) (hz : z≤0) : (p 2-1)*z≤
      log r-leftConstant p+leftError p+tailRate p := by
    have H := congrFun he z
    unfold exponentialFace at H
    have hL := (left_density_bounds hp hz).1
    linarith [mul_nonneg hr.le (exp_pos z).le]
  exact (show p 2-1<0 by linarith).not_ge (coeff_nonneg_of_left_bound h)



/-- Strict expected log gap against any distinct normalized positive
face with integrable log density. -/
theorem expected_gap_face {p : V} (hp : p∈positiveDomain) (L : ℝ→ℝ)
    (hcont : Continuous L) (hN : IsProbabilityMeasure
      (volume.withDensity (fun z ↦ ENNReal.ofReal (exp (L z)))))
    (hi : Integrable L (law p)) (hne : (fun z ↦ logDensity z p)≠L) :
    (∫ z,L z ∂law p)<∫ z,logDensity z p ∂law p := by
  let := law_isProbabilityMeasure hp
  let R (z : ℝ) := exp ((L z-logDensity z p)/2)
  let f (z : ℝ) := exp (L z-logDensity z p)
  let Q := volume.withDensity (fun z ↦ ENNReal.ofReal (exp (L z)))
  have hf : Continuous f := continuous_exp.comp (hcont.sub (continuous_logDensity p))
  have hQ : Q=(law p).withDensity (fun z ↦ ENNReal.ofReal (f z)) := by
    change _=(volume.withDensity (fun z ↦ ENNReal.ofReal (exp (logDensity z p)))).withDensity _
    rw [← withDensity_mul volume ((continuous_logDensity p).measurable.exp.ennreal_ofReal)
      (hf.measurable.ennreal_ofReal)]
    unfold Q
    congr 1
    funext z
    change ENNReal.ofReal (exp (L z))=ENNReal.ofReal (exp (logDensity z p))*ENNReal.ofReal (f z)
    rw [← ENNReal.ofReal_mul (exp_pos _).le,← exp_add]
    congr 2
    ring
  have hmass : (∫⁻ z,ENNReal.ofReal (f z) ∂law p)=1 := by
    have H := hN.measure_univ
    change Q univ=1 at H
    rw [hQ,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at H
    exact H
  have hfi : Integrable f (law p) :=
    (lintegral_ofReal_ne_top_iff_integrable hf.aestronglyMeasurable
      (ae_of_all _ fun z ↦ (exp_pos _).le)).mp (by rw [hmass]; exact ENNReal.one_ne_top)
  have hn : (∫ z,f z ∂law p)=1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun z ↦ (exp_pos _).le)
      hf.aestronglyMeasurable,hmass]
    simp
  have hsq (z : ℝ) : R z^2=f z := by
    unfold R f
    rw [← exp_nat_mul]
    congr 1
    push_cast
    ring
  have hi2 : Integrable (fun z ↦ R z^2) (law p) := by simpa only [hsq] using hfi
  have hn2 : (∫ z,R z^2 ∂law p)=1 := by simpa only [hsq] using hn
  have hR : Continuous R := continuous_exp.comp ((hcont.sub (continuous_logDensity p)).div_const _)
  have hRi : Integrable R (law p) := by
    apply (hi2.add (integrable_const 1)).mono' hR.aestronglyMeasurable
    exact ae_of_all _ fun z ↦ by
      rw [Real.norm_eq_abs,abs_of_pos (show 0<R z from exp_pos _)]
      change R z≤R z^2+1
      nlinarith [sq_nonneg (R z-1)]
  have hdist : ¬ L =ᵐ[law p] fun z ↦ logDensity z p := by
    intro h
    have hac : (volume : Measure ℝ) ≪ law p := by
      apply withDensity_absolutelyContinuous' ((continuous_logDensity _).measurable.exp.ennreal_ofReal.aemeasurable)
      exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'
    exact hne (Measure.eq_of_ae_eq (hac.ae_eq h) hcont (continuous_logDensity p)).symm
  -- The root-ratio strictness is the same Cauchy-Schwarz argument
  -- as in the regular family's separation proof.
  have hlt : (∫ z,R z ∂law p)<1 := by
    let M : ℝ→Bool→ℝ := fun z b ↦ if b then L z else logDensity z p
    have H := BetaPrimeCommon.rootRatio_integral_lt_one (L:=M) (p:=false) (q:=true)
      (show Integrable (BetaPrimeCommon.rootRatio M false true) (law p) from hRi)
      (show Integrable (fun z ↦ (BetaPrimeCommon.rootRatio M false true z)^2) (law p) from hi2)
      (show (∫ z,(BetaPrimeCommon.rootRatio M false true z)^2 ∂law p)=1 from hn2) hdist
    exact H
  have hineq (z : ℝ) : L z≤logDensity z p+2*(R z-1) := by
    have H := log_le_sub_one_of_pos (show 0<R z from exp_pos _)
    unfold R at H
    rw [log_exp] at H
    linarith
  have hJ := (hRi.sub (integrable_const 1)).const_mul 2
  have H := integral_mono hi ((integrable_logDensity_positive hp hp).add hJ) hineq
  have hE := integral_add (integrable_logDensity_positive hp hp) hJ
  change (∫ z,logDensity z p+2*(R z-1) ∂law p)=_ at hE
  change (∫ z,L z ∂law p)≤∫ z,logDensity z p+2*(R z-1) ∂law p at H
  rw [hE,integral_const_mul] at H
  have hsub := integral_sub hRi (integrable_const (1:ℝ))
  change (∫ z,(R-(fun _ : ℝ ↦ (1:ℝ))) z ∂law p)=_ at hsub
  rw [hsub] at H
  simp only [integral_const,probReal_univ,one_smul] at H
  linarith

theorem gamma_gap {p : V} (hp : p∈positiveDomain) {c r : ℝ} (hc : 0<c) (hc1 : c<1) (hr : 0<r) :
    (∫ z,gammaFace c r z ∂law p)<∫ z,logDensity z p ∂law p := by
  let := law_isProbabilityMeasure hp
  have he : Integrable exp (law p) := by simpa using integrable_exp hp (t:=1) (by linarith [hp.2.2])
  apply expected_gap_face hp (gammaFace c r) (by unfold gammaFace; fun_prop) (gammaFace_normalized hc hr) _
    (distinct_gamma hp hc hc1 hr)
  unfold gammaFace
  exact ((integrable_const _).sub (he.const_mul _)).add ((integrable_obs hp).const_mul _)

theorem exponential_gap {p : V} (hp : p∈positiveDomain) (ha : p 2<1) {r : ℝ} (hr : 0<r) :
    (∫ z,exponentialFace r z ∂law p)<∫ z,logDensity z p ∂law p := by
  let := law_isProbabilityMeasure hp
  have he : Integrable exp (law p) := by simpa using integrable_exp hp (t:=1) (by linarith [hp.2.2])
  apply expected_gap_face hp (exponentialFace r) (by unfold exponentialFace; fun_prop) _ _
    (distinct_exponential hp ha hr)
  · simp_rw [exponentialFace_eq]
    exact gammaFace_normalized one_pos hr
  · unfold exponentialFace
    exact ((integrable_const _).sub (he.const_mul _)).add (integrable_obs hp)

end Asymptotics.GenBetaConditionalHeldUpperFaces
