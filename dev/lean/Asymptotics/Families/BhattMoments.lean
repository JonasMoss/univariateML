module

public import Asymptotics.Families.BhattGrowth
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Function.L2Space
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace UnivariateML.SkewLSGaussian
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Bhatt

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)


@[expose] noncomputable def ratio (r q : V) (x : ℝ) : ℝ := Real.exp (L x q-L x r)

theorem ratio_continuous {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain) :
    Continuous (ratio r q) :=
  Real.continuous_exp.comp ((fitLog_continuous hq).sub (fitLog_continuous hr))

theorem law_ratio {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain) :
    law (physical q) = (law (physical r)).withDensity (fun x ↦ ENNReal.ofReal (ratio r q x)) := by
  rw [law,law,← withDensity_mul volume (measurable_fitDensity (physical r)).ennreal_ofReal
    ((ratio_continuous hr hq).measurable.ennreal_ofReal)]
  congr 1
  funext x
  change ENNReal.ofReal (fitDensity x (physical q)) =
    ENNReal.ofReal (fitDensity x (physical r))*ENNReal.ofReal (ratio r q x)
  rw [← ENNReal.ofReal_mul (fitDensity_pos hr x).le,ratio,L,L,Real.exp_sub,fitLog,fitLog,
    Real.exp_log (fitDensity_pos hq x),Real.exp_log (fitDensity_pos hr x)]
  congr 1
  field_simp [(fitDensity_pos hr x).ne']

theorem integral_ratio {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain)
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E] (f : ℝ → E) :
    (∫ x, f x ∂law (physical q)) = ∫ x, ratio r q x • f x ∂law (physical r) := by
  rw [law_ratio hr hq,integral_withDensity_eq_integral_toReal_smul
    ((ratio_continuous hr hq).measurable.ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  congr 1
  funext x
  rw [ENNReal.toReal_ofReal (show 0 ≤ ratio r q x from (Real.exp_pos _).le)]

theorem reference_envelope {p : V} (hp : p ∈ interior) :
    ∃ ρ > 0, ∃ r ∈ interior, ∃ D > 0, ∃ C > 0,
      Metric.closedBall p ρ ⊆ interior ∧
      ∀ q ∈ Metric.closedBall p ρ, ∀ x : ℝ,
        ratio r q x ≤ D ∧ ‖score x q‖ ≤ C*(1+|x|)^4 ∧
          ‖H x q‖ ≤ C*(1+|x|)^4 := by
  obtain ⟨ρ,hρ,m,hm,M,hM,hbox⟩ := exists_ball_box hp
  obtain ⟨C,hC,hgrowth⟩ := growth_box hm hM
  let r : V := !₂[p 0,p 1,4*M]
  have hr : r ∈ interior := ⟨hp.1,by change 0<4*M; positivity⟩
  let B := |p 1|+p 0
  let D := Real.exp (Real.log (4*M)-Real.log m+(2*M)^2/(2*m^2)+B^2/(4*M)^2)
  have hsub : Metric.closedBall p ρ ⊆ interior := fun q hq ↦
    ⟨hm.trans_le (hbox q hq).1,hm.trans_le (hbox q hq).2.1⟩
  refine ⟨ρ,hρ,r,hr,D,Real.exp_pos _,C,hC,hsub,?_⟩
  intro q hq x
  have hq0 := (hbox q hq).1
  have hq2 := (hbox q hq).2.1
  have hq0M := (hbox q hq).2.2.1
  have hq2M := (hbox q hq).2.2.2.1
  have hq1M := (hbox q hq).2.2.2.2
  have hqpos := hsub hq
  have hqg := hgrowth q hq0 hq2 hq0M hq2M hq1M x
  refine ⟨?_,hqg⟩
  unfold ratio
  apply Real.exp_le_exp.mpr
  have hU := Real.log_le_log (fitDensity_pos (interior_subset hqpos) x)
    (gaussian_envelope (interior_subset hqpos) x)
  have hs : 0<q 2 := hqpos.2
  change Real.log (fitDensity x (physical q)) ≤
    Real.log ((φ 0/q 2*Real.exp ((|q 1|+q 0)^2/(2*(q 2)^2)))*
      Real.exp (-((4*(q 2)^2)⁻¹)*x^2)) at hU
  rw [Real.log_mul (mul_ne_zero (div_ne_zero (phi_pos 0).ne' hs.ne') (Real.exp_pos _).ne')
    (Real.exp_pos _).ne',Real.log_mul (div_ne_zero (phi_pos 0).ne' hs.ne') (Real.exp_pos _).ne',
    Real.log_div (phi_pos 0).ne' hs.ne',Real.log_exp,Real.log_exp] at hU
  have hL := fitLog_lower (interior_subset hr) x
  change Real.log (φ 0)-Real.log (4*M)-((|x-p 1|+p 0)/(4*M))^2/2≤ L x r at hL
  have hlog := Real.log_le_log hm hq2
  have hnum : (|q 1|+q 0)^2≤(2*M)^2 :=
    pow_le_pow_left₀ (by have h := hqpos.1; positivity) (by linarith) 2
  have hden := pow_le_pow_left₀ hm.le hq2 2
  have hCq : (|q 1|+q 0)^2/(2*(q 2)^2)≤(2*M)^2/(2*m^2) :=
    (div_le_div_of_nonneg_right hnum (by positivity)).trans
      (div_le_div_of_nonneg_left (sq_nonneg _) (by positivity) (by linarith))
  have hx : |x-p 1|+p 0 ≤ |x|+B := by dsimp [B]; linarith [abs_sub x (p 1)]
  have hsq := pow_le_pow_left₀ (by have h:=hp.1; positivity) hx 2
  have hquad : (|x-p 1|+p 0)^2≤2*x^2+2*B^2 := by
    nlinarith only [hsq,sq_nonneg (|x|-B),sq_abs x]
  have hQ : ((|x-p 1|+p 0)/(4*M))^2/2 ≤ x^2/(4*M)^2+B^2/(4*M)^2 := by
    rw [div_pow,← add_div]
    have hh := div_le_div_of_nonneg_right hquad (sq_nonneg (4*M))
    rw [add_div,mul_div_assoc,mul_div_assoc] at hh
    rw [add_div]
    linarith
  have hd : (4*(q 2)^2) ≤ (4*M)^2 := by
    have h := pow_le_pow_left₀ hs.le hq2M 2
    nlinarith
  have hinv := (inv_le_inv₀ (show 0< (4*M)^2 by positivity) (show 0<4*(q 2)^2 by positivity)).mpr hd
  have hcoef := mul_le_mul_of_nonneg_right hinv (sq_nonneg x)
  change L x q-L x r≤_
  change L x q≤_ at hU
  dsimp [D]
  rw [div_eq_mul_inv] at hQ
  have hc : x^2/(4*M)^2 = ((4*M)^2)⁻¹*x^2 := by ring
  rw [hc] at hQ
  linarith
theorem ratio_deriv (r : V) {q : V} (hq : q ∈ interior) (x : ℝ) :
    HasFDerivAt (fun v ↦ ratio r v x) (ratio r q x • innerSL ℝ (score x q)) q :=
  ((log_deriv hq x).sub_const (L x r)).exp

theorem ratio_integral {r q : V} (hr : r ∈ vectorDomain) (hq : q ∈ vectorDomain) :
    (∫ x,ratio r q x ∂law (physical r)) = 1 := by
  let := law_probability hq
  have h := integral_ratio hr hq (fun _ ↦ (1:ℝ))
  simpa [smul_eq_mul] using h.symm

theorem score_integrable {p : V} (hp : p ∈ interior) :
    Integrable (fun x ↦ score x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  exact ((profile_integrable hp 4).const_mul C).mono' (score_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ (hb p (Metric.mem_closedBall_self hρ.le) x).2.1)

theorem hessian_integrable {p : V} (hp : p ∈ interior) :
    Integrable (fun x ↦ H x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  exact ((profile_integrable hp 4).const_mul C).mono' (H_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ (hb p (Metric.mem_closedBall_self hρ.le) x).2.2)

theorem score_integral_zero {p : V} (hp : p ∈ interior) :
    (∫ x,score x p ∂law (physical p)) = 0 := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  let S := Metric.closedBall p ρ
  have hpS : p ∈ S := Metric.mem_closedBall_self hρ.le
  let := law_probability (interior_subset hr)
  have hF : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (ratio r q) (law (physical r)) := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact (ratio_continuous (interior_subset hr) (interior_subset (hS hq))).aestronglyMeasurable
  have hi : Integrable (ratio r p) (law (physical r)) :=
    (integrable_const D).mono' (ratio_continuous (interior_subset hr) (interior_subset hp)).aestronglyMeasurable
      (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs,abs_of_pos (show 0<ratio r p x from Real.exp_pos _)]; exact (hb p hpS x).1)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=law (physical r)) (F:=fun q x ↦ ratio r q x)
    (F':=fun q x ↦ ratio r q x • innerSL ℝ (score x q)) (s:=S)
    (bound:=fun x ↦ (D*C)*(1+|x|)^4)
    (Metric.closedBall_mem_nhds p hρ) hF hi
    (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul
      ((innerSL ℝ).continuous.comp (score_continuous hp))).aestronglyMeasurable)
    (ae_of_all _ fun x q hq ↦ by
      rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<ratio r q x from Real.exp_pos _),innerSL_apply_norm]
      calc
        _ ≤ D*(C*(1+|x|)^4) := mul_le_mul (hb q hq x).1 (hb q hq x).2.1
          (norm_nonneg _) hD.le
        _ = _ := by ring)
    ((profile_integrable hr 4).const_mul (D*C))
    (ae_of_all _ fun x q hq ↦ ratio_deriv r (hS hq) x)
  have he : (fun q ↦ ∫ x,ratio r q x ∂law (physical r)) =ᶠ[𝓝 p] fun _ ↦ 1 := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact ratio_integral (interior_subset hr) (interior_subset (hS hq))
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (1:ℝ) p)
  let v := ∫ x,score x p ∂law (physical p)
  let ev : (V →L[ℝ] ℝ) →L[ℝ] ℝ := ContinuousLinearMap.apply ℝ ℝ v
  have hI : Integrable (fun x ↦ ratio r p x • innerSL ℝ (score x p)) (law (physical r)) := by
    refine ((profile_integrable hr 4).const_mul (D*C)).mono'
      (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul
        ((innerSL ℝ).continuous.comp (score_continuous hp))).aestronglyMeasurable) ?_
    filter_upwards with x
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<ratio r p x from Real.exp_pos _),innerSL_apply_norm]
    exact (mul_le_mul (hb p hpS x).1 (hb p hpS x).2.1 (norm_nonneg _) hD.le).trans_eq (by ring)
  have h := congrArg ev hz
  rw [← ev.integral_comp_comm hI] at h
  change (∫ x, ratio r p x • ⟪score x p,v⟫_ℝ ∂law (physical r)) = 0 at h
  rw [← integral_ratio (interior_subset hr) (interior_subset hp)] at h
  simp_rw [show ∀ x : ℝ, ⟪score x p,v⟫_ℝ = ⟪v,score x p⟫_ℝ from fun x ↦ real_inner_comm _ _] at h
  change (∫ x, (innerSL ℝ v) (score x p) ∂law (physical p)) = 0 at h
  rw [(innerSL ℝ v).integral_comp_comm (score_integrable hp)] at h
  exact inner_self_eq_zero.mp h

@[expose] noncomputable def outerScore (x : ℝ) (q : V) : V →L[ℝ] V :=
  InnerProductSpace.rankOne ℝ (score x q) (score x q)

theorem norm_outerScore (x : ℝ) (q : V) : ‖outerScore x q‖ = ‖score x q‖^2 := by
  simp [outerScore,pow_two]

theorem continuous_outerScore {q : V} (hq : q ∈ interior) :
    Continuous (fun x ↦ outerScore x q) := by
  unfold outerScore
  exact ((InnerProductSpace.rankOne ℝ).continuous.comp (score_continuous hq)).clm_apply (score_continuous hq)

theorem outerScore_integrable {p : V} (hp : p ∈ interior) :
    Integrable (fun x ↦ outerScore x p) (law (physical p)) := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  refine ((profile_integrable hp 8).const_mul (C^2)).mono'
    (continuous_outerScore hp).aestronglyMeasurable (ae_of_all _ fun x ↦ ?_)
  rw [norm_outerScore]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hb p (Metric.mem_closedBall_self hρ.le) x).2.1 2
  simpa [mul_pow,← pow_mul] using h

@[expose] noncomputable def weightedDerivative (r q : V) (x : ℝ) : V →L[ℝ] V :=
  ratio r q x • (H x q+outerScore x q)

theorem weightedScore_deriv (r : V) {q : V} (hq : q ∈ interior) (x : ℝ) :
    HasFDerivAt (fun w ↦ ratio r w x • score x w) (weightedDerivative r q x) q := by
  have h := (ratio_deriv r hq x).smul (score_deriv hq x)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDerivative,outerScore,InnerProductSpace.rankOne_def,
    ContinuousLinearMap.smulRight_apply,smul_smul,smul_add]

set_option maxHeartbeats 600000 in
theorem integral_hessian_add_outer_zero {p : V} (hp : p ∈ interior) :
    (∫ x,H x p+outerScore x p ∂law (physical p)) = 0 := by
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  let S := Metric.closedBall p ρ
  have hpS : p ∈ S := Metric.mem_closedBall_self hρ.le
  let E (x : ℝ) := C*(1+|x|)^4
  have hEi : Integrable E (law (physical r)) := (profile_integrable hr 4).const_mul C
  have hE2i : Integrable (fun x ↦ E x^2) (law (physical r)) := by
    simpa [E,mul_pow,← pow_mul] using (profile_integrable hr 8).const_mul (C^2)
  have hm : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable
      (fun x ↦ ratio r q x • score x q) (law (physical r)) := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    exact ((ratio_continuous (interior_subset hr) (interior_subset (hS hq))).smul
      (score_continuous (hS hq))).aestronglyMeasurable
  have hi : Integrable (fun x ↦ ratio r p x • score x p) (law (physical r)) := by
    refine (hEi.const_mul D).mono'
      (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul (score_continuous hp)).aestronglyMeasurable)
      (ae_of_all _ fun x ↦ ?_)
    rw [norm_smul,Real.norm_eq_abs,abs_of_pos (show 0<ratio r p x from Real.exp_pos _)]
    exact mul_le_mul (hb p hpS x).1 (hb p hpS x).2.1 (norm_nonneg _) hD.le
  have hbound : ∀ x q, q ∈ S → ‖weightedDerivative r q x‖ ≤ D*(E x+E x^2) := by
    intro x q hq
    rw [weightedDerivative,norm_smul,Real.norm_eq_abs,
      abs_of_pos (show 0<ratio r q x from Real.exp_pos _)]
    apply mul_le_mul (hb q hq x).1 _ (norm_nonneg _) hD.le
    refine (norm_add_le _ _).trans ?_
    rw [norm_outerScore]
    exact add_le_add (hb q hq x).2.2
      (pow_le_pow_left₀ (norm_nonneg _) (hb q hq x).2.1 2)
  have hd := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=law (physical r)) (F:=fun q x ↦ ratio r q x • score x q)
    (F':=fun q x ↦ weightedDerivative r q x) (s:=S)
    (bound:=fun x ↦ D*(E x+E x^2))
    (Metric.closedBall_mem_nhds p hρ) hm hi
    (((ratio_continuous (interior_subset hr) (interior_subset hp)).smul
      ((H_continuous hp).add (continuous_outerScore hp))).aestronglyMeasurable)
    (ae_of_all _ hbound) ((hEi.add hE2i).const_mul D)
    (ae_of_all _ fun x q hq ↦ weightedScore_deriv r (hS hq) x)
  have he : (fun q ↦ ∫ x,ratio r q x • score x q ∂law (physical r)) =ᶠ[𝓝 p] fun _ ↦ 0 := by
    filter_upwards [Metric.closedBall_mem_nhds p hρ] with q hq
    rw [← integral_ratio (interior_subset hr) (interior_subset (hS hq)),score_integral_zero (hS hq)]
  have hz := (hd.congr_of_eventuallyEq he.symm).unique (hasFDerivAt_const (0:V) p)
  rw [integral_ratio (interior_subset hr) (interior_subset hp)]
  exact hz

theorem score_memLp {p : V} (hp : p ∈ interior) (i : Fin 3) :
    MemLp (fun x ↦ score x p i) 2 (law (physical p)) := by
  apply (memLp_two_iff_integrable_sq (((PiLp.continuous_apply 2 _ i).comp (score_continuous hp)).aestronglyMeasurable)).mpr
  obtain ⟨ρ,hρ,r,hr,D,hD,C,hC,hS,hb⟩ := reference_envelope hp
  refine ((profile_integrable hp 8).const_mul (C^2)).mono' ((((PiLp.continuous_apply 2 _ i).comp (score_continuous hp)).pow 2).aestronglyMeasurable) ?_
  filter_upwards with x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have h := (PiLp.norm_apply_le (score x p) i).trans (hb p (Metric.mem_closedBall_self hρ.le) x).2.1
  have H := pow_le_pow_left₀ (norm_nonneg _) h 2
  simpa [Real.norm_eq_abs,sq_abs,mul_pow,← pow_mul] using H

theorem score_coord_mean {p : V} (hp : p ∈ interior) (i : Fin 3) :
    (∫ x,score x p i ∂law (physical p)) = 0 := by
  have h := congrArg (fun v : V ↦ v i) (score_integral_zero hp)
  change (pr i) (∫ x,score x p ∂law (physical p)) = 0 at h
  rw [← (pr i).integral_comp_comm (score_integrable hp)] at h
  exact h

@[expose] noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun x ↦ score x p i,fun x ↦ score x p j;law (physical p)]

theorem score_projection_memLp {p : V} (hp : p ∈ interior) (v : V) :
    MemLp (fun x ↦ ⟪score x p,v⟫_ℝ) 2 (law (physical p)) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ interior) (v : V) :
    (∫ x,⟪score x p,v⟫_ℝ ∂law (physical p)) = 0 := by
  let := law_probability (interior_subset hp)
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_coord_mean hp]

theorem score_projection_variance {p : V} (hp : p ∈ interior) (v : V) :
    Var[fun x ↦ ⟪score x p,v⟫_ℝ;law (physical p)] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_probability (interior_subset hp)
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_eq_outer_integral {p : V} (hp : p ∈ interior) :
    (∫ y, outerScore y p ∂law (physical p)) = op (information p) := by
  let := law_probability (interior_subset hp)
  apply ContinuousLinearMap.ext
  intro v
  apply WithLp.ofLp_injective
  funext i
  let ev : (V →L[ℝ] V) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ V v)
  change ev (∫ y, outerScore y p ∂law (physical p)) = (op (information p) v) i
  rw [← ev.integral_comp_comm (outerScore_integrable hp)]
  change (∫ y, outerScore y p v i ∂law (physical p)) = _
  have he (y : ℝ) : outerScore y p v i = ∑ j, (score y p i * score y p j)*v j := by
    simp only [outerScore,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
      innerSL_apply_apply,PiLp.smul_apply,PiLp.inner_apply,Real.inner_apply,smul_eq_mul,
      Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [he]
  have hInt (j : Fin 3) : Integrable (fun y ↦ score y p i*score y p j) (law (physical p)) :=
    (score_memLp hp i).integrable_mul (score_memLp hp j)
  rw [integral_finsetSum _ (fun j _ ↦ (hInt j).mul_const (v j))]
  simp_rw [integral_mul_const]
  have hi (j : Fin 3) : (∫ y, score y p i*score y p j ∂law (physical p)) = information p i j := by
    rw [information,covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
      score_coord_mean hp i,zero_mul,sub_zero]
    rfl
  simp_rw [hi]
  rw [show (op (information p) v) i = (information p *ᵥ v.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
  rfl

theorem mean_hessian {p : V} (hp : p ∈ interior) :
    (∫ x, H x p ∂law (physical p)) = -op (information p) := by
  have h := integral_hessian_add_outer_zero hp
  rw [integral_add (hessian_integrable hp) (outerScore_integrable hp),
    information_eq_outer_integral hp] at h
  exact eq_neg_of_add_eq_zero_left h


end Asymptotics.Bhatt

end
