module

public import Asymptotics.Families.GedRegularLaw
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.GedRegular
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull hp) N).const_mul B).mono'
    ((scoreCoord_continuous_obs hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖ ≤ B*(1+|x|)^N
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  exact (by simpa [Real.norm_eq_abs,sq_abs] using pow_le_pow_left₀ (norm_nonneg _) hi 2 :
    (scoreCoord x p i)^2 ≤ ‖gradient x p‖^2).trans (hE x p hpk).2

theorem scoreCoord_memLp {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous_obs hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp hv i)

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private noncomputable def scoreDensityDeriv (q : V) (x : ℝ) : V →L[ℝ] V :=
  density x q • (hessian x q + (innerSL ℝ (gradient x q)).smulRight (gradient x q))

private theorem scoreDensity_deriv (x : ℝ) {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    HasFDerivAt (fun q ↦ scoreDensity q x) (scoreDensityDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp hv)
  refine h.congr_fderiv ?_
  ext v
  simp [scoreDensityDeriv,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm]

private theorem scoreDensity_measurable {q : V} (hq : q ∈ domain) :
    Measurable (scoreDensity q) :=
  (density_measurable q).smul (gradient_measurable hq)

private theorem scoreDensityDeriv_measurable {q : V} (hq : q ∈ domain) (hv : 2 < q 2) :
    Measurable (scoreDensityDeriv q) := by
  have hg := gradient_measurable hq
  have hh := hessian_measurable hq hv
  have hinner : Measurable (fun x ↦ innerSL ℝ (gradient x q)) :=
    (innerSL ℝ).continuous.measurable.comp hg
  have hrank : Measurable (fun x ↦ (innerSL ℝ (gradient x q)).smulRight (gradient x q)) := by
    have hc : Continuous (fun x ↦ gradient x q) :=
      (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
        (continuous_pi fun i ↦ scoreCoord_continuous_obs hq i)
    apply Continuous.measurable
    exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hc)).clm_apply hc
  exact (density_measurable q).smul (hh.add hrank)

theorem centered_score {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) : Measurable (fun x ↦ density x q) := density_measurable q
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((density_measurable p).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*(1+B)*((1+|x|)^N*exp (-c*|x|))
  have hEi : Integrable E := (weighted_exp_integrable c hc N).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    have hnorm : ‖gradient x q‖ ≤ (1+B)*((1+|x|)^N) := by
      have hh := (hE x q hq).2
      have h := sq_nonneg (‖gradient x q‖-1)
      nlinarith only [hh,h,(show 1 ≤ (1+|x|)^N by exact one_le_pow₀ (by linarith [abs_nonneg x])),norm_nonneg (gradient x q)]
    have hinner : ‖innerSL ℝ (gradient x q)‖ = ‖gradient x q‖ := innerSL_apply_norm ℝ _
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ q).le),hinner]
    calc
      _ ≤ (C*exp (-c*|x|))*((1+B)*((1+|x|)^N)) :=
        mul_le_mul (hD x q hq) hnorm (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (hfm q).aestronglyMeasurable) (density_integrable (toFull hpD))
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hsub hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (toFull (hsub hq))
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ p).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable {p : V} (hp : p ∈ domain) : Measurable (fun x ↦ rankOne x p) := by
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull hp) N).const_mul B).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  exact (hE x p hpk).2

theorem hessian_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull hp) N).const_mul B).mono'
    (hessian_measurable hp hv).aestronglyMeasurable
  filter_upwards [] with x
  exact (hE x p hpk).1

theorem gradient_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull hp) N).const_mul (1+B)).mono'
    (gradient_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  have hh := (hE x p hpk).2
  change ‖gradient x p‖ ≤ (1+B)*(1+|x|)^N
  nlinarith only [hh,sq_nonneg (‖gradient x p‖-1),(show 1 ≤ (1+|x|)^N by exact one_le_pow₀ (by linarith [abs_nonneg x]))]

/-- The information identity from the derivative of the centered score.
Both derivatives under the Lebesgue integral have a common integrable
polynomially weighted Student kernel envelope. -/
theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B)*(((1+|x|)^N)*exp (-c*|x|))
  have hEi : Integrable E := (weighted_exp_integrable c hc N).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖scoreDensityDeriv q x‖ ≤ E x := by
    unfold scoreDensityDeriv E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ q).le)]
    change density x q * ‖hessian x q+rankOne x q‖ ≤ _
    have hsum : ‖hessian x q+rankOne x q‖ ≤ (B+B)*((1+|x|)^N) := by
      refine (norm_add_le _ _).trans ?_
      rw [norm_rankOne]
      linarith only [(hE x q hq).1,(hE x q hq).2]
    calc
      _ ≤ (C*exp (-c*|x|))*((B+B)*((1+|x|)^N)) :=
        mul_le_mul (hD x q hq) hsum (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hFint : Integrable (scoreDensity p) := by
    have hh := gradient_integrable hp hv
    rw [law_eq,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ p).le
    change Integrable (fun x ↦ density x p • gradient x p)
    simpa only [he] using hh
  have hFmeas : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (scoreDensity q) volume := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact (scoreDensity_measurable (hsub hq)).aestronglyMeasurable
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := scoreDensity) (F' := scoreDensityDeriv) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr) hFmeas hFint
    (scoreDensityDeriv_measurable hp hv).aestronglyMeasurable
    (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ scoreDensity_deriv x (hsub hq) (hball hq).2)
  have hEq : (fun q ↦ ∫ x, scoreDensity q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    have hh := centered_score (hsub hq) (hball hq).2
    rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x q)).toReal = density x q :=
      ENNReal.toReal_ofReal (density_pos _ q).le
    simpa only [he,scoreDensity] using hh
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x, hessian x p+rankOne x p ∂law p) = 0 := by
    rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ p).le
    simpa only [he,scoreDensityDeriv,rankOne] using hz
  rw [integral_add (hessian_integrable hp hv) (rankOne_integrable hp hv)] at hh
  exact eq_neg_of_add_eq_zero_left hh

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp hv i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp hv)
  rw [centered_score hp hv,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp hv)
  rw [centered_score hp hv,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability (toFull hp)
  have h := scoreCoord_memLp hp hv
  rw [← covariance_self (score_projection_memLp hp hv v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,gradient]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring



/-- Linear independence in reported coordinates. The shape coefficient
has an additional scale-factor derivative, but the triangular change
of score shapes has strictly positive diagonal scale factors. -/
theorem gradient_independent {p v : V} (hp : p ∈ domain)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫ = k) : v = 0 := by
  let a := C (p 2)*p 2*v 0/p 1
  let b := C (p 2)*p 2*v 1/p 1-deriv C (p 2)*v 2
  let c := -C (p 2)*v 2
  have hv : 0 < p 2 := by linarith [hp.2]
  have hc : 0 < C (p 2) := C_pos _
  have hEq (y : ℝ) : a*((if y < 0 then (-1:ℝ) else 1)*|y|^(p 2-1))+
      b*|y|^(p 2)+c*(|y|^(p 2)*log |y|) = k+v 1/p 1+deriv A (p 2)*v 2 := by
    have hh := h (p 0+p 1*y)
    have hz : z (p 0+p 1*y) p = y := by
      unfold z
      field_simp [hp.1.ne']
      ring
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three,gradient,
      scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
      Matrix.head_cons,Matrix.tail_cons,K,GedKernel.term,GedKernel.sign,hz,
      Bool.true_eq,if_true,Bool.false_eq_true,if_false,pow_zero,pow_one,mul_one,one_mul,sub_zero] at hh
    dsimp [a,b,c]
    linear_combination hh
  have hzero := Ged.score_shapes_independent hp.2 hEq
  have hv2 : v 2 = 0 := by
    have hh : -C (p 2)*v 2 = 0 := hzero.2.2
    exact (mul_eq_zero.mp hh).resolve_left (neg_ne_zero.mpr hc.ne')
  have hv0 : v 0 = 0 := by
    have hh : C (p 2)*p 2*v 0/p 1 = 0 := hzero.1
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp hh).resolve_right hp.1.ne')).resolve_left
      (mul_ne_zero hc.ne' hv.ne')
  have hv1 : v 1 = 0 := by
    have hh : C (p 2)*p 2*v 1/p 1-deriv C (p 2)*v 2 = 0 := hzero.2.1
    rw [hv2,mul_zero,sub_zero] at hh
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp hh).resolve_right hp.1.ne')).resolve_left
      (mul_ne_zero hc.ne' hv.ne')
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

theorem information_posDef {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    (information p).PosDef := by
  let := probability (toFull hp)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp hv2, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp hv2 v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp hv2,gradient_measurable hp,score_projection_memLp hp hv2,
    score_projection_mean hp hv2,score_variance hp hv2⟩

theorem information_entry {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability (toFull hp)
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp hv2 i) (scoreCoord_memLp hp hv2 j),
    scoreCoord_mean hp hv2 i,scoreCoord_mean hp hv2 j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp hv2) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp hv2)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 3, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 3, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,gradient,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl (fun j _ ↦ by ring)
  simp_rw [hleft,information_entry hp hv2]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp hv2 i).integrable_mul (scoreCoord_memLp hp hv2 j)).mul_const _

theorem mean_hessian {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp hv2,integral_rankOne_eq hp hv2]


end Asymptotics.GedRegular
end
