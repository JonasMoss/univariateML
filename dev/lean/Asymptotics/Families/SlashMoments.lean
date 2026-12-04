module

public import Asymptotics.Families.SlashLocal
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Slash score moments and information identity -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SlashRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

def parameter (p : V) (hp : p ∈ domain) : InteriorPoint V :=
  ⟨domain,domain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      ∃ a > (1/2:ℝ), ∃ C B : ℝ, 0 < C ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*(1+x^2)^(-a)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B ∧ ‖gradient x q‖^2 ≤ B) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ domain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hsub
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub
  exact ⟨r/2,half_pos hr,hsub,a,ha,C,B,hC,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ domain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ gradient_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q _ ↦ hessian_measurable q,
    fun x ↦ B,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  letI := probability hp
  exact integrable_const B

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ domain) (i : Fin 2) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply (integrable_const B).mono'
    ((scoreCoord_continuous p i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖ ≤ B
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  exact (by simpa [Real.norm_eq_abs,sq_abs] using pow_le_pow_left₀ (norm_nonneg _) hi 2 :
    (scoreCoord x p i)^2 ≤ ‖gradient x p‖^2).trans (hE x p hpk).2

theorem scoreCoord_memLp {p : V} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p := by
  have h := (log_deriv x hp).exp
  rw [logDensity_eq x hp, exp_log (density_pos x hp)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [domain_open.mem_nhds hp] with q hq
  rw [logDensity_eq x hq,exp_log (density_pos x hq)]

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private noncomputable def scoreDensityDeriv (q : V) (x : ℝ) : V →L[ℝ] V :=
  density x q • (hessian x q + (innerSL ℝ (gradient x q)).smulRight (gradient x q))

private theorem scoreDensity_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (fun q ↦ scoreDensity q x) (scoreDensityDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp)
  refine h.congr_fderiv ?_
  ext v
  simp [scoreDensityDeriv,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm]

private theorem scoreDensity_measurable {q : V} (hq : q ∈ domain) :
    Measurable (scoreDensity q) :=
  (density_measurable q).smul (gradient_measurable q)

private theorem scoreDensityDeriv_measurable {q : V} (hq : q ∈ domain) :
    Measurable (scoreDensityDeriv q) := by
  have hg := gradient_measurable q
  have hh := hessian_measurable q
  have hinner : Measurable (fun x ↦ innerSL ℝ (gradient x q)) :=
    (innerSL ℝ).continuous.measurable.comp hg
  have hrank : Measurable (fun x ↦ (innerSL ℝ (gradient x q)).smulRight (gradient x q)) := by
    have hc : Continuous (fun x ↦ gradient x q) :=
      (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
        (continuous_pi fun i ↦ scoreCoord_continuous q i)
    apply Continuous.measurable
    exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hc)).clm_apply hc
  exact (density_measurable q).smul (hh.add hrank)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) : Measurable (fun x ↦ density x q) := density_measurable q
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((density_measurable p).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable p))).aestronglyMeasurable
  let E (x : ℝ) := C*(1+B)*(1+x^2)^(-a)
  have hEi : Integrable E := by
    simpa [E,StudentSmallDf.weight,rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := a) (b := 0) (by linarith)).const_mul (C*(1+B))
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    have hnorm : ‖gradient x q‖ ≤ 1+B := by
      have hh := (hE x q hq).2
      have h := sq_nonneg (‖gradient x q‖-1)
      nlinarith only [hh,h,norm_nonneg (gradient x q)]
    have hinner : ‖innerSL ℝ (gradient x q)‖ = ‖gradient x q‖ := innerSL_apply_norm ℝ _
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ (hball hq)).le),hinner]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(1+B) :=
        mul_le_mul (hD x q hq) hnorm (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (hfm q).aestronglyMeasurable) (density_integrable hpD)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (hball hq)
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ hp).le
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

private theorem rankOne_measurable (p : V) : Measurable (fun x ↦ rankOne x p) := by
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply (integrable_const B).mono'
    (rankOne_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  exact (hE x p hpk).2

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply (integrable_const B).mono'
    (hessian_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  exact (hE x p hpk).1

theorem gradient_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply (integrable_const (1+B)).mono'
    (gradient_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  have hh := (hE x p hpk).2
  change ‖gradient x p‖ ≤ 1+B
  nlinarith only [hh,sq_nonneg (‖gradient x p‖-1)]

/-- The information identity from the derivative of the centered score.
Both derivatives under the Lebesgue integral have a common integrable
polynomially weighted Student kernel envelope. -/
theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B)*(1+x^2)^(-a)
  have hEi : Integrable E := by
    simpa [E,StudentSmallDf.weight,rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := a) (b := 0) (by linarith)).const_mul (C*(B+B))
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖scoreDensityDeriv q x‖ ≤ E x := by
    unfold scoreDensityDeriv E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ (hball hq)).le)]
    change density x q * ‖hessian x q+rankOne x q‖ ≤ _
    have hsum : ‖hessian x q+rankOne x q‖ ≤ B+B := by
      refine (norm_add_le _ _).trans ?_
      rw [norm_rankOne]
      linarith only [(hE x q hq).1,(hE x q hq).2]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B+B) :=
        mul_le_mul (hD x q hq) hsum (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hFint : Integrable (scoreDensity p) := by
    have hh := gradient_integrable hp
    rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ hp).le
    change Integrable (fun x ↦ density x p • gradient x p)
    simpa only [he] using hh
  have hFmeas : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (scoreDensity q) volume := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact (scoreDensity_measurable (hball hq)).aestronglyMeasurable
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := scoreDensity) (F' := scoreDensityDeriv) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr) hFmeas hFint
    (scoreDensityDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ scoreDensity_deriv x (hball hq))
  have hEq : (fun q ↦ ∫ x, scoreDensity q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    have hh := centered_score (hball hq)
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x q)).toReal = density x q :=
      ENNReal.toReal_ofReal (density_pos _ (hball hq)).le
    simpa only [he,scoreDensity] using hh
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x, hessian x p+rankOne x p ∂law p) = 0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ hp).le
    simpa only [he,scoreDensityDeriv,rankOne] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 2) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,gradient]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem g_deriv_odd (z : ℝ) : deriv g (-z) = -deriv g z := by
  have h := ((g_analytic (-z)).differentiableAt.hasDerivAt).comp z ((hasDerivAt_id z).neg)
  have he : (fun y : ℝ ↦ g (-y)) = g := funext g_even
  change HasDerivAt (fun y : ℝ ↦ g (-y)) (deriv g (-z)*(-1)) z at h
  rw [he] at h
  have h' := h.deriv
  linarith

theorem g_deriv_one_ne : deriv g 1 ≠ 0 := by
  rw [g_deriv_off (by norm_num : (1:ℝ) ≠ 0)]
  have h := Real.add_one_lt_exp (show (1/2:ℝ) ≠ 0 by norm_num)
  have he : tailExp 1 < 2/3 := by
    unfold tailExp
    norm_num only [one_pow]
    rw [exp_neg]
    apply (inv_lt_iff_one_lt_mul₀ (exp_pos _)).mpr
    linarith
  intro hz
  have hpos := sub_pos.mpr (tailExp_lt_one (by norm_num : (1:ℝ) ≠ 0))
  norm_num only [one_mul,div_one] at hz
  field_simp [hpos.ne'] at hz
  linarith

theorem gradient_independent {p v : V} (hp : p ∈ domain)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫ = k) : v=0 := by
  have hs : 0 < p 1 := hp
  have hEq (t : ℝ) : (-deriv g t/p 1)*v 0 + ((-1-t*deriv g t)/p 1)*v 1 = k := by
    have hz : z (p 0+p 1*t) p=t := by unfold z; field_simp [hs.ne']; ring
    have hh := h (p 0+p 1*t)
    simp [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two,gradient,scoreCoord,hz] at hh
    linarith only [hh]
  have h1 := hEq 1
  have h2 := hEq (-1)
  rw [g_deriv_odd 1] at h2
  norm_num at h1 h2
  have hv0 : v 0=0 := by
    have hh : deriv g 1*v 0=0 := by
      field_simp [hs.ne'] at h1 h2
      nlinarith only [h1,h2]
    exact (mul_eq_zero.mp hh).resolve_left g_deriv_one_ne
  have h0 := hEq 0
  rw [hv0] at h0 h1
  simp only [mul_zero,zero_add,zero_mul,sub_zero] at h0 h1
  have hv1 : v 1=0 := by
    have hh : deriv g 1*v 1=0 := by
      field_simp [hs.ne'] at h0 h1
      nlinarith only [h0,h1]
    exact (mul_eq_zero.mp hh).resolve_left g_deriv_one_ne
  ext i
  fin_cases i <;> assumption

theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable p,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 2) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 2, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 2, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,gradient,smul_eq_mul,Finset.sum_mul]
    ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _

theorem mean_hessian {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]


end Asymptotics.SlashRegular
