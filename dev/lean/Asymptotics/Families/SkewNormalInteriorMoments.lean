module

public import Asymptotics.Families.SkewNormalInteriorLocal
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentRegular
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (directDomain density density_pos density_integral directDomain_open
  directLogDensity directLogDensity_formula directLogDensity_upper directLogDensity_measurable
  directLogDensity_continuousOn logConstant millsRatio millsRatio_hasDerivAt
  millsRatio_linear_bound logCDF_abs_bound)
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero
  cdf_lt_one cdf_strictMono cdf_continuous cdf_hasDerivAt cdf_atBot cdf_atTop mills)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def parameter (p : V) (hp : p ∈ directDomain) : InteriorPoint V :=
  ⟨directDomain,directDomain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ directDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ directDomain ∧
      ∃ C c B : ℝ, 0 < C ∧ 0 < c ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*exp (-c*x^2)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B*(1+x^32) ∧ ‖gradient x q‖^2 ≤ B*(1+x^32)) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (directDomain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ directDomain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope hK hsub
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub
  exact ⟨r/2,half_pos hr,hsub,C,c,B,hC,hc,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ directDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) directLogDensity gradient hessian) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ gradient_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q _ ↦ hessian_measurable q,
    fun x ↦ B*(1+x^32),?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  exact (power_integrable hp 16).const_mul B

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable hp 16).const_mul B).mono'
    ((scoreCoord_continuous p i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖ ≤ B*(1+x^32)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  exact (by simpa [Real.norm_eq_abs,sq_abs] using pow_le_pow_left₀ (norm_nonneg _) hi 2 :
    (scoreCoord x p i)^2 ≤ ‖gradient x p‖^2).trans (hE x p hpk).2

theorem scoreCoord_memLp {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p := by
  have h := (log_deriv x hp).exp
  rw [show exp (directLogDensity x p) = density x p from exp_log (density_pos x hp)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [directDomain_open.mem_nhds hp] with q hq
  exact (exp_log (density_pos x hq)).symm

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private noncomputable def scoreDensityDeriv (q : V) (x : ℝ) : V →L[ℝ] V :=
  density x q • (hessian x q + (innerSL ℝ (gradient x q)).smulRight (gradient x q))

private theorem scoreDensity_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasFDerivAt (fun q ↦ scoreDensity q x) (scoreDensityDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp)
  refine h.congr_fderiv ?_
  ext v
  simp [scoreDensityDeriv,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm]

private theorem scoreDensity_measurable {q : V} (hq : q ∈ directDomain) :
    Measurable (scoreDensity q) :=
  (density_measurable q).smul (gradient_measurable q)

private theorem scoreDensityDeriv_measurable {q : V} (hq : q ∈ directDomain) :
    Measurable (scoreDensityDeriv q) := by
  have hg := gradient_measurable q
  have hh := hessian_measurable q
  have hinner : Measurable (fun x ↦ innerSL ℝ (gradient x q)) :=
    (innerSL ℝ).continuous.measurable.comp hg
  have hrank : Measurable (fun x ↦ (innerSL ℝ (gradient x q)).smulRight (gradient x q)) := by
    have hc : Continuous (fun x ↦ gradient x q) :=
      (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
        (continuous_pi fun i ↦ scoreCoord_continuous q i)
    apply Continuous.measurable
    exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hc)).clm_apply hc
  exact (density_measurable q).smul (hh.add hrank)

theorem centered_score {p : V} (hp : p ∈ directDomain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) : Measurable (fun x ↦ density x q) := density_measurable q
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((density_measurable p).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable p))).aestronglyMeasurable
  let E (x : ℝ) := C*(1+B)*((1+x^32)*exp (-c*x^2))
  have hEi : Integrable E := (weighted_gaussian_integrable c hc 16).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    have hnorm : ‖gradient x q‖ ≤ (1+B)*((1+x^32)) := by
      have hh := (hE x q hq).2
      have h := sq_nonneg (‖gradient x q‖-1)
      nlinarith only [hh,h,(show 1 ≤ 1+x^32 by linarith [show 0 ≤ x^32 by positivity]),norm_nonneg (gradient x q)]
    have hinner : ‖innerSL ℝ (gradient x q)‖ = ‖gradient x q‖ := innerSL_apply_norm ℝ _
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ (hball hq)).le),hinner]
    calc
      _ ≤ (C*exp (-c*x^2))*((1+B)*((1+x^32))) :=
        mul_le_mul (hD x q hq) hnorm (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ directDomain := hp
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
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable hp 16).const_mul B).mono'
    (rankOne_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  exact (hE x p hpk).2

theorem hessian_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable hp 16).const_mul B).mono'
    (hessian_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  exact (hE x p hpk).1

theorem gradient_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable hp 16).const_mul (1+B)).mono'
    (gradient_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  have hh := (hE x p hpk).2
  change ‖gradient x p‖ ≤ (1+B)*(1+x^32)
  nlinarith only [hh,sq_nonneg (‖gradient x p‖-1),(show 1 ≤ 1+x^32 by linarith [show 0 ≤ x^32 by positivity])]

/-- The information identity from the derivative of the centered score.
Both derivatives under the Lebesgue integral have a common integrable
polynomially weighted Student kernel envelope. -/
theorem mean_hessian_rankOne {p : V} (hp : p ∈ directDomain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B)*(((1+x^32))*exp (-c*x^2))
  have hEi : Integrable E := (weighted_gaussian_integrable c hc 16).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖scoreDensityDeriv q x‖ ≤ E x := by
    unfold scoreDensityDeriv E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ (hball hq)).le)]
    change density x q * ‖hessian x q+rankOne x q‖ ≤ _
    have hsum : ‖hessian x q+rankOne x q‖ ≤ (B+B)*((1+x^32)) := by
      refine (norm_add_le _ _).trans ?_
      rw [norm_rankOne]
      linarith only [(hE x q hq).1,(hE x q hq).2]
    calc
      _ ≤ (C*exp (-c*x^2))*((B+B)*((1+x^32))) :=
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

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ directDomain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ directDomain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ directDomain) (v : V) :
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


/-- The favorable tail separates the quadratic scale score and the
linear location score; the remaining shape score is not constant. -/
theorem gradient_independent {p v : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫ = k) : v = 0 := by
  let a := p 2
  let w := p 1
  let M := v 0/w
  let S := v 1/w
  let C := v 2
  have hw : 0 < w := hp
  let s : ℝ := if 0 ≤ a then 1 else -1
  have hs2 : s^2 = 1 := by dsimp [s]; split <;> norm_num
  have hs : s ≠ 0 := by intro h; rw [h] at hs2; norm_num at hs2
  have has : 0 < a*s := by
    by_cases h : 0 ≤ a
    · simp [s,h]
      exact lt_of_le_of_ne h (Ne.symm ha)
    · simp [s,h]
      exact lt_of_not_ge h
  have hEq (y : ℝ) : M*(y-a*millsRatio (a*y)) +
      S*(-1+y^2-a*y*millsRatio (a*y)) + C*y*millsRatio (a*y) = k := by
    have hh := h (p 0+w*y)
    have hz : z (p 0+w*y) p = y := by
      unfold z
      change (p 0+w*y-p 0)/w = y
      field_simp [hw.ne']
      ring
    have hu : u (p 0+w*y) p = a*y := by unfold u; rw [hz]
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three,gradient,
      scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
      Matrix.head_cons,Matrix.tail_cons,hz,hu] at hh
    dsimp [M,S,C,a,w] at *
    nlinarith only [hh,show (y-p 2*millsRatio (p 2*y))/p 1*v 0 =
      v 0/p 1*(y-p 2*millsRatio (p 2*y)) by ring,
      show (-1+y^2-p 2*y*millsRatio (p 2*y))/p 1*v 1 =
      v 1/p 1*(-1+y^2-p 2*y*millsRatio (p 2*y)) by ring]
  let m (t : ℝ) := millsRatio (a*s*t)
  have hm : Tendsto m atTop (𝓝 0) := by
    simpa [m,Function.comp_def] using mills_atTop.comp (affine_atTop has 0)
  have hpair : Tendsto (fun t : ℝ ↦ (t⁻¹,m t)) atTop (𝓝 ((0:ℝ),(0:ℝ))) :=
    tendsto_inv_atTop_zero.prodMk_nhds hm
  let F (z : ℝ × ℝ) := M*(s*z.1-a*z.2*z.1^2) +
    S*(-z.1^2+1-a*s*z.2*z.1)+C*s*z.2*z.1
  have hF : Continuous F := by unfold F; fun_prop
  have ht : Tendsto (fun t : ℝ ↦ F (t⁻¹,m t)) atTop (𝓝 S) := by
    simpa [F,Function.comp_def] using hF.continuousAt.tendsto.comp hpair
  have hK : Tendsto (fun t : ℝ ↦ k*t⁻¹^2) atTop (𝓝 0) := by simpa using (tendsto_inv_atTop_zero.pow 2).const_mul k
  have hK' : Tendsto (fun t : ℝ ↦ F (t⁻¹,m t)) atTop (𝓝 0) := by
    apply hK.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have hh := hEq (s*t)
    rw [← mul_assoc a s t] at hh
    change M*(s*t-a*m t)+S*(-1+(s*t)^2-a*s*t*m t)+C*(s*t)*m t = k at hh
    rw [← hh]
    dsimp [F]
    rw [mul_pow,hs2,one_mul]
    field_simp [ht.ne'] <;> ring
  have hS : S = 0 := tendsto_nhds_unique ht hK'
  have hv1 : v 1 = 0 := (div_eq_zero_iff.mp hS).resolve_right hw.ne'
  let F₂ (z : ℝ × ℝ) := M*(s-a*z.2*z.1)+C*s*z.2
  have hF₂ : Continuous F₂ := by unfold F₂; fun_prop
  have ht₂ : Tendsto (fun t : ℝ ↦ F₂ (t⁻¹,m t)) atTop (𝓝 (M*s)) := by
    simpa [F₂,Function.comp_def] using hF₂.continuousAt.tendsto.comp hpair
  have hK₂ : Tendsto (fun t : ℝ ↦ k*t⁻¹) atTop (𝓝 0) := by simpa using tendsto_inv_atTop_zero.const_mul k
  have hK₂' : Tendsto (fun t : ℝ ↦ F₂ (t⁻¹,m t)) atTop (𝓝 0) := by
    apply hK₂.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have hh := hEq (s*t)
    rw [hS,zero_mul,add_zero,← mul_assoc a s t] at hh
    change M*(s*t-a*m t)+C*(s*t)*m t = k at hh
    rw [← hh]
    dsimp [F₂]
    field_simp [ht.ne'] <;> ring
  have hM : M = 0 := (mul_eq_zero.mp (tendsto_nhds_unique ht₂ hK₂')).resolve_right hs
  have hv0 : v 0 = 0 := (div_eq_zero_iff.mp hM).resolve_right hw.ne'
  have hk := hEq 0
  simp [hM,hS] at hk
  have h1 := hEq 1
  simp [hM,hS,← hk] at h1
  have hmpos : 0 < millsRatio a := div_pos (phi_pos _) (cdf_pos _)
  have hv2 : v 2 = 0 := h1.resolve_right hmpos.ne'
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

theorem information_posDef {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0) :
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
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp ha (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp ha,gradient_measurable p,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ directDomain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ directDomain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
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
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _

theorem mean_hessian {p : V} (hp : p ∈ directDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

end Asymptotics.SkewNormalInterior
