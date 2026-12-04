module

public import Asymptotics.Families.SkewStudentRank
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Skew Student score moments and information identity -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewStudentCDF

open StudentSmallDf (weight weight_one weight_continuous weighted_kernel_integrable)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)

def parameter (p : V) (hp : p ∈ physicalDomain) : InteriorPoint V :=
  ⟨physicalDomain,physicalDomain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ physicalDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ physicalDomain ∧
      ∃ a b C B : ℝ, 0 < b ∧ 1/2 < a-b ∧ 0 < C ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*(1+x^2)^(-a)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B*weight b x ∧ ‖gradient x q‖^2 ≤ B*weight b x) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (physicalDomain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ physicalDomain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hsub
  let b := (a-1/2)/2
  have hb : 0<b := by dsimp [b]; linarith
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub hb
  exact ⟨r/2,half_pos hr,hsub,a,b,C,B,hb,by dsimp [b]; linarith,hC,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ physicalDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ gradient_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q hq ↦ hessian_measurable (hball hq),
    fun x ↦ B*weight b x,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  letI := probability hp
  exact (weight_integrable_of_compact hp (Metric.mem_closedBall_self hr.le) hC.le hab hD).const_mul B

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ physicalDomain) (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply ((weight_integrable_of_compact hp hpk hC.le hab hD).const_mul B).mono'
    ((scoreCoord_continuous hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖ ≤ B*weight b x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  exact (by simpa [Real.norm_eq_abs,sq_abs] using pow_le_pow_left₀ (norm_nonneg _) hi 2 :
    (scoreCoord x p i)^2 ≤ ‖gradient x p‖^2).trans (hE x p hpk).2

theorem scoreCoord_memLp {p : V} (hp : p ∈ physicalDomain) (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p := by
  have h := (log_deriv x hp).exp
  rw [logDensity, exp_log (density_pos x hp)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [physicalDomain_open.mem_nhds hp] with q hq
  rw [logDensity,exp_log (density_pos x hq)]

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private noncomputable def scoreDensityDeriv (q : V) (x : ℝ) : V →L[ℝ] V :=
  density x q • (hessian x q + (innerSL ℝ (gradient x q)).smulRight (gradient x q))

private theorem scoreDensity_deriv (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    HasFDerivAt (fun q ↦ scoreDensity q x) (scoreDensityDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp)
  refine h.congr_fderiv ?_
  ext v
  simp [scoreDensityDeriv,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm]

private theorem scoreDensity_measurable {q : V} (hq : q ∈ physicalDomain) :
    Measurable (scoreDensity q) :=
  (density_measurable hq).smul (gradient_measurable hq)

private theorem scoreDensityDeriv_measurable {q : V} (hq : q ∈ physicalDomain) :
    Measurable (scoreDensityDeriv q) := by
  have hg := gradient_measurable hq
  have hh := hessian_measurable hq
  have hinner : Measurable (fun x ↦ innerSL ℝ (gradient x q)) :=
    (innerSL ℝ).continuous.measurable.comp hg
  have hrank : Measurable (fun x ↦ (innerSL ℝ (gradient x q)).smulRight (gradient x q)) := by
    have hc : Continuous (fun x ↦ gradient x q) :=
      (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
        (continuous_pi fun i ↦ scoreCoord_continuous hq i)
    apply Continuous.measurable
    exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hc)).clm_apply hc
  exact (density_measurable hq).smul (hh.add hrank)

theorem centered_score {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (fun x ↦ density x q) volume := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact (density_measurable (hball hq)).aestronglyMeasurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((density_measurable hp).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*(1+B)*(weight b x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable hab).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    have hnorm : ‖gradient x q‖ ≤ (1+B)*weight b x := by
      have hh := (hE x q hq).2
      have h := sq_nonneg (‖gradient x q‖-1)
      nlinarith only [hh,h,weight_one hb.le x,norm_nonneg (gradient x q)]
    have hinner : ‖innerSL ℝ (gradient x q)‖ = ‖gradient x q‖ := innerSL_apply_norm ℝ _
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ (hball hq)).le),hinner]
    calc
      _ ≤ (C*(1+x^2)^(-a))*((1+B)*weight b x) :=
        mul_le_mul (hD x q hq) hnorm (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ physicalDomain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    hfm (density_integrable hpD)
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
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable hp).ennreal_ofReal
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

private theorem rankOne_measurable {p : V} (hp : p∈physicalDomain) : Measurable (fun x ↦ rankOne x p) := by
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous hp i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply ((weight_integrable_of_compact hp hpk hC.le hab hD).const_mul B).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  exact (hE x p hpk).2

theorem hessian_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply ((weight_integrable_of_compact hp hpk hC.le hab hD).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  exact (hE x p hpk).1

theorem gradient_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  letI := probability hp
  apply ((weight_integrable_of_compact hp hpk hC.le hab hD).const_mul (1+B)).mono'
    (gradient_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  have hh := (hE x p hpk).2
  change ‖gradient x p‖ ≤ (1+B)*weight b x
  nlinarith only [hh,sq_nonneg (‖gradient x p‖-1),weight_one hb.le x]

/-- The information identity from the derivative of the centered score.
Both derivatives under the Lebesgue integral have a common integrable
polynomially weighted Student kernel envelope. -/
theorem mean_hessian_rankOne {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B)*(weight b x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable hab).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖scoreDensityDeriv q x‖ ≤ E x := by
    unfold scoreDensityDeriv E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ (hball hq)).le)]
    change density x q * ‖hessian x q+rankOne x q‖ ≤ _
    have hsum : ‖hessian x q+rankOne x q‖ ≤ (B+B)*weight b x := by
      refine (norm_add_le _ _).trans ?_
      rw [norm_rankOne]
      linarith only [(hE x q hq).1,(hE x q hq).2]
    calc
      _ ≤ (C*(1+x^2)^(-a))*((B+B)*weight b x) :=
        mul_le_mul (hD x q hq) hsum (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hFint : Integrable (scoreDensity p) := by
    have hh := gradient_integrable hp
    rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable hp).ennreal_ofReal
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
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable (hball hq)).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x q)).toReal = density x q :=
      ENNReal.toReal_ofReal (density_pos _ (hball hq)).le
    simpa only [he,scoreDensity] using hh
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x, hessian x p+rankOne x p ∂law p) = 0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable hp).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ hp).le
    simpa only [he,scoreDensityDeriv,rankOne] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ physicalDomain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ physicalDomain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ physicalDomain) (i : Fin 4) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ physicalDomain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,scoreCoord]
  change covariance (fun x ↦ ∑ i : Fin 4, scoreCoord x p i*v i) (fun x ↦ ∑ i : Fin 4,scoreCoord x p i*v i) (law p) = _
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


theorem information_posDef {p : V} (hp : p ∈ physicalDomain) :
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
    (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ physicalDomain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ physicalDomain) (i j : Fin 4) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 4, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 4, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,scoreCoord,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _

theorem mean_hessian {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]


end Asymptotics.SkewStudentCDF
