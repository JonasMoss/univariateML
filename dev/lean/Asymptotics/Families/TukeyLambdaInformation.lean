module

public import Asymptotics.Families.TukeyLambdaRank
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false

/-! # Positive information and expectation Hessian for Tukey lambda -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open StudentSmallDf (weight weighted_kernel_integrable weight_one weight_continuous)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 3)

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
  have hc := gradient_continuous hp
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl



noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ rankOne x p) := by
  have hc := gradient_continuous hp
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp (b:=1/4) (by norm_num)).const_mul (B^2)).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hE x p (Metric.mem_closedBall_self hr.le)) 2
  convert h using 1
  rw [mul_pow,weight_power]; norm_num

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp (b:=1/8) (by norm_num)).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  exact hL x p (Metric.mem_closedBall_self hr.le)

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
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
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _


noncomputable def weightedScore (q : V) (x : ℝ) := density x q • gradient x q
noncomputable def weightedDeriv (q : V) (x : ℝ) :=
  density x q • (hessian x q + rankOne x q)

theorem weightedScore_measurable {q : V} (hq : q∈domain) : Measurable (weightedScore q) :=
  (truth_density_continuous hq).measurable.smul (gradient_measurable hq)

theorem weightedDeriv_measurable {q : V} (hq : q∈domain) : Measurable (weightedDeriv q) :=
  (truth_density_continuous hq).measurable.smul ((hessian_measurable hq).add (rankOne_measurable hq))

theorem weightedScore_deriv (x : ℝ) {p : V} (hp : p∈domain)
    :
    HasFDerivAt (fun q ↦ weightedScore q x) (weightedDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv hp x)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDeriv,rankOne,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul]

theorem weightedScore_centered {p : V} (hp : p∈domain) : (∫ x,weightedScore p x)=0 := by
  have h := centered_score hp
  rw [law,integral_withDensity_eq_integral_toReal_smul (truth_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
  simpa [weightedScore,ENNReal.toReal_ofReal (truth_density_pos hp _).le] using h

theorem weightedScore_integrable {p : V} (hp : p∈domain) : Integrable (weightedScore p) := by
  have hh := gradient_integrable hp
  rw [law,integrable_withDensity_iff_integrable_smul' (truth_density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
  change Integrable (fun x ↦ density x p • gradient x p)
  simpa only [ENNReal.toReal_ofReal (truth_density_pos hp _).le] using hh

theorem mean_hessian_rankOne {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p)=-(∫ x,rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  let E (x : ℝ) := C*(B+B^2)*(weight (1/4:ℝ) x*(1+x^2)^(-1:ℝ))
  have hEi : Integrable E := (weighted_kernel_integrable (a:=1) (b:=1/4) (by norm_num)).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q∈K) : ‖weightedDeriv q x‖≤E x := by
    unfold weightedDeriv E
    rw [norm_smul,Real.norm_of_nonneg (truth_density_pos (hball hq) x).le]
    refine (mul_le_mul_of_nonneg_left (norm_add_le _ _) (truth_density_pos (hball hq) x).le).trans ?_
    have hh := hL x q hq
    have hg := pow_le_pow_left₀ (norm_nonneg _) (hE x q hq) 2
    rw [mul_pow,weight_power] at hg
    norm_num at hg
    rw [norm_rankOne]
    have hweight : weight (1/8:ℝ) x≤weight (1/4:ℝ) x :=
      Real.rpow_le_rpow_of_exponent_le (by nlinarith [sq_nonneg x]) (by norm_num)
    have hsum : ‖hessian x q‖+‖gradient x q‖^2≤(B+B^2)*weight (1/4:ℝ) x := by
      linarith [mul_le_mul_of_nonneg_left hweight hB.le]
    calc
      _ ≤ (C*(1+x^2)^(-1:ℝ))*((B+B^2)*weight (1/4:ℝ) x) :=
        mul_le_mul (hD x q hq) hsum (by positivity) (by positivity)
      _ = _ := by ring
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := weightedScore) (F' := weightedDeriv) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Filter.eventually_of_mem (Metric.closedBall_mem_nhds p hr) fun q hq ↦
      (weightedScore_measurable (hball hq)).aestronglyMeasurable)
    (weightedScore_integrable hp) (weightedDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ weightedScore_deriv x (hball hq))
  have hEq : (fun q ↦ ∫ x,weightedScore q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact weightedScore_centered (hball hq)
  have hz := (h.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x,hessian x p+rankOne x p ∂law p)=0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (truth_density_continuous hp).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [weightedDeriv,ENNReal.toReal_ofReal (truth_density_pos hp _).le] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

theorem information_symmetric {p : V} (hp : p∈domain) (v w : V) :
    ⟪op (information p) v,w⟫_ℝ=⟪op (information p) w,v⟫_ℝ := by
  rw [← integral_rankOne_eq hp,ContinuousLinearMap.integral_apply (rankOne_integrable hp) v,
    ContinuousLinearMap.integral_apply (rankOne_integrable hp) w]
  have hv := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have hw := (ContinuousLinearMap.apply ℝ V w).integrable_comp (rankOne_integrable hp)
  change Integrable (fun x ↦ rankOne x p v) (law p) at hv
  change Integrable (fun x ↦ rankOne x p w) (law p) at hw
  rw [real_inner_comm w (∫ x,rankOne x p v ∂law p),real_inner_comm v (∫ x,rankOne x p w ∂law p)]
  change (innerSL ℝ w) (∫ x,rankOne x p v ∂law p) =
    (innerSL ℝ v) (∫ x,rankOne x p w ∂law p)
  rw [← (innerSL ℝ w).integral_comp_comm hv,← (innerSL ℝ v).integral_comp_comm hw]
  apply integral_congr_ae
  filter_upwards [] with x
  simp [rankOne,ContinuousLinearMap.smulRight_apply,real_inner_smul_right,real_inner_comm w,
    real_inner_comm v, mul_comm]

theorem information_positive {p : V} (hp : p∈domain) (v : V) (hv : v≠0) :
    0<⟪op (information p) v,v⟫_ℝ := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  exact (Matrix.posDef_iff_dotProduct_mulVec.mp (information_posDef hp)).2 (x := v.ofLp)
    (fun h ↦ hv (WithLp.ofLp_injective 2 h))

end Asymptotics.TukeyLambdaRegular
