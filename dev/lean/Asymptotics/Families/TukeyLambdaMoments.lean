module

public import Asymptotics.Families.TukeyLambdaLocal
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

/-! # Tukey lambda score moments, centering and covariance -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open StudentSmallDf (weight weighted_kernel_integrable weight_one weight_continuous)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 3)

theorem scoreCoord_continuous {p : V} (hp : p∈domain) (i : Fin 3) :
    Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 _ i).comp (gradient_continuous hp)

theorem gradient_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ gradient x p) :=
  (gradient_continuous hp).measurable

theorem joint_envelopes {p : V} (hp : p∈domain) :
    ∃ r>0, Metric.closedBall p r⊆domain ∧ ∃ C B : ℝ, 0<C ∧ 0<B ∧
      (∀ x q,q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-1:ℝ)) ∧
      (∀ x q,q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight (1/8:ℝ) x) ∧
      (∀ x q,q∈Metric.closedBall p r → ‖hessian x q‖≤B*weight (1/8:ℝ) x) := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  obtain ⟨M,hM⟩ := hK.exists_bound_of_continuousOn
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousOn
  obtain ⟨H,hH⟩ := hK.exists_bound_of_continuousOn
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn.log
      (fun q hq ↦ (hball hq).1.ne'))
  let C := 513*exp (|H|)*(2*(1+|M|^2+exp (|H|)^2))
  refine ⟨r,hr,hball,C,B,by dsimp [C]; positivity,hB,?_,hE,hL⟩
  intro x q hq
  have hm : |q 0|≤|M| := (hM q hq).trans (le_abs_self M)
  have hh : |log (q 1)|≤|H| := (hH q hq).trans (le_abs_self H)
  have h := compact_radial (abs_nonneg M) (abs_nonneg H) (truth_fit (hball hq)) hm hh x
  simpa [C,rpow_neg_one,div_eq_mul_inv] using h

theorem weight_integrable {p : V} (hp : p∈domain) {b : ℝ} (hb : b<1/2) :
    Integrable (weight b) (law p) := by
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  rw [withDensity_integrable_iff hp]
  apply ((weighted_kernel_integrable (b:=b) (a:=1) (by linarith)).const_mul C).mono'
    ((truth_density_continuous hp).mul (weight_continuous b)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*weight b x‖≤_
  rw [Real.norm_of_nonneg (mul_nonneg (truth_density_pos hp x).le (show 0≤weight b x from rpow_nonneg (by positivity) _))]
  calc
    _ ≤ (C*(1+x^2)^(-1:ℝ))*weight b x :=
      mul_le_mul_of_nonneg_right (hD x p (Metric.mem_closedBall_self hr.le)) (rpow_nonneg (by positivity) _)
    _ = _ := by ring

theorem gradient_integrable {p : V} (hp : p∈domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hsub,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  exact ((weight_integrable hp (b:=1/8) (by norm_num)).const_mul B).mono' (gradient_continuous hp).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le))

theorem scoreCoord_square_integrable {p : V} (hp : p∈domain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hsub,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp (b:=1/4) (by norm_num)).const_mul (B^2)).mono'
    ((scoreCoord_continuous hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖≤B^2*weight (1/4:ℝ) x
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (gradient x p) i
  change ‖scoreCoord x p i‖ ≤ ‖gradient x p‖ at hi
  have hh := pow_le_pow_left₀ (norm_nonneg _) (hi.trans (hE x p (Metric.mem_closedBall_self hr.le))) 2
  rw [Real.norm_eq_abs,sq_abs] at hh
  nlinarith only [hh,show (B*weight (1/8:ℝ) x)^2=B^2*weight (1/4:ℝ) x by rw [mul_pow,weight_power]; norm_num]

theorem scoreCoord_memLp {p : V} (hp : p∈domain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p∈domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  by
    have h := (log_deriv hp x).exp
    have he : (fun q ↦ exp (logDensity x q)) =ᶠ[𝓝 p] density x := by
      filter_upwards [domain_open.mem_nhds hp] with q hq
      rw [logDensity_eq hq,exp_log (truth_density_pos hq x)]
    have hh := h.congr_of_eventuallyEq he.symm
    rw [logDensity_eq hp,exp_log (truth_density_pos hp x)] at hh
    exact hh

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • gradient x q

private theorem scoreDensity_measurable {q : V} (hq : q∈domain) : Measurable (scoreDensity q) :=
  (truth_density_continuous hq).measurable.smul (gradient_measurable hq)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfm (q : V) (hq : q∈K) : Measurable (fun x ↦ density x q) := (truth_density_continuous (hball hq)).measurable
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    (((truth_density_continuous hp).measurable).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*B*(weight (1/8:ℝ) x*(1+x^2)^(-1:ℝ))
  have hEi : Integrable E := (weighted_kernel_integrable (b:=1/8) (a:=1) (by norm_num)).const_mul (C*B)
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (truth_density_pos (hball hq) x).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-1:ℝ))*(B*weight (1/8:ℝ) x) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ domain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Filter.eventually_of_mem (Metric.closedBall_mem_nhds p hr) fun q hq ↦ (hfm q hq).aestronglyMeasurable) ((density_integrable_integral hpD).1)
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact (density_integrable_integral (hball hq)).2
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law,integral_withDensity_eq_integral_toReal_smul ((truth_density_continuous hp).measurable).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (truth_density_pos hp _).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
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

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x,scoreCoord x p i ∂law p)=0 at h
  exact h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin 3, scoreCoord x p i*v i)
    (fun x ↦ ∑ j : Fin 3, scoreCoord x p j*v j) (law p) = _
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring


end Asymptotics.TukeyLambdaRegular
