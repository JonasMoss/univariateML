module

public import Asymptotics.Families.BurrLocal
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Burr

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem density_integral {p : Parameter} (hp : p ∈ reportedDomain) :
    Integrable (fun y ↦ exp (reportedLogDensity y p)) ∧
      (∫ y, exp (reportedLogDensity y p)) = 1 := by
  let := reportedLaw_probability hp
  have h : reportedLaw p univ = 1 := measure_univ
  rw [reportedLaw,law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at h
  change (∫⁻ y, ENNReal.ofReal (exp (reportedLogDensity y p))) = 1 at h
  have hm := (measurable_reportedLogDensity p).exp
  have hi := (lintegral_ofReal_ne_top_iff_integrable hm.aestronglyMeasurable
    (ae_of_all _ fun y ↦ (exp_pos _).le)).mp (h ▸ ENNReal.one_ne_top)
  refine ⟨hi,?_⟩
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun y ↦ (exp_pos _).le) hm.aestronglyMeasurable,
    h,ENNReal.toReal_one]

theorem integral_law_density (p : Parameter) (g : ℝ → ℝ) :
    (∫ y,g y ∂reportedLaw p) = ∫ y, exp (reportedLogDensity y p)*g y := by
  let f := fun y ↦ Real.toNNReal (exp (reportedLogDensity y p))
  have hm : Measurable f := (measurable_reportedLogDensity p).exp.real_toNNReal
  change (∫ y,g y ∂volume.withDensity (fun y ↦ (f y:ℝ≥0∞))) = _
  rw [integral_withDensity_eq_integral_smul hm]
  simp [f,Real.coe_toNNReal _ (exp_pos _).le,NNReal.smul_def,smul_eq_mul]

/-- Twice differentiating normalization along a reported-coordinate line.
The common volume envelope is polynomial times a two-sided exponential;
no finite ordinary moment of the original positive observation is needed. -/
theorem directional_identity {p : Parameter} (hp : p ∈ reportedDomain) (v : Parameter) :
    (∫ y, ⟪score y p,v⟫_ℝ ∂reportedLaw p) = 0 ∧
    (∫ y, (⟪score y p,v⟫_ℝ)^2+⟪hessian y p v,v⟫_ℝ ∂reportedLaw p) = 0 := by
  obtain ⟨R,r,hR,hr,hbox⟩ := exists_box_ball hp
  have hR' : 0 < R := by linarith
  let e := r/(1+‖v‖)
  have he : 0 < e := by unfold e;positivity
  let S := Ioo (-e) e
  have hS : IsOpen S := isOpen_Ioo
  have h0 : (0:ℝ) ∈ S := ⟨by linarith,he⟩
  let q (t : ℝ) := p+t • v
  have hq (t : ℝ) (ht : t ∈ S) : q t ∈ box R := by
    apply hbox
    rw [Metric.mem_closedBall,dist_eq_norm]
    unfold q
    rw [add_sub_cancel_left,norm_smul,Real.norm_eq_abs]
    have ht' : |t| ≤ e := abs_le.mpr ⟨ht.1.le,ht.2.le⟩
    have hh := mul_le_mul_of_nonneg_right ht' (norm_nonneg v)
    have hh' : e*(1+‖v‖) = r := by unfold e;field_simp
    linarith
  let F (t y : ℝ) := exp (reportedLogDensity y (q t))
  let G (t y : ℝ) := F t y*⟪score y (q t),v⟫_ℝ
  let H (t y : ℝ) := F t y*(⟪score y (q t),v⟫_ℝ^2+⟪hessian y (q t) v,v⟫_ℝ)
  have hFm (t : ℝ) : AEStronglyMeasurable (F t) volume :=
    (measurable_reportedLogDensity (q t)).exp.aestronglyMeasurable
  have hprojM (t : ℝ) : Measurable (fun y ↦ ⟪score y (q t),v⟫_ℝ) := by
    have h := (innerSL ℝ v).continuous.measurable.comp (score_measurable (q t))
    convert h using 1
    funext y
    exact real_inner_comm _ _
  have hessM (t : ℝ) : Measurable (fun y ↦ ⟪hessian y (q t) v,v⟫_ℝ) := by
    have h := (innerSL ℝ v).continuous.measurable.comp
      ((ContinuousLinearMap.apply ℝ Parameter v).continuous.measurable.comp (hessian_measurable (q t)))
    convert h using 1
    funext y
    exact real_inner_comm _ _
  have hGm (t : ℝ) : AEStronglyMeasurable (G t) volume :=
    (hFm t).mul (hprojM t).aestronglyMeasurable
  have hHm (t : ℝ) : AEStronglyMeasurable (H t) volume :=
    (hFm t).mul (((hprojM t).pow_const 2).add (hessM t)).aestronglyMeasurable
  have hFdiff (t y : ℝ) (ht : t ∈ S) : HasDerivAt (fun u ↦ F u y) (G t y) t := by
    have hd : HasDerivAt q v t := by
      unfold q
      simpa using ((hasDerivAt_id t).smul_const v).const_add p
    have h := (hasFDerivAt_logDensity (box_domain hR (hq t ht)) y).comp_hasDerivAt t hd
    exact h.exp
  have hGdiff (t y : ℝ) (ht : t ∈ S) : HasDerivAt (fun u ↦ G u y) (H t y) t := by
    have hd : HasDerivAt q v t := by
      unfold q
      simpa using ((hasDerivAt_id t).smul_const v).const_add p
    have h := (hasFDerivAt_score (box_domain hR (hq t ht)) y).comp_hasDerivAt t hd
    have h' := (innerSL ℝ v).hasFDerivAt.comp_hasDerivAt t h
    have hproj : HasDerivAt (fun u ↦ ⟪score y (q u),v⟫_ℝ)
        ⟪hessian y (q t) v,v⟫_ℝ t := by
      change HasDerivAt (fun u ↦ ⟪v,score y (q u)⟫_ℝ) ⟪v,hessian y (q t) v⟫_ℝ t at h'
      simpa only [real_inner_comm v] using h'
    unfold G H
    convert (hFdiff t y ht).mul hproj using 1
    ring
  let A := 18*R^3*‖v‖
  let B := 18*(3*R)^5*‖v‖^2
  let C := R^2*exp 1
  have hA : 0 ≤ A := by unfold A;positivity
  have hB : 0 ≤ B := by unfold B;positivity
  have hC : 0 ≤ C := by unfold C;positivity
  let E (y : ℝ) := exp (-(R⁻¹)^2*|y|)
  have hFi (t : ℝ) (ht : t ∈ S) : Integrable (F t) :=
    (density_integral (box_domain hR (hq t ht))).1
  have hFmean (t : ℝ) (ht : t ∈ S) : (∫ y,F t y) = 1 :=
    (density_integral (box_domain hR (hq t ht))).2
  have hGbound (y t : ℝ) (ht : t ∈ S) : ‖G t y‖ ≤ C*A*((1+|y|)^5*E y) := by
    have hF := density_bound hR (hq t ht) y
    have hS := (abs_real_inner_le_norm (score y (q t)) v).trans
      (mul_le_mul_of_nonneg_right (score_bound hR (hq t ht) y) (norm_nonneg v))
    have hW : 1 ≤ 1+|y| := by linarith [abs_nonneg y]
    have hW' : 1+|y| ≤ (1+|y|)^5 := by
      simpa only [pow_one] using (pow_le_pow_right₀ hW (by norm_num : 1≤(5:ℕ)))
    unfold G
    rw [norm_mul,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    change F t y*|⟪score y (q t),v⟫_ℝ| ≤ _
    have hh : |⟪score y (q t),v⟫_ℝ| ≤ A*(1+|y|) := by unfold A;nlinarith only [hS]
    calc
      _ ≤ (C*E y)*(A*(1+|y|)) :=
        mul_le_mul hF hh (abs_nonneg _) (mul_nonneg hC (exp_pos _).le)
      _ ≤ (C*E y)*(A*(1+|y|)^5) :=
        mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hW' hA) (mul_nonneg hC (exp_pos _).le)
      _ = _ := by ring
  have hHbound (y t : ℝ) (ht : t ∈ S) : ‖H t y‖ ≤ C*(A^2+B)*((1+|y|)^5*E y) := by
    have hF := density_bound hR (hq t ht) y
    have hS := (abs_real_inner_le_norm (score y (q t)) v).trans
      (mul_le_mul_of_nonneg_right (score_bound hR (hq t ht) y) (norm_nonneg v))
    have hH := (abs_real_inner_le_norm (hessian y (q t) v) v).trans
      (mul_le_mul_of_nonneg_right ((hessian y (q t)).le_opNorm v) (norm_nonneg v))
    have hH' := mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right (hessian_bound hR (hq t ht) y) (norm_nonneg v)) (norm_nonneg v)
    have hW : 1 ≤ 1+|y| := by linarith [abs_nonneg y]
    have hW' : (1+|y|)^2 ≤ (1+|y|)^5 := pow_le_pow_right₀ hW (by norm_num)
    have hsB : |⟪score y (q t),v⟫_ℝ| ≤ A*(1+|y|) := by unfold A;nlinarith only [hS]
    have hsB' := pow_le_pow_left₀ (abs_nonneg _) hsB 2
    have hHB : |⟪hessian y (q t) v,v⟫_ℝ| ≤ B*(1+|y|)^5 := by
      unfold B
      nlinarith only [hH,hH']
    have hh : |⟪score y (q t),v⟫_ℝ^2+⟪hessian y (q t) v,v⟫_ℝ| ≤
        (A^2+B)*(1+|y|)^5 := by
      refine (abs_add_le _ _).trans ?_
      rw [abs_pow]
      have h := mul_le_mul_of_nonneg_left hW' (sq_nonneg A)
      nlinarith only [hsB',hHB,h]
    unfold H
    rw [norm_mul,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    change F t y*|⟪score y (q t),v⟫_ℝ^2+⟪hessian y (q t) v,v⟫_ℝ| ≤ _
    calc
      _ ≤ (C*E y)*((A^2+B)*(1+|y|)^5) :=
        mul_le_mul hF hh (abs_nonneg _) (mul_nonneg hC (exp_pos _).le)
      _ = _ := by ring
  have hi₁ : Integrable (fun y ↦ C*A*((1+|y|)^5*E y)) :=
    (integrable_tail_pow 5 (sq_pos_of_pos (inv_pos.mpr hR'))).const_mul _
  have hi₂ : Integrable (fun y ↦ C*(A^2+B)*((1+|y|)^5*E y)) :=
    (integrable_tail_pow 5 (sq_pos_of_pos (inv_pos.mpr hR'))).const_mul _
  have first (t : ℝ) (ht : t ∈ S) : Integrable (G t) ∧ (∫ y,G t y) = 0 := by
    obtain ⟨hi,hd⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le (hS.mem_nhds ht)
      (Eventually.of_forall hFm) (hFi t ht) (hGm t)
      (ae_of_all _ fun y t ht ↦ hGbound y t ht) hi₁
      (ae_of_all _ fun y t ht ↦ hFdiff t y ht)
    have heq : (fun u ↦ ∫ y,F u y) =ᶠ[𝓝 t] fun _ ↦ 1 :=
      (show ∀ᶠ u : ℝ in 𝓝 t, u ∈ S from hS.mem_nhds ht).mono fun u hu ↦ hFmean u hu
    exact ⟨hi,(hd.congr_of_eventuallyEq heq.symm).unique (hasDerivAt_const t (1:ℝ))⟩
  obtain ⟨_,hd₂⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le (hS.mem_nhds h0)
    (Eventually.of_forall hGm) (first 0 h0).1 (hHm 0)
    (ae_of_all _ fun y t ht ↦ hHbound y t ht) hi₂
    (ae_of_all _ fun y t ht ↦ hGdiff t y ht)
  have heq : (fun u ↦ ∫ y,G u y) =ᶠ[𝓝 0] fun _ ↦ 0 :=
    (show ∀ᶠ u : ℝ in 𝓝 0, u ∈ S from hS.mem_nhds h0).mono fun u hu ↦ (first u hu).2
  have hzero := (hd₂.congr_of_eventuallyEq heq.symm).unique (hasDerivAt_const 0 (0:ℝ))
  constructor
  · rw [integral_law_density]
    simpa [G,F,q] using (first 0 h0).2
  · rw [integral_law_density]
    simpa [H,F,q] using hzero

private theorem op_apply (A : Matrix (Fin 3) (Fin 3) ℝ) (v : Parameter) (i : Fin 3) :
    (op A v) i = A i 0*v 0+A i 1*v 1+A i 2*v 2 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_three,add_assoc]

theorem integrable_hessian {p : Parameter} (hp : p ∈ reportedDomain) :
    Integrable (fun y ↦ hessian y p) (reportedLaw p) := by
  let h := localLikelihood hp
  have ht := Metric.mem_closedBall_self h.radius_pos.le (x := p)
  exact h.integrable_envelope.mono' (h.measurable_hessian p ht).aestronglyMeasurable
    (ae_of_all _ fun y ↦ h.bound y p ht)

private theorem entry_eq (p : Parameter) (y : ℝ) (i j : Fin 3) :
    hessianMatrix y p i j = (hessian y p (PiLp.single 2 j (1:ℝ))) i := by
  rw [hessian,op_apply]
  fin_cases j <;> simp

private theorem integrable_entry {p : Parameter} (hp : p ∈ reportedDomain) (i j : Fin 3) :
    Integrable (fun y ↦ hessianMatrix y p i j) (reportedLaw p) := by
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).comp
      (ContinuousLinearMap.apply ℝ Parameter (PiLp.single 2 j (1:ℝ)))
  have h := ev.integrable_comp (integrable_hessian hp)
  exact h.congr (ae_of_all _ fun y ↦ (entry_eq p y i j).symm)

/-- Information in the reported shape1, shape2, scale coordinates. -/
@[expose] noncomputable def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ -(∫ y, hessianMatrix y p i j ∂reportedLaw p)

theorem information_hermitian (p : Parameter) : (information p).IsHermitian := by
  ext i j
  simp only [Matrix.conjTranspose_apply,star_trivial,information]
  congr 1
  apply integral_congr_ae
  exact ae_of_all _ fun y ↦ by fin_cases i <;> fin_cases j <;> rfl

theorem mean_hessian {p : Parameter} (hp : p ∈ reportedDomain) :
    (∫ y,hessian y p ∂reportedLaw p) = -op (information p) := by
  ext v i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).comp
      (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ y,hessian y p ∂reportedLaw p) = _
  rw [← ev.integral_comp_comm (integrable_hessian hp)]
  change (∫ y,(hessian y p v) i ∂reportedLaw p) = _
  simp_rw [hessian,op_apply]
  let f (j : Fin 3) := fun y ↦ hessianMatrix y p i j*v j
  have h (j : Fin 3) : Integrable (f j) (reportedLaw p) := (integrable_entry hp i j).mul_const (v j)
  change (∫ y, (f 0+f 1) y+f 2 y ∂reportedLaw p) = _
  rw [integral_add ((h 0).add (h 1)) (h 2),integral_add' (h 0) (h 1)]
  dsimp only [f]
  simp only [integral_mul_const]
  change _ = -(op (information p) v i)
  rw [op_apply]
  simp [information]
  ring

theorem projection_measurable (p v : Parameter) :
    Measurable (fun y ↦ ⟪score y p,v⟫_ℝ) := by
  have h := (innerSL ℝ v).continuous.measurable.comp (score_measurable p)
  convert h using 1
  funext y
  exact real_inner_comm _ _

theorem projection_memLp {p : Parameter} (hp : p ∈ reportedDomain) (v : Parameter) :
    MemLp (fun y ↦ ⟪score y p,v⟫_ℝ) 2 (reportedLaw p) := by
  obtain ⟨R,r,hR,hr,hbox⟩ := exists_box_ball hp
  have hb := hbox (Metric.mem_closedBall_self hr.le)
  have hw : MemLp (fun y : ℝ ↦ 1+|y|) 2 (reportedLaw p) := by
    rw [memLp_two_iff_integrable_sq (by apply Measurable.aestronglyMeasurable;fun_prop)]
    exact weight_integrable hp 2
  refine (hw.const_mul (18*R^3*‖v‖)).mono' (projection_measurable p v).aestronglyMeasurable ?_
  filter_upwards with y
  rw [Real.norm_eq_abs]
  have h := (abs_real_inner_le_norm (score y p) v).trans
    (mul_le_mul_of_nonneg_right (score_bound hR hb y) (norm_nonneg v))
  nlinarith only [h]

theorem score_variance {p : Parameter} (hp : p ∈ reportedDomain) (v : Parameter) :
    Var[fun y ↦ ⟪score y p,v⟫_ℝ;reportedLaw p] = ⟪op (information p) v,v⟫_ℝ := by
  let := reportedLaw_probability hp
  have hi := projection_memLp hp v
  obtain ⟨hm,hId⟩ := directional_identity hp v
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (innerSL ℝ v).comp (ContinuousLinearMap.apply ℝ Parameter v)
  have he (y : ℝ) : ev (hessian y p) = ⟪hessian y p v,v⟫_ℝ := by
    change ⟪v,hessian y p v⟫_ℝ = _
    exact real_inner_comm _ _
  have hhi : Integrable (fun y ↦ ⟪hessian y p v,v⟫_ℝ) (reportedLaw p) :=
    (ev.integrable_comp (integrable_hessian hp)).congr (ae_of_all _ he)
  have hmean : (∫ y,⟪hessian y p v,v⟫_ℝ ∂reportedLaw p) = -⟪op (information p) v,v⟫_ℝ := by
    simp_rw [← he]
    rw [ev.integral_comp_comm (integrable_hessian hp),mean_hessian hp, map_neg]
    change -⟪v,op (information p) v⟫_ℝ = _
    rw [real_inner_comm v]
  rw [integral_add hi.integrable_sq hhi,hmean] at hId
  rw [variance_eq_sub hi,hm]
  simp only [zero_pow (by decide : 2 ≠ 0),sub_zero]
  change (∫ y,⟪score y p,v⟫_ℝ^2 ∂reportedLaw p) = _
  linarith

private theorem sigmoid_left : Tendsto sigmoid atBot (𝓝 0) := by
  unfold sigmoid
  have h := tendsto_exp_atBot.div (tendsto_const_nhds.add tendsto_exp_atBot)
    (by norm_num : (1:ℝ)+0 ≠ 0)
  change Tendsto (fun t : ℝ ↦ exp t/(1+exp t)) atBot (𝓝 (0/(1+0))) at h
  simpa using h

private theorem sigmoid_right : Tendsto sigmoid atTop (𝓝 1) := by
  have he (t : ℝ) : sigmoid t = 1/(1+exp (-t)) := by
    unfold sigmoid
    rw [exp_neg]
    field_simp
    ring
  rw [show sigmoid = (fun t ↦ 1/(1+exp (-t))) from funext he]
  have h := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot (G := ℝ))
  have h' := (tendsto_const_nhds (x := (1:ℝ))).div (tendsto_const_nhds.add h)
    (by norm_num : (1:ℝ)+0 ≠ 0)
  change Tendsto (fun t : ℝ ↦ 1/(1+exp (-t))) atTop (𝓝 (1/(1+0))) at h'
  simpa using h'

private theorem softplus_left : Tendsto UnivariateML.BurrHeld.softplus atBot (𝓝 0) := by
  unfold UnivariateML.BurrHeld.softplus
  have h := (tendsto_const_nhds (x := (1:ℝ))).add tendsto_exp_atBot
  have h' := (continuousAt_log (by norm_num : (1:ℝ)+0 ≠ 0)).tendsto.comp h
  change Tendsto (fun t : ℝ ↦ log (1+exp t)) atBot (𝓝 (log (1+0))) at h'
  simpa using h'

private theorem softplus_scaled_right :
    Tendsto (fun t : ℝ ↦ UnivariateML.BurrHeld.softplus t*t⁻¹) atTop (𝓝 1) := by
  have h := softplus_left.comp (tendsto_neg_atTop_atBot (G := ℝ))
  have h' := h.mul (tendsto_inv_atTop_zero (𝕜 := ℝ))
  have hh := h'.const_add 1
  refine (show Tendsto (fun t : ℝ ↦ 1+UnivariateML.BurrHeld.softplus (-t)*t⁻¹) atTop (𝓝 1)
    by simpa using hh).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
  rw [softplus_shift]
  field_simp
  ring

/-- Distinct tail growth of the shape and power scores, followed by
nonconstancy of the scale score, gives full score rank. -/
theorem projection_constant {p : Parameter} (hp : p ∈ reportedDomain)
    {v : Parameter} {d : ℝ} (h : ∀ y, ⟪score y p,v⟫_ℝ = d) : v = 0 := by
  have hk : 0 < p 0 := hp.1
  have hc : 0 < p 1 := hp.2.1
  have hs : 0 < p 2 := hp.2.2
  let D := fun t ↦ 1-(p 0+1)*sigmoid t
  have hDleft : Tendsto D atBot (𝓝 1) := by
    have hh := (tendsto_const_nhds (x := (1:ℝ))).sub (sigmoid_left.const_mul (p 0+1))
    simpa [D] using hh
  have hDright : Tendsto D atTop (𝓝 (-(p 0))) := by
    have hh := (tendsto_const_nhds (x := (1:ℝ))).sub (sigmoid_right.const_mul (p 0+1))
    convert hh using 2 <;> simp [D] <;> ring
  have he (t : ℝ) : ((p 0)⁻¹-UnivariateML.BurrHeld.softplus t)*v 0+
      ((p 1)⁻¹+t/(p 1)*D t)*v 1+(-(p 1)/(p 2)*D t)*v 2 = d := by
    let y := log (p 2)+t/(p 1)
    have hd : displacement y p = t/(p 1) := by unfold y displacement;ring
    have hz : lin y p = t := by unfold lin;rw [hd];field_simp
    have hh := h y
    simp [score,PiLp.inner_apply,Fin.sum_univ_three,slope,hz,hd,D,mul_comm] at hh
    simpa [D,mul_comm,mul_left_comm,mul_assoc] using hh
  let f (t : ℝ) := (((p 0)⁻¹-UnivariateML.BurrHeld.softplus t)*t⁻¹)*v 0+
    ((p 1)⁻¹*(t⁻¹+D t))*v 1+((-(p 1)/(p 2)*D t)*t⁻¹)*v 2
  have hEq (t : ℝ) (ht : t ≠ 0) : f t = d*t⁻¹ := by
    have hh := congrArg (fun a : ℝ ↦ a*t⁻¹) (he t)
    unfold f
    field_simp [ht] at hh ⊢
    nlinarith only [hh]
  have hL : Tendsto f atBot (𝓝 ((p 1)⁻¹*v 1)) := by
    have hI := tendsto_inv_atBot_zero (𝕜 := ℝ)
    have h₀ := (((tendsto_const_nhds (x := (p 0)⁻¹)).sub softplus_left).mul hI).mul_const (v 0)
    have h₁ := ((hI.add hDleft).const_mul (p 1)⁻¹).mul_const (v 1)
    have h₂ := ((hDleft.const_mul (-(p 1)/(p 2))).mul hI).mul_const (v 2)
    simpa [f,D] using (h₀.add h₁).add h₂
  have hZero : Tendsto f atBot (𝓝 0) := by
    refine (by simpa using (tendsto_inv_atBot_zero (𝕜 := ℝ)).const_mul d :
      Tendsto (fun t : ℝ ↦ d*t⁻¹) atBot (𝓝 0)).congr' ?_
    filter_upwards [eventually_lt_atBot (0:ℝ)] with t ht
    exact (hEq t ht.ne).symm
  have hv₁ : v 1 = 0 := (mul_eq_zero.mp (tendsto_nhds_unique hL hZero)).resolve_left (inv_ne_zero hc.ne')
  have hR : Tendsto f atTop (𝓝 (-(v 0))) := by
    have hI := tendsto_inv_atTop_zero (𝕜 := ℝ)
    have h₀ := (hI.const_mul (p 0)⁻¹).sub softplus_scaled_right
    have h₀' := h₀.mul_const (v 0)
    have h₂ := ((hDright.const_mul (-(p 1)/(p 2))).mul hI).mul_const (v 2)
    have hh := h₀'.add h₂
    have hh' : Tendsto (fun t : ℝ ↦ (((p 0)⁻¹*t⁻¹-UnivariateML.BurrHeld.softplus t*t⁻¹)*v 0)+
        ((-(p 1)/(p 2)*D t)*t⁻¹)*v 2) atTop (𝓝 (-(v 0))) := by simpa [D] using hh
    refine hh'.congr' (Eventually.of_forall fun t ↦ ?_)
    unfold f
    rw [hv₁]
    ring
  have hZero' : Tendsto f atTop (𝓝 0) := by
    refine (by simpa using (tendsto_inv_atTop_zero (𝕜 := ℝ)).const_mul d :
      Tendsto (fun t : ℝ ↦ d*t⁻¹) atTop (𝓝 0)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    exact (hEq t ht.ne').symm
  have hv₀ : v 0 = 0 := neg_eq_zero.mp (tendsto_nhds_unique hR hZero')
  have hh (t : ℝ) : (-(p 1)/(p 2)*D t)*v 2 = d := by simpa [hv₀,hv₁] using he t
  have hl := hDleft.const_mul (-(p 1)/(p 2)) |>.mul_const (v 2)
  have hr := hDright.const_mul (-(p 1)/(p 2)) |>.mul_const (v 2)
  have hL' : Tendsto (fun t ↦ (-(p 1)/(p 2)*D t)*v 2) atBot (𝓝 d) :=
    tendsto_const_nhds.congr' (Eventually.of_forall fun t ↦ (hh t).symm)
  have hR' : Tendsto (fun t ↦ (-(p 1)/(p 2)*D t)*v 2) atTop (𝓝 d) :=
    tendsto_const_nhds.congr' (Eventually.of_forall fun t ↦ (hh t).symm)
  have h₁ := tendsto_nhds_unique hl hL'
  have h₂ := tendsto_nhds_unique hr hR'
  have hprod : (-(p 1)/(p 2)*v 2)*(1+p 0) = 0 := by nlinarith only [h₁,h₂]
  have hne : 1+p 0 ≠ 0 := by linarith
  have hv₂ : v 2 = 0 :=
    (mul_eq_zero.mp ((mul_eq_zero.mp hprod).resolve_right hne)).resolve_left
      (div_ne_zero (neg_ne_zero.mpr hc.ne') hs.ne')
  ext i
  fin_cases i <;> assumption

theorem projection_continuous (p v : Parameter) : Continuous (fun y ↦ ⟪score y p,v⟫_ℝ) := by
  have he (y : ℝ) : ⟪score y p,v⟫_ℝ =
      ((p 0)⁻¹-UnivariateML.BurrHeld.softplus (lin y p))*v 0+
      ((p 1)⁻¹+displacement y p*slope y p)*v 1+
      (-(p 1)/(p 2)*slope y p)*v 2 := by
    simp [score,PiLp.inner_apply,Fin.sum_univ_three,mul_comm]
  simp_rw [he]
  apply continuous_iff_continuousAt.mpr
  intro y
  unfold slope lin displacement sigmoid UnivariateML.BurrHeld.softplus
  fun_prop (disch := positivity)

theorem directional_variance_pos {p : Parameter} (hp : p ∈ reportedDomain) {v : Parameter} (hv : v ≠ 0) :
    0 < Var[fun y ↦ ⟪score y p,v⟫_ℝ;reportedLaw p] := by
  let := reportedLaw_probability hp
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ reportedLaw p := by
    change volume ≪ volume.withDensity (fun y ↦ ENNReal.ofReal (exp (reportedLogDensity y p)))
    apply withDensity_absolutelyContinuous' ((measurable_reportedLogDensity p).exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae) (projection_continuous p v) continuous_const
  exact hv (projection_constant hp (congrFun he))

theorem information_posDef {p : Parameter} (hp : p ∈ reportedDomain) :
    (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨information_hermitian _,?_⟩
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  have hv : v ≠ 0 := fun h ↦ hx (congrArg WithLp.ofLp h)
  have h := directional_variance_pos hp hv
  rw [score_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at h
  simpa [v] using h

theorem scoreMoments {p : Parameter} (hp : p ∈ reportedDomain) :
    ScoreMoments (reportedLaw p) (fun y ↦ score y p) (information p) :=
  ⟨information_posDef hp,score_measurable p,projection_memLp hp,
    fun v ↦ (directional_identity hp v).1,score_variance hp⟩

end Asymptotics.Burr

end
