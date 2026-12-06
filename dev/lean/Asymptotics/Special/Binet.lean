module

public import Asymptotics.Vendor.BinetReal
public import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.MeasureTheory.Integral.Bochner.Basic

import Mathlib.Analysis.Asymptotics.SpecificAsymptotics
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.SpecialFunctions.ExpDeriv
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.Calculus.IteratedDeriv.Defs
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.FDeriv.Analytic

set_option linter.style.header false

public section
open Set MeasureTheory Filter Topology

namespace Asymptotics.Binet

noncomputable def remainder (x : ℝ) : ℝ :=
  Real.log (Real.Gamma x) - ((x - 1/2) * Real.log x - x + Real.log (2 * Real.pi) / 2)

noncomputable def kernel (t : ℝ) : ℝ :=
  if t = 0 then 1/12 else ((Real.exp t - 1)⁻¹ - t⁻¹ + 1/2) / t

private noncomputable def A := dslope Real.exp 0
private noncomputable def B := dslope A 0
private noncomputable def C := dslope B 0

private theorem exp_series :
    HasFPowerSeriesAt Real.exp (NormedSpace.expSeries ℝ ℝ) 0 := by
  rw [Real.exp_eq_exp_ℝ]
  exact NormedSpace.hasFPowerSeriesAt_exp_zero_of_radius_pos (by
    rw [NormedSpace.expSeries_radius_eq_top]; simp)

private theorem A_zero : A 0 = 1 := by
  simp [A]

private theorem B_zero : B 0 = 1/2 := by
  rw [B, dslope_same, A, exp_series.dslope_fslope.deriv]
  change (NormedSpace.expSeries ℝ ℝ).fslope.coeff 1 = _
  rw [FormalMultilinearSeries.coeff_fslope]
  change (NormedSpace.expSeries ℝ ℝ 2 fun _ ↦ 1) = _
  rw [NormedSpace.expSeries_apply_eq_div]
  norm_num

private theorem C_zero : C 0 = 1/6 := by
  rw [C, dslope_same, B, A, exp_series.dslope_fslope.dslope_fslope.deriv]
  change (NormedSpace.expSeries ℝ ℝ).fslope.fslope.coeff 1 = _
  rw [FormalMultilinearSeries.coeff_fslope, FormalMultilinearSeries.coeff_fslope]
  change (NormedSpace.expSeries ℝ ℝ 3 fun _ ↦ 1) = _
  rw [NormedSpace.expSeries_apply_eq_div]
  norm_num

private theorem A_identity (t : ℝ) : t * A t = Real.exp t - 1 := by
  simpa [A] using sub_smul_dslope Real.exp 0 t

private theorem B_identity (t : ℝ) : t * B t = A t - 1 := by
  simpa [B, A_zero] using sub_smul_dslope A 0 t

private theorem C_identity (t : ℝ) : t * C t = B t - 1/2 := by
  simpa [C, B_zero] using sub_smul_dslope B 0 t

private theorem A_ne_zero (t : ℝ) : A t ≠ 0 := by
  by_cases ht : t = 0
  · simp [ht, A_zero]
  · intro h
    have he := A_identity t
    rw [h, mul_zero] at he
    apply ht
    apply Real.exp_injective
    rw [Real.exp_zero]
    linarith

private theorem kernel_eq_dslope (t : ℝ) : kernel t = (B t / 2 - C t) / A t := by
  by_cases ht : t = 0
  · norm_num [ht, kernel, A_zero, B_zero, C_zero]
  rw [kernel, ite_eq_right ht]
  have ha := A_identity t
  have hb := B_identity t
  have hc := C_identity t
  have he : Real.exp t - 1 ≠ 0 := by rw [← ha]; exact mul_ne_zero ht (A_ne_zero t)
  rw [← ha]
  field_simp [ht, A_ne_zero t]
  nlinarith [congrArg (fun x : ℝ ↦ t*x) hc, congrArg (fun x : ℝ ↦ t*x) hb]

theorem kernel_analytic (t : ℝ) : AnalyticAt ℝ kernel t := by
  rw [show kernel = fun x ↦ (B x / 2 - C x) / A x from funext kernel_eq_dslope]
  have ha : AnalyticAt ℝ A t := (analyticAt_rexp (x := t)).dslope 0
  have hb : AnalyticAt ℝ B t := ha.dslope 0
  have hc : AnalyticAt ℝ C t := hb.dslope 0
  exact ((hb.div_const).sub hc).div ha (A_ne_zero t)

theorem kernel_even (t : ℝ) : kernel (-t) = kernel t := by
  by_cases ht : t = 0
  · simp [ht]
  have he : Real.exp t ≠ 1 := by
    intro h
    exact ht (Real.exp_injective (h.trans Real.exp_zero.symm))
  rw [kernel, kernel, ite_eq_right (neg_ne_zero.mpr ht), ite_eq_right ht, Real.exp_neg]
  field_simp [ht, he, Real.exp_ne_zero]
  ring

theorem kernel_deriv_odd (t : ℝ) : deriv kernel (-t) = -deriv kernel t := by
  have he : (fun x ↦ kernel (-x)) = kernel := funext kernel_even
  have h := congrArg (fun f : ℝ → ℝ ↦ deriv f t) he
  rw [deriv_comp_neg] at h
  linarith

theorem kernel_first_zero : deriv kernel 0 = 0 := by
  have h := kernel_deriv_odd 0
  simp only [neg_zero] at h
  linarith

theorem kernel_second_even (t : ℝ) : deriv (deriv kernel) (-t) = deriv (deriv kernel) t := by
  have he : (fun x ↦ deriv kernel (-x)) = fun x ↦ -deriv kernel x := funext kernel_deriv_odd
  have h := congrArg (fun f : ℝ → ℝ ↦ deriv f t) he
  rw [deriv_comp_neg] at h
  change -deriv (deriv kernel) (-t) = deriv (-deriv kernel) t at h
  rw [deriv.neg] at h
  linarith

private noncomputable def tailE (t : ℝ) := Real.exp (-t)
private noncomputable def tailV (t : ℝ) := (1-tailE t)⁻¹
private noncomputable def tailU (t : ℝ) := t⁻¹

private theorem tailE_deriv (t : ℝ) : HasDerivAt tailE (-tailE t) t := by
  change HasDerivAt (fun x : ℝ ↦ Real.exp (-x)) (-Real.exp (-t)) t
  simpa using (hasDerivAt_id t).neg.exp

private theorem tailU_deriv {t : ℝ} (ht : t ≠ 0) :
    HasDerivAt tailU (-(tailU t)^2) t := by
  convert (hasDerivAt_id t).inv ht using 1 <;> first | rfl | simp [tailU, inv_pow, div_eq_mul_inv]

private theorem tailV_deriv {t : ℝ} (ht : 0 < t) :
    HasDerivAt tailV (-tailE t * (tailV t)^2) t := by
  have h : tailE t < 1 := by
    unfold tailE
    rw [← Real.exp_zero]
    exact Real.exp_lt_exp.mpr (by linarith)
  convert ((tailE_deriv t).const_sub 1).inv (sub_ne_zero.mpr h.ne') using 1 <;>
    first | rfl | simp [tailV, inv_pow, div_eq_mul_inv]

private theorem kernel_tail {t : ℝ} (ht : 0 < t) :
    kernel t = (tailE t * tailV t - tailU t + 1/2) * tailU t := by
  rw [kernel, ite_eq_right ht.ne']
  have he : Real.exp t ≠ 1 := by
    rw [← Real.exp_zero]
    exact Real.exp_lt_exp.mpr ht |>.ne'
  unfold tailV tailU tailE
  rw [Real.exp_neg]
  field_simp [ht.ne', he, Real.exp_ne_zero]

private noncomputable def tailF (t : ℝ) :=
  tailE t * tailV t - tailU t + 1/2
private noncomputable def tailF₁ (t : ℝ) :=
  -tailE t * tailV t - (tailE t)^2 * (tailV t)^2 + (tailU t)^2
private noncomputable def tailF₂ (t : ℝ) :=
  tailE t * tailV t + 3*(tailE t)^2*(tailV t)^2 +
    2*(tailE t)^3*(tailV t)^3 - 2*(tailU t)^3

private theorem tailF_deriv {t : ℝ} (ht : 0 < t) :
    HasDerivAt tailF (tailF₁ t) t := by
  have h := (((tailE_deriv t).mul (tailV_deriv ht)).sub (tailU_deriv ht.ne')).add_const (1/2)
  convert h using 1 <;> first | rfl | (unfold tailF₁; ring)

private theorem tailF₁_deriv {t : ℝ} (ht : 0 < t) :
    HasDerivAt tailF₁ (tailF₂ t) t := by
  have he := tailE_deriv t
  have hv := tailV_deriv ht
  have hu := tailU_deriv ht.ne'
  have h := ((he.neg.mul hv).sub ((he.pow 2).mul (hv.pow 2))).add (hu.pow 2)
  convert h using 1 <;> first | rfl | (unfold tailF₂; simp only [Pi.neg_apply, Pi.pow_apply]; ring)

private theorem kernel_deriv_tail {t : ℝ} (ht : 0 < t) :
    deriv kernel t = tailF₁ t * tailU t - tailF t * (tailU t)^2 := by
  have h := (tailF_deriv ht).mul (tailU_deriv ht.ne')
  have he : (tailF * tailU) =ᶠ[𝓝 t] kernel := by
    filter_upwards [Ioi_mem_nhds ht] with x hx
    exact (kernel_tail hx).symm
  rw [← he.deriv_eq, h.deriv]
  ring

private theorem kernel_second_tail {t : ℝ} (ht : 0 < t) :
    deriv (deriv kernel) t =
      tailF₂ t * tailU t - 2*tailF₁ t*(tailU t)^2 + 2*tailF t*(tailU t)^3 := by
  have hu := tailU_deriv ht.ne'
  have h := ((tailF₁_deriv ht).mul hu).sub ((tailF_deriv ht).mul (hu.pow 2))
  have he : (fun x ↦ tailF₁ x * tailU x - tailF x * (tailU x)^2) =ᶠ[𝓝 t] deriv kernel := by
    filter_upwards [Ioi_mem_nhds ht] with x hx
    exact (kernel_deriv_tail hx).symm
  rw [← he.deriv_eq]
  change deriv (tailF₁ * tailU - tailF * tailU^2) t = _
  rw [h.deriv]
  simp only [Pi.pow_apply]
  ring

private theorem tailE_limit : Tendsto tailE atTop (𝓝 0) :=
  Real.tendsto_exp_neg_atTop_nhds_zero

private theorem tailU_limit : Tendsto tailU atTop (𝓝 0) :=
  tendsto_inv_atTop_zero

private theorem tailV_limit : Tendsto tailV atTop (𝓝 1) := by
  have h : Tendsto (fun t ↦ 1 - tailE t) atTop (𝓝 1) := by
    simpa using tendsto_const_nhds.sub tailE_limit
  change Tendsto (fun t ↦ (1-tailE t)⁻¹) atTop (𝓝 1)
  simpa using h.inv₀ (by norm_num : (1 : ℝ) ≠ 0)

private theorem tailF_limit : Tendsto tailF atTop (𝓝 (1/2)) := by
  unfold tailF
  convert ((tailE_limit.mul tailV_limit).sub tailU_limit).add_const (1/2 : ℝ) using 1; norm_num

private theorem tailF₁_limit : Tendsto tailF₁ atTop (𝓝 0) := by
  unfold tailF₁
  simpa using ((tailE_limit.neg.mul tailV_limit).sub
    ((tailE_limit.pow 2).mul (tailV_limit.pow 2))).add (tailU_limit.pow 2)

private theorem tailF₂_limit : Tendsto tailF₂ atTop (𝓝 0) := by
  unfold tailF₂
  simpa using (((tailE_limit.mul tailV_limit).add
    (((tailE_limit.pow 2).const_mul 3).mul (tailV_limit.pow 2))).add
    (((tailE_limit.pow 3).const_mul 2).mul (tailV_limit.pow 3))).sub
    ((tailU_limit.pow 3).const_mul 2)

theorem kernel_limit : Tendsto kernel atTop (𝓝 0) := by
  have h : Tendsto (fun t ↦ tailF t * tailU t) atTop (𝓝 0) := by
    simpa using tailF_limit.mul tailU_limit
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact (kernel_tail ht).symm

theorem kernel_deriv_limit : Tendsto (deriv kernel) atTop (𝓝 0) := by
  have h : Tendsto (fun t ↦ tailF₁ t * tailU t - tailF t * (tailU t)^2) atTop (𝓝 0) := by
    simpa using (tailF₁_limit.mul tailU_limit).sub (tailF_limit.mul (tailU_limit.pow 2))
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact (kernel_deriv_tail ht).symm

theorem kernel_second_limit : Tendsto (deriv (deriv kernel)) atTop (𝓝 0) := by
  have h : Tendsto (fun t ↦ tailF₂ t * tailU t - 2*tailF₁ t*(tailU t)^2 +
      2*tailF t*(tailU t)^3) atTop (𝓝 0) := by
    simpa using ((tailF₂_limit.mul tailU_limit).sub
      ((tailF₁_limit.const_mul 2).mul (tailU_limit.pow 2))).add
      ((tailF_limit.const_mul 2).mul (tailU_limit.pow 3))
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
  exact (kernel_second_tail ht).symm

private theorem bounded_of_even_norm {f : ℝ → ℝ} (hc : Continuous f)
    (he : ∀ x, ‖f (-x)‖ = ‖f x‖) (hl : Tendsto f atTop (𝓝 0)) :
    ∃ M : ℝ, 0 ≤ M ∧ ∀ x, ‖f x‖ ≤ M := by
  have hb : Bornology.IsBounded (range (fun x ↦ ‖f x‖)) :=
    (hc.norm.isBounded_range_iff_isBigO_atTop_of_even he).mpr (Filter.Tendsto.isBigO_one ℝ hl.norm)
  obtain ⟨M,hM⟩ := isBounded_iff_forall_norm_le.mp hb
  refine ⟨max 0 M, le_max_left _ _, fun x ↦ ?_⟩
  have hx := hM ‖f x‖ (mem_range_self x)
  simpa only [Real.norm_eq_abs, abs_abs] using hx.trans (le_max_right 0 M)

theorem kernel_bounded : ∃ M : ℝ, 0 ≤ M ∧ ∀ t, ‖kernel t‖ ≤ M :=
  bounded_of_even_norm (continuous_iff_continuousAt.mpr fun t ↦ (kernel_analytic t).continuousAt)
    (fun t ↦ by rw [kernel_even]) kernel_limit

theorem kernel_deriv_bounded : ∃ M : ℝ, 0 ≤ M ∧ ∀ t, ‖deriv kernel t‖ ≤ M :=
  bounded_of_even_norm
    (continuous_iff_continuousAt.mpr fun t ↦ (kernel_analytic t).deriv.continuousAt)
    (fun t ↦ by rw [kernel_deriv_odd, norm_neg]) kernel_deriv_limit

theorem kernel_second_bounded : ∃ M : ℝ, 0 ≤ M ∧ ∀ t, ‖deriv (deriv kernel) t‖ ≤ M :=
  bounded_of_even_norm
    (continuous_iff_continuousAt.mpr fun t ↦ (kernel_analytic t).deriv.deriv.continuousAt)
    (fun t ↦ by rw [kernel_second_even]) kernel_second_limit

noncomputable def transform (a : ℝ) : ℝ :=
  ∫ u in Ioi (0 : ℝ), Real.exp (-u) * kernel (a*u)

private theorem exp_power_integrable (k : ℕ) :
    Integrable (fun u : ℝ ↦ Real.exp (-u)*u^k) (volume.restrict (Ioi 0)) := by
  change IntegrableOn (fun u : ℝ ↦ Real.exp (-u)*u^k) (Ioi 0)
  have h := Real.GammaIntegral_convergent (s := (k : ℝ)+1) (by positivity)
  simpa only [add_sub_cancel_right, Real.rpow_natCast] using h

private theorem weighted_integrable {f : ℝ → ℝ} (hc : Continuous f)
    {M : ℝ} (hb : ∀ t, ‖f t‖ ≤ M) (k : ℕ) (a : ℝ) :
    Integrable (fun u : ℝ ↦ Real.exp (-u)*u^k*f (a*u)) (volume.restrict (Ioi 0)) := by
  apply ((exp_power_integrable k).mul_const M).mono'
  · exact (continuous_id.neg.rexp.mul (continuous_id.pow k) |>.mul
      (hc.comp (continuous_const.mul continuous_id))).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    have hu' : 0 ≤ u := le_of_lt hu
    rw [norm_mul, Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (Real.exp_pos _).le (pow_nonneg hu' _))]
    exact mul_le_mul_of_nonneg_left (hb _) (mul_nonneg (Real.exp_pos _).le (pow_nonneg hu' _))

private theorem weighted_deriv {f g : ℝ → ℝ}
    (hf : ∀ t, HasDerivAt f (g t) t) (hg : Continuous g)
    {M N : ℝ} (hM : ∀ t, ‖f t‖ ≤ M) (hN : ∀ t, ‖g t‖ ≤ N)
    (k : ℕ) (a : ℝ) :
    HasDerivAt (fun b ↦ ∫ u in Ioi (0 : ℝ), Real.exp (-u)*u^k*f (b*u))
      (∫ u in Ioi (0 : ℝ), Real.exp (-u)*u^(k+1)*g (a*u)) a := by
  have hc : Continuous f := continuous_iff_continuousAt.mpr fun t ↦ (hf t).continuousAt
  have hm : ∀ b : ℝ, AEStronglyMeasurable (fun u : ℝ ↦ Real.exp (-u)*u^k*f (b*u))
      (volume.restrict (Ioi 0)) := fun b ↦ (weighted_integrable hc hM k b).aestronglyMeasurable
  apply (hasDerivAt_integral_of_dominated_loc_of_deriv_le (s := univ)
    (bound := fun u : ℝ ↦ Real.exp (-u)*u^(k+1)*N)
    univ_mem (Eventually.of_forall hm) (weighted_integrable hc hM k a)
    (weighted_integrable hg hN (k+1) a).aestronglyMeasurable ?_
    ((exp_power_integrable (k+1)).mul_const N) ?_).2
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu b _
    have hu' : 0 ≤ u := le_of_lt hu
    rw [norm_mul, Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (Real.exp_pos _).le (pow_nonneg hu' _))]
    exact mul_le_mul_of_nonneg_left (hN _) (mul_nonneg (Real.exp_pos _).le (pow_nonneg hu' _))
  · exact ae_of_all _ fun u b _ ↦ by
      have h := (hf (b*u)).comp b ((hasDerivAt_id b).mul_const u)
      have h' := h.const_mul (Real.exp (-u)*u^k)
      convert h' using 1 <;> first | rfl | (simp [pow_succ]; ring)

theorem transform_first (a : ℝ) :
    HasDerivAt transform
      (∫ u in Ioi (0 : ℝ), Real.exp (-u)*u*deriv kernel (a*u)) a := by
  obtain ⟨M,_,hM⟩ := kernel_bounded
  obtain ⟨N,_,hN⟩ := kernel_deriv_bounded
  have h := weighted_deriv (fun t ↦ (kernel_analytic t).differentiableAt.hasDerivAt)
    (continuous_iff_continuousAt.mpr fun t ↦ (kernel_analytic t).deriv.continuousAt)
    hM hN 0 a
  change HasDerivAt (fun b ↦ ∫ u in Ioi (0 : ℝ), Real.exp (-u)*kernel (b*u)) _ a
  simpa using h

theorem transform_second (a : ℝ) :
    HasDerivAt (fun b ↦ ∫ u in Ioi (0 : ℝ), Real.exp (-u)*u*deriv kernel (b*u))
      (∫ u in Ioi (0 : ℝ), Real.exp (-u)*u^2*deriv (deriv kernel) (a*u)) a := by
  obtain ⟨M,_,hM⟩ := kernel_deriv_bounded
  obtain ⟨N,_,hN⟩ := kernel_second_bounded
  have h := weighted_deriv (fun t ↦ (kernel_analytic t).deriv.differentiableAt.hasDerivAt)
    (continuous_iff_continuousAt.mpr fun t ↦ (kernel_analytic t).deriv.deriv.continuousAt)
    hM hN 1 a
  simpa using h

noncomputable def seam (a : ℝ) : ℝ := a * transform a

noncomputable def laplace (x : ℝ) : ℝ :=
  ∫ t in Ioi (0 : ℝ), Real.exp (-x*t)*kernel t

theorem laplace_seam {x : ℝ} (hx : 0 < x) : laplace x = seam x⁻¹ := by
  have h := integral_comp_mul_left_Ioi' (fun t ↦ Real.exp (-x*t)*kernel t)
    0 (inv_pos.mpr hx)
  unfold laplace seam transform
  rw [mul_zero, smul_eq_mul] at h
  rw [← h]
  congr 1
  apply integral_congr_ae
  exact ae_of_all _ fun u ↦ by
    change Real.exp (-x*(x⁻¹*u))*kernel (x⁻¹*u) = Real.exp (-u)*kernel (x⁻¹*u)
    rw [show -x*(x⁻¹*u) = -u by field_simp]

theorem remainder_laplace {x : ℝ} (hx : 0 < x) : remainder x = laplace x := by
  have h := Azurite.DLMF.dlmf_5_9_10_2_real hx
  have he : laplace x = ∫ t in Ioi (0 : ℝ), Real.exp (-(x*t)) *
      ((1/(Real.exp t-1)-1/t+1/2)/t) := by
    unfold laplace
    apply setIntegral_congr_fun measurableSet_Ioi
    intro t ht
    change Real.exp (-x*t)*kernel t = Real.exp (-(x*t))*((1/(Real.exp t-1)-1/t+1/2)/t)
    rw [kernel, ite_eq_right (ne_of_gt ht), neg_mul]
    simp only [one_div]
  rw [he]
  unfold remainder
  rw [h]
  ring

theorem remainder_identity {a : ℝ} (ha : 0 < a) : remainder a⁻¹ = seam a := by
  rw [remainder_laplace (inv_pos.mpr ha), laplace_seam (inv_pos.mpr ha), inv_inv]

theorem transform_zero : transform 0 = 1/12 := by
  simp only [transform, zero_mul, kernel, eq_self, ite_true]
  rw [integral_mul_const, integral_exp_neg_Ioi_zero, one_mul]

theorem seam_zero : seam 0 = 0 := by simp [seam]

theorem seam_first :
    HasDerivAt seam (1/12) 0 := by
  have h := (hasDerivAt_id (0 : ℝ)).mul (transform_first 0)
  change HasDerivAt (fun a : ℝ ↦ a * transform a) (1/12) 0
  convert h using 1 <;> first | rfl | simp [transform_zero]

noncomputable def transformFirst (a : ℝ) : ℝ :=
  ∫ u in Ioi (0 : ℝ), Real.exp (-u) * u * deriv kernel (a*u)

theorem seam_hasDeriv (a : ℝ) :
    HasDerivAt seam (transform a + a * transformFirst a) a := by
  have h := (hasDerivAt_id a).mul (transform_first a)
  convert h using 1 <;> first | rfl | simp [transformFirst]

theorem seam_derivative (a : ℝ) :
    deriv seam a = transform a + a * transformFirst a :=
  (seam_hasDeriv a).deriv

theorem seam_hasDeriv_deriv (a : ℝ) :
    HasDerivAt (deriv seam)
      (2*transformFirst a + a*(∫ u in Ioi (0 : ℝ),
        Real.exp (-u)*u^2*deriv (deriv kernel) (a*u))) a := by
  have h := (transform_first a).add ((hasDerivAt_id a).mul (transform_second a))
  rw [show deriv seam = fun b ↦ transform b + b*transformFirst b by
    funext b; exact seam_derivative b]
  convert h using 1 <;> first | rfl | (simp [transformFirst]; ring)

theorem seam_second : HasDerivAt (deriv seam) 0 0 := by
  have hzero : transformFirst 0 = 0 := by simp [transformFirst, kernel_first_zero]
  have h₁ : HasDerivAt transform (transformFirst 0) 0 := transform_first 0
  have h₂ : HasDerivAt transformFirst _ 0 := transform_second 0
  have h := h₁.add ((hasDerivAt_id (0 : ℝ)).mul h₂)
  rw [show deriv seam = fun a ↦ transform a + a * transformFirst a by
    funext a; exact seam_derivative a]
  convert h using 1 <;> first | rfl | simp [hzero]

theorem gengamma_identity {q : ℝ} (hq : q ≠ 0) :
    remainder (1/q^2) = seam (q^2) := by
  simpa [one_div] using @remainder_identity (q^2) (sq_pos_of_ne_zero hq)

theorem gengamma_first :
    HasDerivAt (fun q : ℝ ↦ seam (q^2)) 0 0 := by
  have h : HasDerivAt (fun q : ℝ ↦ q^2) 0 0 := by
    convert (hasDerivAt_id (0 : ℝ)).pow 2 using 1 <;> first | rfl | norm_num
  have hs : HasDerivAt seam (1/12) ((fun q : ℝ ↦ q^2) 0) := by simpa using seam_first
  simpa [Function.comp_def] using HasDerivAt.comp (h := fun q : ℝ ↦ q^2) 0 hs h

theorem gengamma_second :
    HasDerivAt (deriv (fun q : ℝ ↦ seam (q^2))) (1/6) 0 := by
  have he : deriv (fun q : ℝ ↦ seam (q^2)) = fun q ↦ deriv seam (q^2)*(2*q) := by
    funext q
    have hq : HasDerivAt (fun q : ℝ ↦ q^2) (2*q) q := by
      convert (hasDerivAt_id q).pow 2 using 1 <;> first | rfl | simp
    have hs : HasDerivAt seam (deriv seam (q^2)) ((fun u : ℝ ↦ u^2) q) := by
      rw [seam_derivative]
      exact seam_hasDeriv _
    exact (HasDerivAt.comp (h := fun u : ℝ ↦ u^2) q hs hq).deriv
  rw [he]
  have hq : HasDerivAt (fun q : ℝ ↦ q^2) 0 0 := by
    convert (hasDerivAt_id (0 : ℝ)).pow 2 using 1 <;> first | rfl | norm_num
  have hs : HasDerivAt (deriv seam) 0 ((fun q : ℝ ↦ q^2) 0) := by simpa using seam_second
  have h := (HasDerivAt.comp (h := fun q : ℝ ↦ q^2) 0 hs hq).mul
    ((hasDerivAt_id (0 : ℝ)).const_mul 2)
  convert h using 1 <;> first | rfl | (simp [seam_first.deriv]; norm_num)

-- Analytic extension of log(1+t)/t.
noncomputable def logQuot : ℝ → ℝ := dslope (fun t ↦ Real.log (1+t)) 0

theorem logQuot_formula {t : ℝ} (ht : t ≠ 0) :
    logQuot t = Real.log (1+t)/t := by
  rw [logQuot, dslope_of_ne _ ht, slope_def_field]
  simp

private theorem logQuot_series :
    HasFPowerSeriesAt logQuot
      (FormalMultilinearSeries.ofScalars ℝ (fun n ↦ -(-1 : ℝ)^n/n)).fslope 0 :=
  (hasFPowerSeriesAt_log_one_add).dslope_fslope

theorem logQuot_zero : logQuot 0 = 1 := by
  rw [logQuot, dslope_same]
  have h := ((hasDerivAt_id (0 : ℝ)).const_add 1).log (by norm_num)
  simpa using h.deriv

theorem logQuot_analytic {t : ℝ} (ht : -1 < t) : AnalyticAt ℝ logQuot t := by
  exact ((analyticAt_const.add analyticAt_id).log (by linarith : 0 < 1+t)).dslope 0

theorem logQuot_first : HasDerivAt logQuot (-1/2) 0 := by
  have h := logQuot_series.hasDerivAt
  apply h.congr_deriv
  change (FormalMultilinearSeries.ofScalars ℝ (fun n ↦ -(-1 : ℝ)^n/n)).fslope.coeff 1 = _
  rw [FormalMultilinearSeries.coeff_fslope, FormalMultilinearSeries.coeff_ofScalars]
  norm_num

theorem logQuot_second : HasDerivAt (deriv logQuot) (2/3) 0 := by
  have h := logQuot_series.analyticAt.hasFPowerSeriesAt
  have he := logQuot_series.eq_formalMultilinearSeries h
  have hc := congrArg (fun p : FormalMultilinearSeries ℝ ℝ ℝ ↦ p.coeff 2) he
  simp only [FormalMultilinearSeries.coeff_fslope, FormalMultilinearSeries.coeff_ofScalars,
    iteratedDeriv_succ] at hc
  norm_num at hc
  have hd := logQuot_series.analyticAt.deriv.differentiableAt.hasDerivAt
  exact hd.congr_deriv (by linarith)

@[expose] noncomputable def tRatio (t : ℝ) : ℝ :=
  Real.log (Real.Gamma ((t⁻¹+1)/2)) - Real.log (Real.Gamma (t⁻¹/2)) -
    Real.log (t⁻¹/2)/2

-- The elementary logarithmic contribution is separated from the Binet difference.
theorem tRatio_identity {t : ℝ} (ht : 0 < t) :
    tRatio t = Real.log (1+t)/(2*t) - 1/2 +
      seam (2*t/(1+t)) - seam (2*t) := by
  have ht' : t ≠ 0 := ht.ne'
  have hp : 0 < 1+t := by linarith
  have h₁ := @remainder_identity (2*t/(1+t)) (by positivity)
  have h₂ := @remainder_identity (2*t) (by positivity)
  have he₁ : (2*t/(1+t))⁻¹ = (t⁻¹+1)/2 := by field_simp
  have he₂ : (2*t)⁻¹ = t⁻¹/2 := by field_simp
  rw [he₁] at h₁
  rw [he₂] at h₂
  unfold remainder at h₁ h₂
  have hlog : Real.log ((t⁻¹+1)/2) = Real.log (t⁻¹/2) + Real.log (1+t) := by
    rw [← Real.log_mul (by positivity : t⁻¹/2 ≠ 0) hp.ne']
    congr 1
    field_simp
  unfold tRatio
  rw [← h₁, ← h₂]
  rw [hlog]
  field_simp
  ring

/-- Global one-sided cubic remainder for the removable log quotient.
Unlike a power series bound, this holds for every nonnegative argument,
so it can be used for unbounded observations in the Student kernel. -/
theorem logQuot_remainder_bound {t : ℝ} (ht : 0 ≤ t) :
    |logQuot t - (1-t/2+t^2/3)| ≤ t^3/4 := by
  rcases ht.eq_or_lt with h | h
  · simp [← h, logQuot_zero]
  let R (u : ℝ) := Real.log (1+u)-u+u^2/2-u^3/3
  have hd (u : ℝ) (hu : 0 ≤ u) : HasDerivAt R (-u^3/(1+u)) u := by
    have h := ((((hasDerivAt_id u).const_add 1).log (by linarith : 1+u ≠ 0)).sub
      (hasDerivAt_id u)).add (((hasDerivAt_id u).pow 2).div_const 2)
    have h' := h.sub (((hasDerivAt_id u).pow 3).div_const 3)
    convert h' using 1 <;> first | rfl | (simp only [id]; field_simp; ring)
  have hc : ContinuousOn R (Ici 0) := fun u hu ↦ (hd u hu).continuousAt.continuousWithinAt
  have ha : AntitoneOn R (Ici 0) := by
    apply antitoneOn_of_deriv_nonpos (convex_Ici 0) hc
    · intro u hu
      rw [interior_Ici] at hu
      exact (hd u (le_of_lt hu)).differentiableAt.differentiableWithinAt
    intro u hu
    rw [interior_Ici] at hu
    rw [(hd u (le_of_lt hu)).deriv]
    exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (pow_nonneg (le_of_lt hu) 3))
      (by linarith [le_of_lt hu])
  have hupper := ha (show 0 ∈ Ici (0 : ℝ) by simp) ht ht
  have hc' : ContinuousOn (fun u ↦ R u+u^4/4) (Ici 0) :=
    hc.add ((continuous_id.pow 4).div_const 4).continuousOn
  have hm : MonotoneOn (fun u ↦ R u+u^4/4) (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0) hc'
    · intro u hu
      rw [interior_Ici] at hu
      exact ((hd u (le_of_lt hu)).add (((hasDerivAt_id u).pow 4).div_const 4)).differentiableAt.differentiableWithinAt
    intro u hu
    rw [interior_Ici] at hu
    have h := (hd u (le_of_lt hu)).add (((hasDerivAt_id u).pow 4).div_const 4)
    have he : HasDerivAt (fun u ↦ R u+u^4/4) (u^4/(1+u)) u := by
      convert h using 1 <;> first | rfl | (simp only [id]; field_simp [show 1+u ≠ 0 by linarith [le_of_lt hu]]; ring)
    rw [he.deriv]
    exact div_nonneg (pow_nonneg (le_of_lt hu) _) (by linarith [le_of_lt hu])
  have hlower := hm (show 0 ∈ Ici (0 : ℝ) by simp) ht ht
  have hR0 : R 0 = 0 := by simp [R]
  rw [hR0] at hupper
  simp only [hR0, zero_pow (by decide : 4 ≠ 0), zero_div, add_zero] at hlower
  have he : logQuot t-(1-t/2+t^2/3) = R t/t := by
    rw [logQuot_formula h.ne']
    unfold R
    field_simp
    ring
  rw [he, abs_div, abs_of_pos h, abs_of_nonpos hupper]
  apply (div_le_iff₀ h).mpr
  nlinarith [hlower]

noncomputable def tRatioExt (t : ℝ) : ℝ :=
  logQuot t/2 - 1/2 + seam (2*t/(1+t)) - seam (2*t)

theorem tRatioExt_identity {t : ℝ} (ht : 0 < t) : tRatioExt t = tRatio t := by
  rw [tRatioExt, logQuot_formula ht.ne', tRatio_identity ht]
  ring

theorem tRatioExt_zero : tRatioExt 0 = 0 := by
  norm_num [tRatioExt, logQuot_zero, seam_zero]

private theorem ratioArg_deriv {t : ℝ} (ht : -1 < t) :
    HasDerivAt (fun u : ℝ ↦ 2*u/(1+u)) (2/(1+t)^2) t := by
  have h := ((hasDerivAt_id t).const_mul 2).div ((hasDerivAt_id t).const_add 1)
    (by linarith : 1+t ≠ 0)
  convert h using 1 <;> first | rfl | (simp only [id]; ring)

private theorem linearArg_deriv (t : ℝ) : HasDerivAt (fun u : ℝ ↦ 2*u) 2 t := by
  simpa using (hasDerivAt_id t).const_mul 2

theorem tRatioExt_hasDeriv {t : ℝ} (ht : -1 < t) :
    HasDerivAt tRatioExt (deriv logQuot t/2 +
      deriv seam (2*t/(1+t))*(2/(1+t)^2) - deriv seam (2*t)*2) t := by
  have hq := (logQuot_analytic ht).differentiableAt.hasDerivAt
  have h₁ : HasDerivAt seam (deriv seam (2*t/(1+t))) ((fun u : ℝ ↦ 2*u/(1+u)) t) := by
    rw [seam_derivative]
    exact seam_hasDeriv _
  have h₂ : HasDerivAt seam (deriv seam (2*t)) ((fun u : ℝ ↦ 2*u) t) := by
    rw [seam_derivative]
    exact seam_hasDeriv _
  have h₃ := HasDerivAt.comp (h := fun u : ℝ ↦ 2*u/(1+u)) t h₁ (ratioArg_deriv ht)
  have h₄ := HasDerivAt.comp (h := fun u : ℝ ↦ 2*u) t h₂ (linearArg_deriv t)
  have h := (((hq.div_const 2).sub_const (1/2)).add h₃).sub h₄
  exact h

theorem tRatioExt_derivative {t : ℝ} (ht : -1 < t) :
    deriv tRatioExt t = deriv logQuot t/2 +
      deriv seam (2*t/(1+t))*(2/(1+t)^2) - deriv seam (2*t)*2 :=
  (tRatioExt_hasDeriv ht).deriv

theorem tRatioExt_first : HasDerivAt tRatioExt (-1/4) 0 := by
  have h₁ : HasDerivAt seam (deriv seam 0) 0 := by
    rw [seam_derivative]; exact seam_hasDeriv _
  have h₂ : HasDerivAt seam (deriv seam 0) ((fun u : ℝ ↦ 2*u/(1+u)) 0) := by
    simpa using h₁
  have h₃ : HasDerivAt seam (deriv seam 0) ((fun u : ℝ ↦ 2*u) 0) := by
    simpa using h₁
  have h := (((logQuot_first.div_const 2).sub_const (1/2)).add
    (HasDerivAt.comp (h := fun u : ℝ ↦ 2*u/(1+u)) 0 h₂ (ratioArg_deriv (by norm_num)))).sub
      (HasDerivAt.comp (h := fun u : ℝ ↦ 2*u) 0 h₃ (linearArg_deriv 0))
  convert h using 1 <;> first | rfl | (norm_num [seam_first.deriv])

theorem tRatioExt_second : HasDerivAt (deriv tRatioExt) 0 0 := by
  have he : deriv tRatioExt =ᶠ[𝓝 (0 : ℝ)] fun t ↦ deriv logQuot t/2 +
      deriv seam (2*t/(1+t))*(2/(1+t)^2) - deriv seam (2*t)*2 := by
    filter_upwards [Ioi_mem_nhds (by norm_num : (-1 : ℝ) < 0)] with t ht
    exact tRatioExt_derivative ht
  have h₁ : HasDerivAt (deriv seam) 0 ((fun u : ℝ ↦ 2*u/(1+u)) 0) := by
    simpa using seam_second
  have h₂ : HasDerivAt (deriv seam) 0 ((fun u : ℝ ↦ 2*u) 0) := by
    simpa using seam_second
  have h₃ := HasDerivAt.comp (h := fun u : ℝ ↦ 2*u/(1+u)) 0 h₁ (ratioArg_deriv (by norm_num))
  have h₄ := HasDerivAt.comp (h := fun u : ℝ ↦ 2*u) 0 h₂ (linearArg_deriv 0)
  have h₅ : HasDerivAt (fun u : ℝ ↦ 2/(1+u)^2) (-4) 0 := by
    convert ((((hasDerivAt_id (0 : ℝ)).const_add 1).pow 2).inv (by norm_num)).const_mul 2
      using 1 <;> first | (funext u; simp [div_eq_mul_inv]) | norm_num
  have h := ((logQuot_second.div_const 2).add (h₃.mul h₅)).sub (h₄.mul_const 2)
  have h' : HasDerivAt (fun t ↦ deriv logQuot t/2 +
      deriv seam (2*t/(1+t))*(2/(1+t)^2) - deriv seam (2*t)*2) 0 0 := by
    convert h using 1 <;> first | rfl | norm_num [Function.comp_def, seam_first.deriv]
  exact h'.congr_of_eventuallyEq he

/-- A cubic error bound for the inverse-argument Stirling seam. -/
theorem seam_cubic_bound :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ a : ℝ, 0 ≤ a → |seam a-a/12| ≤ C*a^3 := by
  obtain ⟨M,hM,hbound⟩ := kernel_second_bounded
  have hmoment : (∫ u in Ioi (0 : ℝ), Real.exp (-u)*u^2) = 2 := by
    have h := Real.Gamma_eq_integral (s := (2 : ℝ)+1) (by norm_num)
    have he : Real.Gamma ((2 : ℝ)+1) = 2 := by
      norm_num [← Nat.cast_ofNat, Real.Gamma_nat_eq_factorial]
    rw [he] at h
    simpa only [add_sub_cancel_right, Real.rpow_two] using h.symm
  have hsecond (a : ℝ) : ‖deriv transformFirst a‖ ≤ 2*M := by
    have hd : HasDerivAt transformFirst _ a := transform_second a
    rw [hd.deriv]
    have h := norm_integral_le_of_norm_le ((exp_power_integrable 2).mul_const M)
      (μ := volume.restrict (Ioi (0 : ℝ))) (f := fun u ↦ Real.exp (-u)*u^2*deriv (deriv kernel) (a*u)) (by
        filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
        rw [norm_mul, Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (Real.exp_pos _).le (sq_nonneg _))]
        exact mul_le_mul_of_nonneg_left (hbound _) (mul_nonneg (Real.exp_pos _).le (sq_nonneg _)))
    rw [integral_mul_const, hmoment] at h
    exact h
  have hzero : transformFirst 0 = 0 := by simp [transformFirst, kernel_first_zero]
  have hfirst (a : ℝ) : ‖transformFirst a‖ ≤ 2*M*‖a‖ := by
    have hd (x : ℝ) : DifferentiableAt ℝ transformFirst x := (transform_second x).differentiableAt
    have h := Convex.norm_image_sub_le_of_norm_deriv_le
      (fun x (_ : x ∈ (univ : Set ℝ)) ↦ hd x) (fun x _ ↦ hsecond x)
      convex_univ (mem_univ (0 : ℝ)) (mem_univ a)
    simpa only [hzero, sub_zero] using h
  refine ⟨2*M, by positivity, fun a ha ↦ ?_⟩
  have hd (x : ℝ) : DifferentiableAt ℝ transform x := (transform_first x).differentiableAt
  have hb (x : ℝ) (hx : x ∈ Icc 0 a) : ‖deriv transform x‖ ≤ 2*M*a := by
    have he : deriv transform x = transformFirst x := (transform_first x).deriv
    rw [he]
    exact (hfirst x).trans (mul_le_mul_of_nonneg_left
      (by simpa [Real.norm_eq_abs, abs_of_nonneg hx.1] using hx.2) (by positivity))
  have h := Convex.norm_image_sub_le_of_norm_deriv_le (fun x _ ↦ hd x) hb
    (convex_Icc 0 a) (left_mem_Icc.mpr ha) (right_mem_Icc.mpr ha)
  rw [transform_zero, sub_zero, Real.norm_of_nonneg ha, Real.norm_eq_abs] at h
  have he : seam a-a/12 = a*(transform a-1/12) := by unfold seam; ring
  rw [he, abs_mul, abs_of_nonneg ha]
  calc
    _ ≤ a*(2*M*a*a) := mul_le_mul_of_nonneg_left h ha
    _ = 2*M*a^3 := by ring

/-- The Student normalizer has no quadratic term, with a uniform cubic
remainder on the feasible inverse-degree-of-freedom interval. -/
theorem tRatioExt_cubic_bound :
    ∃ C : ℝ, 0 ≤ C ∧ ∀ t ∈ Icc (0 : ℝ) 1, |tRatioExt t+t/4| ≤ C*t^3 := by
  obtain ⟨C,hC,hbound⟩ := seam_cubic_bound
  refine ⟨16*C+1, by positivity, fun t ht ↦ ?_⟩
  let a := 2*t/(1+t)
  let b := 2*t
  have ha : 0 ≤ a := by dsimp [a]; positivity [ht.1]
  have hb : 0 ≤ b := by dsimp [b]; positivity [ht.1]
  have hab : a ≤ b := by
    dsimp [a,b]
    apply (div_le_iff₀ (by linarith [ht.1] : 0 < 1+t)).mpr
    nlinarith [sq_nonneg t]
  have hq := logQuot_remainder_bound ht.1
  have h₁ := hbound a ha
  have h₂ := hbound b hb
  have h₁' : |seam a-a/12| ≤ 8*C*t^3 := by
    apply h₁.trans
    have hh := pow_le_pow_left₀ ha hab 3
    dsimp [b] at hh
    nlinarith [mul_le_mul_of_nonneg_left hh hC]
  have h₂' : |seam b-b/12| ≤ 8*C*t^3 := by
    convert h₂ using 1
    dsimp [b]
    ring
  have h₃ : |(a-b)/12+t^2/6| ≤ t^3/6 := by
    have he : (a-b)/12+t^2/6 = t^3/(6*(1+t)) := by
      dsimp [a,b]
      field_simp [show 1+t ≠ 0 by linarith [ht.1]]
      ring
    rw [he, abs_of_nonneg (by positivity [ht.1])]
    apply (div_le_iff₀ (by linarith [ht.1] : 0 < 6*(1+t))).mpr
    nlinarith [pow_nonneg ht.1 4]
  have he : tRatioExt t+t/4 =
      (logQuot t-(1-t/2+t^2/3))/2 +
        (seam a-a/12) - (seam b-b/12) + ((a-b)/12+t^2/6) := by
    unfold tRatioExt
    dsimp [a,b]
    ring
  rw [he]
  calc
    _ ≤ |(logQuot t-(1-t/2+t^2/3))/2+(seam a-a/12)-(seam b-b/12)|+
        |(a-b)/12+t^2/6| := abs_add_le _ _
    _ ≤ (|(logQuot t-(1-t/2+t^2/3))/2+(seam a-a/12)|+|seam b-b/12|)+
        |(a-b)/12+t^2/6| := add_le_add_left (abs_sub _ _) _
    _ ≤ (|(logQuot t-(1-t/2+t^2/3))/2|+|seam a-a/12|+|seam b-b/12|)+
        |(a-b)/12+t^2/6| := add_le_add_left (add_le_add_left (abs_add_le _ _) _) _
    _ ≤ (16*C+1)*t^3 := by
      rw [abs_div, abs_of_nonneg (by norm_num : (0 : ℝ) ≤ 2)]
      nlinarith [pow_nonneg ht.1 3]

end Asymptotics.Binet
