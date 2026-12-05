module

public import Asymptotics.Families.HuberClosure
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.MeasureTheory.Integral.Bochner.Set
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

public section

open Real Set MeasureTheory
namespace Asymptotics.HuberNormalTailWindow

/-- Positive-tail quadratic log perturbation in overshoot coordinates. -/
@[expose] noncomputable def tail (c t : ℝ) : ℝ := t^4*exp (-(c+t)^2/2)

@[expose] noncomputable def profile (c u : ℝ) : ℝ :=
  u^4*exp (-u-u^2/(2*c^2))

theorem profile_integrable (c : ℝ) : IntegrableOn (profile c) (Ioi 0) := by
  apply ((Asymptotics.Burr.integrable_abs_pow_exp 4 (by norm_num : 0<(1:ℝ))).integrableOn
    (s:=Ioi (0:ℝ))).mono'
  · exact (show Continuous (profile c) by unfold profile; fun_prop).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    have hnon : 0≤profile c x := by unfold profile; positivity
    rw [Real.norm_of_nonneg hnon]
    unfold profile
    rw [abs_of_pos hx,neg_one_mul]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply exp_le_exp.mpr
    have h : 0≤x^2/(2*c^2) := by positivity
    linarith

theorem profile_one_integral_pos : 0<∫ u in Ioi (0:ℝ),profile 1 u := by
  apply (integral_pos_iff_support_of_nonneg (fun u ↦ by unfold profile; positivity) (profile_integrable 1)).mpr
  have hsub : Ioo (1:ℝ) 2 ⊆ Function.support (profile 1) := by
    intro x hx
    exact ne_of_gt (show 0<profile 1 x by unfold profile; positivity [hx.1])
  have hm : 0 < volume.restrict (Ioi (0:ℝ)) (Ioo (1:ℝ) 2) := by
    rw [Measure.restrict_apply measurableSet_Ioo,show Ioo (1:ℝ) 2 ∩ Ioi 0=Ioo 1 2 by
      ext x; simp only [mem_inter_iff,mem_Ioo,mem_Ioi]; exact ⟨fun h ↦ h.1,fun h ↦ ⟨h,by linarith [h.1]⟩⟩]
    simp
  exact hm.trans_le (measure_mono hsub)

theorem profile_monotone {c : ℝ} (hc : 1≤c) (x : ℝ) :
    profile 1 x≤profile c x := by
  unfold profile
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply exp_le_exp.mpr
  have h : 2≤2*c^2 := by nlinarith
  have hh := div_le_div_of_nonneg_left (sq_nonneg x) (by norm_num : (0:ℝ)<2) h
  norm_num at *
  linarith

/-- Exact scaling shows the positive-tail perturbation has squared
Gaussian L² size of order exp(-c²/2)/c⁵. -/
theorem tail_scaling {c : ℝ} (hc : 0<c) :
    (∫ t in Ioi (0:ℝ), tail c t) =
      exp (-c^2/2)/c^5*(∫ u in Ioi (0:ℝ),profile c u) := by
  have h := integral_comp_mul_left_Ioi (profile c) 0 hc
  simp only [mul_zero,smul_eq_mul] at h
  have he (t : ℝ) : tail c t = exp (-c^2/2)/c^4*profile c (c*t) := by
    unfold tail profile
    rw [← mul_assoc,show exp (-c^2/2)/c^4*(c*t)^4=exp (-c^2/2)*t^4 by
      field_simp [hc.ne']]
    rw [mul_comm (exp (-c^2/2)) (t^4),mul_assoc,← exp_add]
    congr 2
    field_simp [hc.ne']
    <;> ring
  simp_rw [he,integral_const_mul,h]
  ring

theorem tail_bounds {c : ℝ} (hc : 1≤c) :
    (∫ u in Ioi (0:ℝ),profile 1 u)*exp (-c^2/2)/c^5 ≤
      (∫ t in Ioi (0:ℝ),tail c t) ∧
    (∫ t in Ioi (0:ℝ),tail c t) ≤
      24*exp (-c^2/2)/c^5 := by
  rw [tail_scaling (by linarith)]
  have h1 := setIntegral_mono_on (profile_integrable 1) (profile_integrable c)
    measurableSet_Ioi (fun x _ ↦ profile_monotone hc x)
  have h2 : (∫ u in Ioi (0:ℝ),profile c u) ≤ ∫ u in Ioi (0:ℝ),u^4*exp (-u) := by
    have hI : IntegrableOn (fun u : ℝ ↦ u^4*exp (-u)) (Ioi 0) := by
      apply (Asymptotics.Burr.integrable_abs_pow_exp 4 (by norm_num : 0<(1:ℝ))).integrableOn.congr_fun
        _ measurableSet_Ioi
      intro u hu
      simp [abs_of_pos hu]
    apply setIntegral_mono_on (profile_integrable c) hI measurableSet_Ioi
    intro u hu
    unfold profile
    apply mul_le_mul_of_nonneg_left (exp_le_exp.mpr _) (by positivity)
    have h : 0≤u^2/(2*c^2) := by positivity
    linarith
  have h3 : (∫ u in Ioi (0:ℝ),u^4*exp (-u))=24 := by
    have hh := integral_rpow_mul_exp_neg_rpow (p:=1) (q:=4) (by norm_num) (by norm_num)
    norm_num [Real.Gamma_nat_eq_factorial] at hh
    exact hh
  rw [h3] at h2
  constructor
  · calc
      _ = exp (-c^2/2)/c^5*(∫ u in Ioi (0:ℝ),profile 1 u) := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left h1 (by positivity)
  · calc
      _ ≤ exp (-c^2/2)/c^5*24 := mul_le_mul_of_nonneg_left h2 (by positivity)
      _ = _ := by ring

end Asymptotics.HuberNormalTailWindow
end
