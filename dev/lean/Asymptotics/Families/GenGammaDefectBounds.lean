module

public import Asymptotics.Families.GenGammaSmooth
import all Asymptotics.Families.GenGammaSmooth
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real
open scoped ContDiff

namespace Asymptotics.GenGamma

noncomputable def defectMoment (k : ℕ) (w : ℝ) : ℝ :=
  ∫ t in Ioc (0:ℝ) 1, (1-t)*t^k*exp (t*w)

private theorem defectMoment_integrable (k : ℕ) (w : ℝ) :
    Integrable (fun t : ℝ ↦ (1-t)*t^k*exp (t*w)) (volume.restrict (Ioc 0 1)) := by
  apply Continuous.integrableOn_Icc
    (f := fun t : ℝ ↦ (1-t)*t^k*exp (t*w)) (a := 0) (b := 1) (by fun_prop) |>.mono_set
  exact Ioc_subset_Icc_self

theorem defectMoment_deriv (k : ℕ) (w : ℝ) :
    HasDerivAt (defectMoment k) (defectMoment (k+1) w) w := by
  let μ := volume.restrict (Ioc (0:ℝ) 1)
  haveI : IsFiniteMeasure μ := by dsimp [μ]; infer_instance
  apply (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (μ := μ) (s := Ioo (w-1) (w+1)) (bound := fun _ : ℝ ↦ exp (|w|+1))
    (Ioo_mem_nhds (by linarith) (by linarith))
    (Eventually.of_forall fun v ↦ (defectMoment_integrable k v).aestronglyMeasurable)
    (defectMoment_integrable k w) (defectMoment_integrable (k+1) w).aestronglyMeasurable
    ?_ (integrable_const _) ?_).2
  · filter_upwards [ae_restrict_mem measurableSet_Ioc] with t ht v hv
    have ht0 : 0 ≤ t := ht.1.le
    have ht1 : t ≤ 1 := ht.2
    have hv' : v ≤ |w|+1 := by linarith [hv.2,le_abs_self w]
    have he : t*v ≤ |w|+1 := calc
      _ ≤ t*(|w|+1) := mul_le_mul_of_nonneg_left hv' ht0
      _ ≤ _ := by nlinarith [abs_nonneg w]
    have hpow : t^(k+1) ≤ 1 := pow_le_one₀ ht0 ht1
    rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)]
    calc
      _ ≤ 1*exp (t*v) := mul_le_mul_of_nonneg_right
        (by nlinarith [pow_nonneg ht0 (k+1)]) (exp_pos _).le
      _ ≤ _ := by simpa using exp_le_exp.mpr he
  · exact ae_of_all _ fun t v _ ↦ by
      convert (((hasDerivAt_id v).const_mul t).exp.const_mul ((1-t)*t^k)) using 1
      · rfl
      · rw [pow_succ]
        simp only [id_eq]
        ring

theorem defectMoment_zero_eq (w : ℝ) : defectMoment 0 w = expDefect w := by
  by_cases hw : w = 0
  · subst w
    rw [expDefect_zero,defectMoment]
    have h : (∫ t:ℝ in Ioc 0 1, (1-t)*t^0*exp (t*0)) = ∫ t:ℝ in (0:ℝ)..1, 1-t := by
      rw [intervalIntegral.integral_of_le (by norm_num)]
      simp
    rw [h]
    have hh := intervalIntegral.integral_eq_sub_of_hasDerivAt
      (f := fun t : ℝ ↦ t-t^2/2) (f' := fun t : ℝ ↦ 1-t)
      (a := 0) (b := 1) (fun t _ ↦ by
        convert ((hasDerivAt_id t).sub (((hasDerivAt_id t).pow 2).div_const 2)) using 1
        · funext u; simp
        · simp)
      ((show Continuous (fun t : ℝ ↦ 1-t) from by fun_prop).intervalIntegrable 0 1)
    rw [hh]
    norm_num
  · rw [defectMoment]
    have h : (∫ t:ℝ in Ioc 0 1, (1-t)*t^0*exp (t*w)) =
        ∫ t:ℝ in (0:ℝ)..1, (1-t)*exp (t*w) := by
      rw [intervalIntegral.integral_of_le (by norm_num)]
      simp
    rw [h]
    have hh := intervalIntegral.integral_eq_sub_of_hasDerivAt
      (f := fun t : ℝ ↦ exp (t*w)*((1-t)/w+1/w^2))
      (f' := fun t : ℝ ↦ (1-t)*exp (t*w))
      (a := 0) (b := 1) (fun t _ ↦ by
        have h₁ := ((hasDerivAt_id t).mul_const w).exp
        have h₂ := (((hasDerivAt_const t (1:ℝ)).sub (hasDerivAt_id t)).div_const w).add_const (1/w^2)
        convert h₁.mul h₂ using 1
        · rfl
        · simp only [id_eq, Pi.sub_apply]
          field_simp
          ring)
      ((show Continuous (fun t : ℝ ↦ (1-t)*exp (t*w)) from by fun_prop).intervalIntegrable 0 1)
    rw [hh]
    have he := expDefect_identity w
    simp only [sub_self,zero_div,zero_add,one_mul,zero_mul,exp_zero,sub_zero] 
    field_simp [hw]
    nlinarith [he]

theorem expDefect_deriv_eq (w : ℝ) : deriv expDefect w = defectMoment 1 w := by
  rw [← show defectMoment 0 = expDefect from funext defectMoment_zero_eq]
  exact (defectMoment_deriv 0 w).deriv

theorem expDefect_second_eq (w : ℝ) : deriv (deriv expDefect) w = defectMoment 2 w := by
  rw [show deriv expDefect = defectMoment 1 from funext expDefect_deriv_eq]
  exact (defectMoment_deriv 1 w).deriv

theorem defectMoment_nonneg (k : ℕ) (w : ℝ) : 0 ≤ defectMoment k w := by
  apply integral_nonneg_of_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with t ht
  exact mul_nonneg (mul_nonneg (sub_nonneg.mpr ht.2) (pow_nonneg ht.1.le _)) (exp_pos _).le

theorem defectMoment_le_defect (k : ℕ) (w : ℝ) : defectMoment k w ≤ expDefect w := by
  rw [← defectMoment_zero_eq]
  apply integral_mono_ae (defectMoment_integrable k w) (defectMoment_integrable 0 w)
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with t ht
  have h := pow_le_one₀ ht.1.le ht.2 (n := k)
  simp only [pow_zero,mul_one]
  exact mul_le_mul_of_nonneg_right (by simpa using mul_le_mul_of_nonneg_left h (sub_nonneg.mpr ht.2)) (exp_pos _).le

theorem defectMoment_bound (k : ℕ) (w : ℝ) : defectMoment k w ≤ exp (max 0 w) := by
  haveI : IsFiniteMeasure (volume.restrict (Ioc (0:ℝ) 1)) := inferInstance
  calc
    _ ≤ ∫ _ : ℝ in Ioc 0 1, exp (max 0 w) := by
      apply integral_mono_ae (defectMoment_integrable k w) (integrable_const _)
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with t ht
      have he : t*w ≤ max 0 w := calc
        _ ≤ t*max 0 w := mul_le_mul_of_nonneg_left (le_max_right _ _) ht.1.le
        _ ≤ 1*max 0 w := mul_le_mul_of_nonneg_right ht.2 (le_max_left _ _)
        _ = _ := one_mul _
      have h := pow_le_one₀ ht.1.le ht.2 (n := k)
      calc
        _ ≤ 1*exp (t*w) := mul_le_mul_of_nonneg_right
          (by nlinarith [mul_le_mul_of_nonneg_left h (show 0 ≤ 1-t by linarith [ht.2]),ht.1.le]) (exp_pos _).le
        _ ≤ _ := by simpa using exp_le_exp.mpr he
    _ = _ := by rw [integral_const,measureReal_def,Measure.restrict_apply_univ,Real.volume_Ioc]; norm_num

theorem defect_bounds (w : ℝ) :
    0 ≤ expDefect w ∧ 0 ≤ deriv expDefect w ∧ 0 ≤ deriv (deriv expDefect) w ∧
    deriv expDefect w ≤ expDefect w ∧ deriv (deriv expDefect) w ≤ expDefect w ∧
    expDefect w ≤ exp (max 0 w) := by
  rw [← defectMoment_zero_eq w, expDefect_deriv_eq,expDefect_second_eq]
  exact ⟨defectMoment_nonneg 0 w,defectMoment_nonneg 1 w,defectMoment_nonneg 2 w,
    by rw [defectMoment_zero_eq]; exact defectMoment_le_defect 1 w,
    by rw [defectMoment_zero_eq]; exact defectMoment_le_defect 2 w,defectMoment_bound 0 w⟩

end Asymptotics.GenGamma
