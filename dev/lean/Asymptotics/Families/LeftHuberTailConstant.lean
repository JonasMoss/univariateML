module
public import Asymptotics.Families.HuberNormalTailWindow
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftHuberTailConstant
open HuberNormalTailWindow

theorem profile_limit :
    Tendsto (fun c : ℝ ↦ ∫ u in Ioi (0:ℝ),profile c u) atTop (𝓝 24) := by
  have hi : IntegrableOn (fun u : ℝ ↦ u^4*exp (-u)) (Ioi 0) := by
    apply ((Asymptotics.Burr.integrable_abs_pow_exp 4 (by norm_num : 0<(1:ℝ))).integrableOn
      (s:=Ioi (0:ℝ))).congr_fun _ measurableSet_Ioi
    intro u hu
    simp [abs_of_pos hu]
  have h := tendsto_integral_filter_of_dominated_convergence
    (μ:=volume.restrict (Ioi (0:ℝ))) (fun u : ℝ ↦ u^4*exp (-u))
    (Eventually.of_forall fun c ↦ (profile_integrable c).aestronglyMeasurable)
    (Eventually.of_forall fun c ↦ ae_of_all _ fun u ↦ by
      rw [Real.norm_of_nonneg (show 0≤profile c u by unfold profile; positivity)]
      unfold profile
      apply mul_le_mul_of_nonneg_left (exp_le_exp.mpr _) (by positivity)
      have h : 0≤u^2/(2*c^2) := by positivity
      linarith)
    hi (f:=fun u : ℝ ↦ u^4*exp (-u)) (ae_of_all _ fun u ↦ by
      have H := (tendsto_inv_atTop_zero (𝕜:=ℝ)).pow 2
      have H' : Tendsto (fun c : ℝ ↦ u^2/(2*c^2)) atTop (𝓝 0) := by
        have h := H.const_mul (u^2/2)
        simp only [zero_pow (by omega : 2 ≠ 0),mul_zero] at h
        apply h.congr
        intro c
        simp only [div_eq_mul_inv,inv_pow]
        ring
      have h := ((continuous_exp.continuousAt.tendsto.comp (H'.const_sub (-u)))).const_mul (u^4)
      simpa [profile] using h)
  have hval : (∫ u in Ioi (0:ℝ),u^4*exp (-u))=24 := by
    have hh := integral_rpow_mul_exp_neg_rpow (p:=1) (q:=4) (by norm_num) (by norm_num)
    norm_num [Real.Gamma_nat_eq_factorial] at hh
    exact hh
  rwa [hval] at h

theorem scaled_tail_limit :
    Tendsto (fun c : ℝ ↦ c^5*exp (c^2/2)*(∫ t in Ioi (0:ℝ),tail c t)) atTop (𝓝 24) := by
  apply profile_limit.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with c hc
  rw [tail_scaling hc]
  field_simp [hc.ne']
  rw [mul_assoc,← exp_add]
  ring_nf
  simp

#print axioms scaled_tail_limit
end Asymptotics.LeftHuberTailConstant
