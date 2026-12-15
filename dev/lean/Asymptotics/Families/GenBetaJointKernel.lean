module

public import Asymptotics.Families.GenBetaEndpointGlobal

set_option linter.style.header false

/-!
# Normalization and concavity for the shifted beta log kernel

The empirical likelihood comparison uses the kernel on its open support.
Translation preserves concavity and the density is normalized on that support.
The true law at threshold zero assigns positive mass to two separated windows.

## Deviations

The moving-edge shape must exceed one for the concavity argument.
All statements concern observations in negative log coordinates.
-/

public section

open Set MeasureTheory Real
namespace Asymptotics.GenBetaJointKernel
open GenBetaPowerLocal GenBetaMoving

theorem eligible {p : V} (hp : p ∈ positiveDomain) (hq : 1 < p 2) (u : ℝ) :
    Measurable (fun x ↦ logKernel p (x - u)) ∧
    ConcaveOn ℝ (Ioi u) (fun x ↦ logKernel p (x - u)) ∧
    IntegrableOn (fun x ↦ exp (logKernel p (x - u))) (Ioi u) volume ∧
    (∫ x in Ioi u, exp (logKernel p (x - u))) = 1 := by
  have he : (Ioi u).indicator (fun x ↦ exp (logKernel p (x - u))) = density u p := by
    funext x
    by_cases hx : u < x
    · rw [indicator_of_mem (mem_Ioi.mpr hx), density_eq_kernel hx]
    · simp [hx, density]
  refine ⟨by unfold logKernel; fun_prop, ⟨convex_Ioi _, ?_⟩, ?_, ?_⟩
  · intro x hx y hy a b ha hb hab
    have h : a • x + b • y - u = a • (x - u) + b • (y - u) := by
      simp only [smul_eq_mul]
      linear_combination u * hab
    change _ ≤ logKernel p (a • x + b • y - u)
    rw [h]
    exact (GenBetaEndpointGlobal.kernel_strict hp hq).concaveOn.2
      (sub_pos.mpr hx) (sub_pos.mpr hy) ha hb hab
  · rw [← integrable_indicator_iff measurableSet_Ioi, he]
    exact (density_integrable hp u).1
  · rw [← integral_indicator measurableSet_Ioi, he]
    exact (density_integrable hp u).2

private theorem window {p : V} (hp : p ∈ positiveDomain) {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    0 < physicalLaw 0 p (Ioo a b) := by
  by_contra! h
  have hz : physicalLaw 0 p (Ioo a b) = 0 := le_antisymm h bot_le
  rw [physicalLaw, withDensity_apply _ measurableSet_Ioo] at hz
  have H := (lintegral_eq_zero_iff' ((density_measurable hp 0).ennreal_ofReal.aemeasurable)).mp hz
  have HH : ∀ᵐ x ∂volume.restrict (Ioo a b), False := by
    filter_upwards [H, ae_restrict_mem (μ := volume) measurableSet_Ioo] with x hx hx'
    exact (ENNReal.ofReal_pos.mpr (density_pos p (ha.trans hx'.1))).ne' hx
  have hz' : volume (Ioo a b) = 0 := by
    simpa [Measure.restrict_apply_univ] using ae_iff.mp HH
  rw [Real.volume_Ioo] at hz'
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hz'

theorem truth {p : V} (hp : p ∈ positiveDomain) :
    Measurable (logKernel p) ∧ Integrable (logKernel p) (physicalLaw 0 p) ∧
    0 < physicalLaw 0 p (Ioo 1 2) ∧ 0 < physicalLaw 0 p (Ioo 4 5) := by
  refine ⟨by unfold logKernel; fun_prop, ?_, window hp (by norm_num) (by norm_num),
    window hp (by norm_num) (by norm_num)⟩
  have hpos : ∀ᵐ x ∂physicalLaw 0 p, 0 < x := by
    rw [physicalLaw_map, ae_map_iff
      (by fun_prop : Measurable (fun y : ℝ ↦ 0 + exp y)).aemeasurable
      (measurableSet_Ioi : MeasurableSet (Ioi (0 : ℝ)))]
    exact ae_of_all _ fun x ↦ by simp [exp_pos]
  apply (truth_log_integrable hp 0).congr
  filter_upwards [hpos] with x hx
  rw [density_eq_kernel hx, sub_zero, log_exp]

end Asymptotics.GenBetaJointKernel
end
