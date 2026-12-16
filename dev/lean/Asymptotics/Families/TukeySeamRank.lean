module

public import Asymptotics.Families.TukeySeamQuantile
import all UnivariateML.Family.AE10TukeyLambda

set_option linter.style.header false

/-!
# Rank of the Tukey quantile differential through the logistic shape

Differentiate in probability at the median and lower quartile.
The shape derivatives of the log quantile slopes differ strictly
there, so a location or scale perturbation cannot mask shape.

## Deviations

This concerns the quantile differential for all shapes at most one.
Converting rank to positive Fisher information requires a score
identity and integrability.
-/

@[expose] public section

open Real Set Filter Topology
open UnivariateML.TLHeldScale (Q)

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {l u : ℝ} {p v : V}

theorem quartile_slope_gap (hl : l ≤ 1) :
    jacL l (1/4) < log (1/2) * jac l (1/4) := by
  have h₁ : (3/4 : ℝ)^(l-1) ≤ (1/4 : ℝ)^(l-1) :=
    rpow_le_rpow_of_nonpos (by norm_num) (by norm_num) (sub_nonpos.mpr hl)
  have h₂ := mul_le_mul_of_nonpos_right h₁
    (log_nonpos (by norm_num : (0 : ℝ) ≤ 1/2) (by norm_num))
  have h₃ := mul_neg_of_pos_of_neg
    (rpow_pos_of_pos (by norm_num : (0 : ℝ) < 3/4) (l-1))
    (log_neg (by norm_num : (0 : ℝ) < 3/4) (by norm_num))
  have h₄ : log (1/4) = 2 * log (1/2) := by
    rw [show (1/4 : ℝ) = (1/2 : ℝ)^2 by norm_num, log_pow]
    norm_num
  unfold jacL jac
  rw [show (1 : ℝ) - 1/4 = 3/4 by norm_num, h₄]
  linarith only [h₂,h₃]

theorem quantile_tangent_rank (hs : 0 < p 1) (hl : p 2 ≤ 1)
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, v 0 + v 1 * Q (p 2) u + p 1 * v 2 * jet 1 (p 2) u = 0) :
    v = 0 := by
  have hd (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) :
      v 1 * jac (p 2) u + p 1 * v 2 * jacL (p 2) u = 0 := by
    have hQ : HasDerivAt (Q (p 2)) (jac (p 2) u) u :=
      UnivariateML.AE10TukeyLambda.quantile_deriv hu
    have hJ : HasDerivAt (jet 1 (p 2)) (jacL (p 2) u) u := by
      simpa only [pow_one, jacL] using jet_prob_deriv hu 1 (p 2)
    have he : (fun _ : ℝ ↦ (0 : ℝ)) =ᶠ[𝓝 u]
        (fun t ↦ v 0 + v 1 * Q (p 2) t + p 1 * v 2 * jet 1 (p 2) t) := by
      filter_upwards [isOpen_Ioo.mem_nhds hu] with t ht
      exact (h t ht).symm
    have H := ((hQ.const_mul (v 1)).const_add (v 0)).add (hJ.const_mul (p 1 * v 2))
    exact (H.congr_of_eventuallyEq he).unique (hasDerivAt_const u 0)
  have hc := hd (1/2) (by norm_num)
  have hJ : jacL (p 2) (1/2) = log (1/2) * jac (p 2) (1/2) := by
    unfold jacL jac
    rw [show (1 : ℝ) - 1/2 = 1/2 by norm_num]
    ring
  rw [hJ, ← mul_assoc, ← add_mul] at hc
  have hc' := (mul_eq_zero.mp hc).resolve_right
    (jac_pos (l := p 2) (u := 1/2) (by norm_num)).ne'
  have hq := hd (1/4) (by norm_num)
  have h2 : p 1 * v 2 * (jacL (p 2) (1/4) - log (1/2) * jac (p 2) (1/4)) = 0 := by
    linear_combination hq - jac (p 2) (1/4) * hc'
  have hv₂ := (mul_eq_zero.mp ((mul_eq_zero.mp h2).resolve_right
    (sub_neg.mpr (quartile_slope_gap hl)).ne)).resolve_left hs.ne'
  rw [hv₂, mul_zero, zero_mul, add_zero] at hc'
  have hv₀ := h (1/2) (by norm_num)
  rw [hv₂, hc', mul_zero, zero_mul, zero_mul, add_zero, add_zero] at hv₀
  ext i
  fin_cases i <;> simp [hv₀,hc',hv₂]

end Asymptotics.TukeyLambdaRegular.Seam

end
