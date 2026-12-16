module

public import Asymptotics.Families.TukeyBoundaryDeriv
public import Asymptotics.Families.TukeySeamInformation
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

set_option linter.style.header false

/-! # The Tukey curvature integral and Fisher information

The boundary derivative is the sum of mixed curvature and the product
of two scores. Integrating over the uniform quantile coordinate gives
the negative information identity when both endpoint terms vanish.

## Deviations

Integrability of the curvature and the two boundary limits are inputs.
The score product identity only needs positive scale and shape below
one half.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V}

theorem curvature_integral (hs : 0 < p 1) (hl : p 2 < 1 / 2) (v w : V)
    (hi : IntegrableOn (curvature p v w) (Ioo 0 1))
    (h0 : Tendsto (boundary p v w) (𝓝[>] 0) (𝓝 0))
    (h1 : Tendsto (boundary p v w) (𝓝[<] 1) (𝓝 0)) :
    (∫ u in Ioo (0 : ℝ) 1, curvature p v w u) =
      -(∫ u in Ioo (0 : ℝ) 1, score p v u * score p w u) := by
  have hprod : IntegrableOn (fun u ↦ score p v u * score p w u) (Ioo 0 1) :=
    (score_memLp hs hl v).integrable_mul (score_memLp hs hl w)
  have hd (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) := boundary_deriv hs v w hu
  have he := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hd
    ((intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one).mpr (hi.add hprod)) h0 h1
  rw [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo,
    integral_add hi hprod, sub_self] at he
  exact eq_neg_of_add_eq_zero_left he

theorem score_product_information (hs : 0 < p 1) (hl : p 2 < 1 / 2) (i j : Fin 3) :
    (∫ u in Ioo (0 : ℝ) 1, score p (EuclideanSpace.single i 1) u *
      score p (EuclideanSpace.single j 1) u) = information p i j := by
  have h : p 2 < 1 := by linarith
  have hm (k : Fin 3) : Measurable (fun x ↦ gradient p x k) := by
    simpa [EuclideanSpace.inner_single_right] using
      projection_measurable hs (EuclideanSpace.single k 1)
  have hc (k : Fin 3) : (∫ x, gradient p x k ∂law p) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using
      gradient_centered hs hl (EuclideanSpace.single k 1)
  change _ = covariance (fun x ↦ gradient p x i) (fun x ↦ gradient p x j) (law p)
  simp only [covariance,hc,sub_zero]
  have hmul : Measurable (fun x ↦ gradient p x i * gradient p x j) := (hm i).mul (hm j)
  rw [← quantile_law ⟨hs,h.le⟩ h,integral_map (measurable_physical p).aemeasurable
    hmul.aestronglyMeasurable]
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  simp [gradient,rankCoord_physical ⟨hs,h.le⟩ h hu,hu]

end Asymptotics.TukeyLambdaRegular.Seam
