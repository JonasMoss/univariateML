module

public import Asymptotics.Families.Gamma
import all Asymptotics.Families.Gamma
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # An integrable envelope for the generalized beta gamma face

Tilting a gamma law by a linear combination of the logarithm and
the observation changes its shape and rate. Both signs of the
logarithm are covered by keeping the two tilted shapes positive.

## Deviations

The gamma law uses rate parametrization and positive parameters.
-/

public section

open MeasureTheory ProbabilityTheory Real Set TauCeti.Probability

namespace Asymptotics.GenBetaGammaTilt

variable {q r : ℝ}

/-- Transfer a weighted integral to a gamma law with adjusted shape and rate. -/
theorem tilt {s t : ℝ} (hq : 0 < q) (hr : 0 < r) (hs : 0 < q + s) (ht : 0 < r - t)
    {g : ℝ → ℝ} (hg : Integrable g (gammaMeasure (q + s) (r - t))) :
    Integrable (fun y ↦ exp (s * log y + t * y) * g y) (gammaMeasure q r) := by
  rw [integrable_gammaMeasure_iff_integrableOn_Ioi hq hr]
  rw [integrable_gammaMeasure_iff_integrableOn_Ioi hs ht] at hg
  let A := r ^ q / Real.Gamma q
  let B := (r - t) ^ (q + s) / Real.Gamma (q + s)
  have hB : B ≠ 0 := (div_pos (rpow_pos_of_pos ht _) (Gamma_pos_of_pos hs)).ne'
  refine (hg.const_mul (A / B)).congr ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
  have hp : 0 < y := hy
  change A / B * (B * y ^ (q + s - 1) * exp (-((r - t) * y)) * g y) =
    A * y ^ (q - 1) * exp (-(r * y)) * (exp (s * log y + t * y) * g y)
  rw [show q + s - 1 = q - 1 + s by ring, rpow_add hp, exp_add,
    mul_comm s (log y), ← rpow_def_of_pos hp,
    show -((r - t) * y) = -(r * y) + t * y by ring, exp_add]
  field_simp

theorem polynomial (hq : 0 < q) (hr : 0 < r) (c : ℝ) :
    Integrable (fun y ↦ (c * (1 + |log y| + y ^ 2)) ^ 2) (gammaMeasure q r) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hp : (q, r) ∈ UnivariateML.Gamma.domain := ⟨hq, hr⟩
  have hl : MemLp (fun y ↦ |log y|) 2 (gammaMeasure q r) := by
    simpa [Gamma.directionStatistic] using
      (Gamma.directional_partition_moments hp (1, 0)).1.norm
  have hy : MemLp (fun y : ℝ ↦ y ^ 2) 2 (gammaMeasure q r) := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
    simp only [← pow_mul]
    exact integrable_pow_gammaMeasure hq hr 4
  exact ((((memLp_const (1 : ℝ)).add hl).add hy).const_mul c).integrable_sq

theorem tilted (hq : 0 < q) (hr : 0 < r) (c : ℝ) :
    Integrable (fun y : ℝ ↦ (1 + exp (c + q / 2 * |log y| + r / 2 * |y|)) *
      (c * (1 + |log y| + y ^ 2)) ^ 2) (gammaMeasure q r) := by
  let g (y : ℝ) := (c * (1 + |log y| + y ^ 2)) ^ 2
  have he (s : ℝ) (hs : 0 < q + s) :
      Integrable (fun y ↦ exp (c + s * log y + r / 2 * y) * g y) (gammaMeasure q r) := by
    have ht : 0 < r - r / 2 := by linarith
    have h := tilt hq hr hs ht (polynomial hs ht c)
    simp only [add_assoc c, exp_add c, mul_assoc]
    exact h.const_mul (exp c)
  have h₁ := he (q / 2) (by linarith)
  have h₂ := he (-(q / 2)) (by linarith)
  refine ((polynomial hq hr c).add (h₁.add h₂)).mono' (by fun_prop) ?_
  filter_upwards [ae_pos_gammaMeasure q r] with y hy
  rw [Real.norm_eq_abs, abs_of_nonneg (by positivity), abs_of_pos hy, add_mul, one_mul]
  simp only [Pi.add_apply, g]
  refine add_le_add_right ?_ _
  rcases le_total 0 (log y) with h | h
  · rw [abs_of_nonneg h]
    exact le_add_of_nonneg_right (by positivity)
  rw [abs_of_nonpos h, mul_neg, ← neg_mul]
  exact le_add_of_nonneg_left (by positivity)

end Asymptotics.GenBetaGammaTilt
end
