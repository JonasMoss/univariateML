module

public import Asymptotics.LocScale.Moments
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-! # Normal asymptotics in mean and standard-deviation coordinates -/

public section

open Set MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.LocScale.Normal

local notation "V" => EuclideanSpace ℝ (Fin 2)

@[expose] noncomputable def loss (z : ℝ) : ℝ := z ^ 2 / 2 + log (sqrt (2 * π))
local notation "d" => baseDensity loss

private theorem contDiff_loss : ContDiff ℝ 2 loss := by unfold loss; fun_prop

private theorem deriv_loss (z : ℝ) : deriv loss z = z := by
  have h := (((hasDerivAt_id z).pow 2).div_const 2).add_const (log (sqrt (2 * π)))
  have hh : HasDerivAt loss z z := by
    convert h using 1
    · rfl
    · norm_num
  exact hh.deriv

private theorem second_deriv (z : ℝ) : deriv (deriv loss) z = 1 := by
  rw [show deriv loss = id from funext deriv_loss]
  exact (hasDerivAt_id z).deriv

private theorem convex_loss : ConvexOn ℝ univ loss := by
  apply convexOn_of_deriv2_nonneg' convex_univ
    (contDiff_loss.differentiable (by norm_num)).differentiableOn
    contDiff_loss.differentiable_deriv_two.differentiableOn
  intro z _
  change 0 ≤ deriv (deriv loss) z
  rw [second_deriv]
  exact zero_le_one

private theorem density_eq (z : ℝ) : d z = (sqrt (2 * π))⁻¹ * exp (-(1 / 2) * z ^ 2) := by
  have hp : 0 < sqrt (2 * π) := sqrt_pos.mpr (by positivity)
  rw [baseDensity, loss, neg_add, exp_add, exp_neg (log _), exp_log hp, mul_comm]
  congr 2
  ring

private theorem integrable_density_mul_pow (k : ℕ) : Integrable (fun z ↦ d z * z ^ k) := by
  have h := integrable_rpow_mul_exp_neg_mul_sq (b := 1 / 2) (s := (k : ℝ))
    (by norm_num) (by linarith [Nat.cast_nonneg (α := ℝ) k])
  have he (z : ℝ) : d z * z ^ k = (sqrt (2 * π))⁻¹ * (z ^ (k : ℝ) * exp (-(1 / 2) * z ^ 2)) := by
    rw [density_eq, rpow_natCast]
    ring
  simp_rw [he]
  exact h.const_mul _

private theorem isProbabilityMeasure_law {p : V} (hp : p ∈ domain) :
    IsProbabilityMeasure (law loss p) := by
  apply LocScale.isProbabilityMeasure_law hp contDiff_loss.continuous
  · change Integrable d
    simpa using integrable_density_mul_pow 0
  change (∫ z, d z) = 1
  simp_rw [density_eq, integral_const_mul, integral_gaussian]
  have h : π / (1 / 2) = 2 * π := by ring
  rw [h, inv_mul_cancel₀ (sqrt_pos.mpr (by positivity)).ne']

private theorem integrable_score_weight :
    Integrable (fun z ↦ d z * ((1 + z ^ 2) * (1 + deriv loss z ^ 2 + |deriv (deriv loss) z|))) := by
  simp_rw [deriv_loss, second_deriv, abs_one]
  have hi := (((integrable_density_mul_pow 0).const_mul 2).add
    ((integrable_density_mul_pow 2).const_mul 3)).add (integrable_density_mul_pow 4)
  convert hi using 1
  funext z
  simp only [Pi.add_apply]
  ring

/-- The regular normal MLE in the dossier's `(mean, sd)` coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ domain) (sample : IIDSample P (law loss p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (logDensity loss) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information loss p) := by
  let := isProbabilityMeasure_law hp
  have h := scoreMoments_and_curvature contDiff_loss hp integrable_score_weight
    (fun z ↦ by simp [second_deriv]) (by simp [second_deriv])
  apply LocScale.mle_limit hp convex_loss sample h.1 _ m hmax
  exact remainderMoments_of_bounded_second_deriv contDiff_loss hp (C := 1)
    (fun z ↦ by simp [second_deriv]) (affine_sq_memLp_of_fourth_moment hp contDiff_loss.continuous
      (integrable_density_mul_pow 4)) h.2

end Asymptotics.LocScale.Normal

end
