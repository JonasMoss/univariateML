module

public import Asymptotics.Families.ParetoClanEdge
public import Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.JumpReduction
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

/-!
# Pareto II as a unit-exponent moving-threshold law

At unit power and unit lower beta shape, the physical density is the
pushforward of an exponential variable by the inverse log-excess chart.

## Deviations

The density formula is for strict support. At contact the moving law's density
is defined to be zero. This single point has zero mass and the laws agree exactly.
-/

public section

open Set MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ParetoClanMoving

/-- Inside the support the unit-exponent density has the Pareto II form. -/
theorem unit_pareto2_density {μ σ α x : ℝ} (hσ : 0 < σ) (hα : 0 < α) (hx : μ < x) :
    density μ σ 1 1 α x = exp (log α - log σ - (α + 1) * log (1 + (x - μ) / σ)) := by
  have hb : UnivariateML.Beta.logBeta (1, α) = -log α := by
    unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
    simp only [Gamma_one, one_mul]
    rw [add_comm (1 : ℝ) α, Gamma_add_one hα.ne',
      show Gamma α / (α * Gamma α) = α⁻¹ by field_simp [(Gamma_pos_of_pos hα).ne']]
    exact log_inv α
  rw [density, ite_eq_left hx, GB2LogLaw.logDensity_eq, hb, log_one, one_mul, one_mul,
    exp_sub (log (x - μ)) (log σ), exp_log (sub_pos.mpr hx), exp_log hσ]
  congr 1
  ring

/-- The inverse log-excess map has the required Jacobian on positive observations. -/
private theorem unit_jacobian {μ σ α y : ℝ} (hσ : 0 < σ) (hα : 0 < α) (hy : 0 < y) :
    ENNReal.ofReal |σ * exp y| *
        ENNReal.ofReal (density μ σ 1 1 α (μ + σ * (exp y - 1))) =
      exponentialPDF α y := by
  have hx := lt_add_of_pos_right μ (mul_pos hσ (sub_pos.mpr (one_lt_exp_iff.mpr hy)))
  rw [unit_pareto2_density hσ hα hx, add_sub_cancel_left, mul_div_cancel_left₀ _ hσ.ne',
    add_sub_cancel, log_exp, exponentialPDF_of_nonneg hy.le, ← ENNReal.ofReal_mul (abs_nonneg _),
    abs_of_pos (mul_pos hσ (exp_pos y))]
  congr 1
  rw [exp_sub, exp_sub, exp_log hα, exp_log hσ, add_mul, one_mul, exp_add, exp_neg]
  field_simp

/-- The unit-exponent moving law agrees with the exponential construction
used in the joint endpoint limit. -/
theorem unit_pareto2_law {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    law μ σ 1 1 α = Threshold.pareto2Law μ σ α := by
  let f (y : ℝ) := μ + σ * (exp y - 1)
  have hm : Measurable f := by unfold f; fun_prop
  have hi : Function.Injective f := by
    intro y z h
    exact exp_injective (sub_left_inj.mp (mul_left_cancel₀ hσ.ne' (add_left_cancel h)))
  have hr : Ioi μ ⊆ range f := by
    intro x hx
    have h := div_pos (sub_pos.mpr hx) hσ
    refine ⟨log (1 + (x - μ) / σ), ?_⟩
    unfold f
    rw [exp_log (by positivity), add_sub_cancel_left, mul_div_cancel₀ _ hσ.ne']
    ring
  apply Measure.ext
  intro A hA
  let T := f ⁻¹' A
  have hT : MeasurableSet T := hm hA
  have hd (y : ℝ) : HasDerivWithinAt f (σ * exp y) T y :=
    ((((Real.hasDerivAt_exp y).sub_const 1).const_mul σ).const_add μ).hasDerivWithinAt
  have hj := lintegral_image_eq_lintegral_abs_deriv_mul hT
    (fun y _ ↦ hd y) hi.injOn (fun x ↦ ENNReal.ofReal (density μ σ 1 1 α x))
  rw [Threshold.pareto2Law, Measure.map_apply hm hA, law, withDensity_apply _ hA]
  change _ = (volume.withDensity (exponentialPDF α)) T
  rw [withDensity_apply _ hT]
  refine Eq.trans ?_ (hj.trans ?_)
  · rw [show f '' T = A ∩ range f from image_preimage_eq_inter_range]
    refine le_antisymm ?_ (lintegral_mono_set inter_subset_left)
    refine le_trans ?_ (lintegral_mono_set (inter_subset_inter_right A hr))
    rw [← lintegral_indicator hA, ← lintegral_indicator (hA.inter measurableSet_Ioi)]
    apply le_of_eq
    apply lintegral_congr
    intro x
    by_cases hx : μ < x
    · by_cases ha : x ∈ A <;> simp [hx, ha]
    · simp [density, hx]
  · apply lintegral_congr_ae
    filter_upwards [ae_restrict_of_ae ((volume : Measure ℝ).ae_ne 0)] with y hy
    rcases lt_or_gt_of_ne hy with hy | hy
    · have hn : ¬ μ < f y := not_lt.mpr (by
        unfold f
        exact add_le_of_nonpos_right
          (mul_nonpos_of_nonneg_of_nonpos hσ.le (sub_nonpos.mpr (exp_lt_one_iff.mpr hy).le)))
      simp [density, hn, exponentialPDF_of_neg hy]
    · exact unit_jacobian hσ hα hy

end Asymptotics.ParetoClanMoving

end
