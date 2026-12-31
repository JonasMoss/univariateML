module

public import Asymptotics.Families.FKMLCriticalJoint
public import Asymptotics.Families.FKMLMixedResidual
import all Asymptotics.Families.FKMLMixedResidual
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The actual FKML location score at a critical endpoint

## Deviations
Issue #142. The opposite shape is strictly below one half. The location
score is normalized in outward gap units and evaluated at truth.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLCritical

variable {r : ℝ} (hr : r ∈ Ico (-1 : ℝ) (1/2))
include hr

theorem residual_mem : MemLp (remainder (1/2) r) 2 unitLaw := by
  let M := ∫ x, x⁻¹ ∂gapLaw (1/2) r
  have h := (contribution_memLp (b := 1/2) hr.2).comp_measurePreserving reflection
  apply ((h.abs.const_mul 2).add (memLp_const (56 + |M|))).mono'
    (measurable_remainder _ _).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have hr' : r ∈ Icc (-1:ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hl := power_le_gap half_mem.1 hr' ⟨hp.1.le,hp.2⟩
  have hg := (rpow_pos_of_pos hp.1 _).trans_le hl
  have he : remainder (1/2) r p =
      FKMLFractionalDensity.score (1/2) r p - 1 / gap (1/2) r p + M := by
    unfold remainder basePole poleTerm M
    rw [add_zero]
    ring
  rw [norm_eq_abs, he]
  change _ ≤ 2 * |contribution r (1/2) (1-p)| + (56 + |M|)
  apply (abs_add_le _ _).trans
  rcases le_total p (1/2) with hl'|hl'
  · have hb := FKMLFractionalDensity.score_error_closed
      (by constructor <;> norm_num : (1/2:ℝ) ∈ Ico (1/2) 1) hr' ⟨hp.1,hl'⟩
    norm_num at hb
    rw [one_div (gap (1/2) r p)]
    change |FKMLFractionalDensity.score (1/2) r p - (gap (1/2) r p)⁻¹| ≤ 56 at hb
    linarith [abs_nonneg (contribution r (1/2) (1-p))]
  have h₁ := contribution_bound half_mem.2 (b := r) hp
  have hx := self_le_rpow_of_le_one hp.1.le hp.2.le half_mem.2.le
  rw [Real.rpow_neg hp.1.le, ← div_eq_mul_inv, le_div_iff₀ (rpow_pos_of_pos hp.1 _)] at h₁
  have hu : |contribution (1/2) r p| ≤ 1 := by
    nlinarith [mul_le_mul_of_nonneg_left (hl'.trans hx) (abs_nonneg (contribution (1/2) r p))]
  have hh : |1 / gap (1/2) r p| ≤ 2 := by
    rw [abs_of_pos (by positivity), div_le_iff₀ hg]
    linarith
  rw [shift_eq, locationScore]
  refine (add_le_add_left (abs_sub _ _) _).trans ?_
  rw [abs_div, abs_neg, abs_of_pos half_mem.1]
  linarith [abs_sub (contribution r (1/2) (1-p)) (contribution (1/2) r p)]

theorem residual_mean : ∫ p, remainder (1/2) r p ∂unitLaw = 0 := by
  have hr1 : r < 1 := by linarith [hr.2]
  have hi := basePole_integrable half_mem (show r ∈ Icc (-1 : ℝ) 1 from ⟨hr.1,hr1.le⟩)
  have hj : Integrable (FKMLFractionalDensity.score (1/2) r) unitLaw := by
    simp_rw [show FKMLFractionalDensity.score (1/2) r =
        fun u ↦ -locationScore (1/2) r u / (1/2) from funext (shift_eq _ _)]
    exact (loc_int half_mem.2 hr1).neg.div_const _
  unfold remainder
  rw [integral_sub hj hi, basePole_mean_zero half_mem ⟨hr.1,hr1.le⟩]
  simp_rw [shift_eq]
  rw [integral_div, integral_neg, loc_mean half_mem.2 hr1, neg_zero, zero_div, sub_zero]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem residual_tight (s : IIDSample P unitLaw) :
    BoundedInProbability P (scaledSum s (remainder (1/2) r) (1/2)) := by
  rw [show scaledSum s (remainder (1/2) r) (1/2) = normalizedScore s (remainder (1/2) r) by
    funext n w
    simp only [scaledSum, normalizedScore, smul_eq_mul, sqrt_eq_rpow, div_eq_inv_mul]]
  exact boundedInProbability_of_limit
    (centered_clt s (measurable_remainder _ _) (residual_mem hr) (residual_mean hr))

end Asymptotics.FKMLCritical
