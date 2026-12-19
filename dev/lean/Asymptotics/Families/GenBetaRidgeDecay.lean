module

public import Asymptotics.Families.GenBetaRidgeCovariance
import Asymptotics.Families.GenBetaRidgeLocalCorr
import Asymptotics.Families.GenBetaRidgeCross
import Asymptotics.Families.GenBetaRidgePair

set_option linter.style.header false

/-! # Exponential decay of the stationary correlation

At a lag t the two powers have ratio exp t. Shift both powers upward
together to reduce the covariance approximation error to the same
order as the raw mixed-moment bound.

## Deviations

The decay exponent is chosen for block separation. No optimality
of the exponent is claimed.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {a b : ℝ}

private theorem centered_cross (ha : 0 < a) (hb : 0 < b) :
    (∫ y, (kernel (a * y) + center (1 / a)) *
      (kernel (b * y) + center (1 / b)) ∂expMeasure 1) ≤
      ∫ y, kernel (a * y) * kernel (b * y) ∂expMeasure 1 := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hi := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2
  have he (y : ℝ) :
      (kernel (a * y) + center (1 / a)) * (kernel (b * y) + center (1 / b)) =
        kernel (a * y) * kernel (b * y) + kernel (a * y) * center (1 / b) +
        center (1 / a) * (kernel (b * y) + center (1 / b)) := by ring
  have h₁ := pair_kernel_integrable ha hb
  have h₂ := (hi.integrable (by norm_num)).mul_const (center (1 / b))
  have h₃ := (kernel_integrable hb).const_mul (center (1 / a))
  have hh := h₁.add h₂
  simp only [Pi.add_def] at hh
  simp_rw [he]
  rw [integral_add hh h₃, integral_add h₁ h₂, integral_const_mul, kernel_centered hb,
    integral_mul_const, kernel_mean ha, mul_zero, add_zero, neg_mul]
  exact add_le_of_nonpos_right (neg_nonpos.mpr (mul_nonneg (center_bounds ha).1
    (center_bounds hb).1))

private theorem cross_to_corr {C L : ℝ} (ha : 0 < a) (hb : 0 < b) (hl : 0 < L)
    (h : (∫ y, kernel (a * y) * kernel (b * y) ∂expMeasure 1) ≤ C / (L * √a * √b)) :
    corr (log b - log a) ≤ C / info / L + 3 / (2 * min a b) := by
  have hi := info_pos
  have he (y : ℝ) : scoreOne a y * scoreOne b y =
      (√a * √b / info) * ((kernel (a * y) + center (1 / a)) *
        (kernel (b * y) + center (1 / b))) := by
    rw [scoreOne, scoreOne, div_mul_div_comm, mul_self_sqrt hi.le]
    ring
  have hu : (∫ y, scoreOne a y * scoreOne b y ∂expMeasure 1) ≤ C / info / L := by
    simp_rw [he]
    rw [integral_const_mul]
    refine (mul_le_mul_of_nonneg_left ((centered_cross ha hb).trans h)
      (show 0 ≤ √a * √b / info by positivity)).trans_eq ?_
    field_simp
  linarith [(abs_le.mp (score_covariance ha hb)).1]

private theorem corr_abs_arg (t : ℝ) : corr |t| = corr t := by
  rcases le_total 0 t with ht | ht
  · rw [abs_of_nonneg ht]
  rw [abs_of_nonpos ht, corr_neg]

theorem corr_decay :
    ∃ C > (0 : ℝ), ∀ t : ℝ, |corr t| ≤ C * exp (-|t| / 4) := by
  obtain ⟨K, hk, h⟩ := kernel_cross
  have hi := info_pos
  refine ⟨K / info + 3 / 2, by positivity, ?_⟩
  intro t
  let L := exp (|t| / 4)
  have hl : 1 ≤ L := Real.one_le_exp_iff.mpr (by positivity)
  have hl' := one_pos.trans_le hl
  have he := cross_to_corr hl' (by positivity) hl' (h hl' hl le_rfl)
  have hu : L ≤ L^4 * L := le_mul_of_one_le_left hl'.le (one_le_pow₀ hl)
  have hh : log (L^4 * L) - log L = |t| := by
    rw [log_mul (by positivity) hl'.ne', log_pow, show log L = |t| / 4 from log_exp _]
    norm_num
    ring
  rw [hh, min_eq_left hu] at he
  rw [abs_of_nonneg (corr_nonneg t), ← corr_abs_arg t, neg_div, exp_neg]
  refine he.trans_eq ?_
  change K / info / L + 3 / (2 * L) = (K / info + 3 / 2) * L⁻¹
  ring

theorem corr_gap {h : ℝ} (hh : 0 < h) :
    ∃ ρ ∈ Ioo (0 : ℝ) 1, ∀ t : ℝ, h ≤ |t| → |corr t| ≤ ρ := by
  obtain ⟨R, hR⟩ := eventually_atTop.mp
    (corr_atTop.eventually (gt_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num)))
  obtain ⟨u, hu, hu'⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (le_max_left h R)) corr_continuous.continuousOn
  have hl := corr_abs_lt_one (hh.trans_le hu.1).ne'
  refine ⟨max (1 / 2) (corr u), ⟨lt_of_lt_of_le (by norm_num) (le_max_left _ _),
    max_lt (by norm_num) ((le_abs_self _).trans_lt hl)⟩, ?_⟩
  intro t ht
  rw [abs_of_nonneg (corr_nonneg t), ← corr_abs_arg t]
  rcases le_total R |t| with h₁ | h₁
  · exact (hR _ h₁).le.trans (le_max_left _ _)
  exact (hu' ⟨ht, h₁.trans (le_max_right _ _)⟩).trans (le_max_right _ _)

end
end Asymptotics.GenBetaRidge
end
