module

public import Asymptotics.Families.GenBetaRidgeCopies
public import Asymptotics.Families.GenBetaRidgeWindow
import Asymptotics.Families.GenBetaRidgeDecay

set_option linter.style.header false

/-! # Covariance comparison for separated log-power grids

Translation preserves all within-block covariances by stationarity.
A gap of sixty log-log units bounds each cross-block covariance by
a constant times the inverse fifth power of the log sample size.

## Deviations

This is an entrywise bound, uniform over finite grids and block counts.
It places no restriction on the spacing inside a block.
-/

@[expose] public section
open Real Filter MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

def blockPower (S : Type) {J : Type} (t : J → ℝ) {m : ℕ} (c : Fin m → ℝ)
    (i : S × Fin m × J) : ℝ :=
  exp (t i.2.2 + c i.2.1)

theorem spaced_second :
    ∃ K > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ {S J : Type} [Fintype S] [Fintype J]
      (t : J → ℝ) {m : ℕ} (c : Fin m → ℝ),
      (∀ i k, i ≠ k → ∀ j l, 60 * radius n ≤ |(t j + c i) - (t l + c k)|) →
      ∀ i j : S × Fin m × J,
      |(∫ x, x i * x j ∂gridGaussian (blockPower S t c)) - ∫ x, x i * x j ∂copies S t m| ≤
        K / (log n)^5 := by
  obtain ⟨K, hK, hdec⟩ := corr_decay
  refine ⟨K, hK, ?_⟩
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [radius_atTop.eventually (eventually_ge_atTop 0),
    hlog.eventually (eventually_gt_atTop 0)] with n hr hl
  change 0 < log n at hl
  intro S J _ _ t m c hsep i j
  rw [grid_second, copies_second]
  simp only [blockPower, targetCov, (exp_pos _).ne', ite_false, log_exp]
  by_cases h : i.2.1 = j.2.1
  · rw [ite_eq_left h, h, add_sub_add_right_eq_sub, sub_self, abs_zero]
    positivity
  rw [ite_eq_right h, sub_zero]
  have hg := hsep _ _ (Ne.symm h) j.2.2 i.2.2
  refine (hdec _).trans ?_
  have he : exp (5 * radius n) = (log n)^5 := by
    simpa using (exp_nat_mul (radius n) 5).trans (congrArg (· ^ 5) (exp_log hl))
  rw [← he, div_eq_mul_inv K, ← exp_neg]
  exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (by linarith)) hK.le

end
end Asymptotics.GenBetaRidge
end
