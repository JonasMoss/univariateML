module

public import Asymptotics.Families.GenBetaRidgeBlockEvent
public import Asymptotics.Families.GenBetaRidgeDecay
import Asymptotics.Basic.Bonferroni

set_option linter.style.header false

/-! # Pair bounds for signed exceedances on subgrids

Same-sign pairs use the uniform correlation gap for separated times.
Opposite signs give nonpositive signed covariance at every lag and
therefore require no separation.

## Deviations

The bound is for finite, possibly repeated, grids and nonnegative
thresholds. The correlation bound is an explicit input.
-/

public section
open Real Set MeasureTheory
namespace Asymptotics.GenBetaRidge

variable {J K : Type*} [Fintype J] [Fintype K]

theorem hit_pair (t : J → ℝ) (f f' : K → J) {σ τ u ρ g : ℝ}
    (hs : |σ| = 1) (ht : |τ| = 1) (hu : 0 ≤ u) (hp : 0 ≤ ρ)
    (hc : ∀ x : ℝ, g ≤ |x| → |corr x| ≤ ρ)
    (hsep : σ = τ → ∀ i j, g ≤ |t (f i) - t (f' j)|) :
    (blockLaw t).real (hit f σ u ∩ hit f' τ u) ≤
      (Fintype.card K : ℝ) * Fintype.card K * exp (-(u ^ 2) / (1 + ρ)) := by
  have he (e : K → J) (s : ℝ) : hit e s u = ⋃ i, {x : J → ℝ | u < s * x (e i)} := by
    ext x
    simp [hit]
  rw [he, he]
  refine Bonferroni.union_inter_upper _ _ (fun i j ↦ ?_)
  refine grid_joint_tail (fun k ↦ exp (t k)) (f i) (f' j) hu hs ht hp ?_
  simp only [targetCov, (exp_pos _).ne', ite_false, log_exp]
  by_cases h : σ = τ
  · refine (le_abs_self _).trans ?_
    rw [abs_mul, abs_mul, hs, ht, one_mul, one_mul]
    exact hc _ (by rw [abs_sub_comm]; exact hsep h i j)
  have he' : σ * τ = -1 := by
    rcases (abs_eq (by norm_num : (0 : ℝ) ≤ 1)).mp hs with hs' | hs' <;>
      rcases (abs_eq (by norm_num : (0 : ℝ) ≤ 1)).mp ht with ht' | ht' <;>
      simp_all
  rw [he', neg_one_mul]
  exact (neg_nonpos.mpr (corr_nonneg _)).trans hp

end Asymptotics.GenBetaRidge
end
