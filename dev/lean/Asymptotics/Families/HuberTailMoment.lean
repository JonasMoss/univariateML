module

public import Asymptotics.Families.HuberTailRow
import Asymptotics.Families.CuspDeterministicUniform

set_option linter.style.header false

/-! # Uniform second moments on the Huber tail window

## Deviations

Location and scale stay fixed. Width zero denotes the normal face.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

open LeftHuberNormalNoise LeftHuberNormalExperiment
open GB2Cubic (Window Paths width lo hi width_bounds width_lo width_hi width_strict
  width_continuous radius radius_pos radius_limit near width_near best best_max outcome)

variable {b : ℕ → ℝ} {T u v : ℝ}
variable {a K : ℝ} {n : ℕ}
local notation "N" => gaussianReal 0 1

def second (b : ℕ → ℝ) (T K : ℝ) (n : ℕ) (s : Window) :=
  (n:ℝ) * ∫ z,row b T K n s z ^ 2 ∂N

theorem second_limit (hb : Base b) (hT : 0 < T) (hk : Active b T K) (s : Window) :
    Tendsto (fun n ↦ second b T K n s) atTop (𝓝 (12 * width T s ^ 3)) := by
  rcases (width_bounds hT s).1.eq_or_lt with he|hs
  · simp [second,row_zero he.symm,← he]
  have H := scaled_second _ (level_limit hb (shift (width T s)))
    (level_scale hb (shift (width T s)))
  rw [exp_shift hs,show info (sqrt (2*π) * width T s ^ 3) = 12 * width T s ^ 3 by
    have hπ : 0 < sqrt (2*π) := by positivity
    unfold info; field_simp] at H
  apply H.congr'
  filter_upwards [hk] with n hg
  rw [second,row_eq hT hg hs]

theorem second_uniform (hb : Base b) (hT : 0 < T) (hK : 0 < K) (hk : Active b T K) :
    ∀ ε > 0, ∀ᶠ n in atTop, ∀ s, |second b T K n s - 12 * width T s ^ 3| < ε := by
  let F (n : ℕ) (s : Window) (z : ℝ) := sqrt (n:ℝ) * row b T K n s z
  have he (n s) : (∫ z,F n s z ^ 2 ∂N) = second b T K n s := by
    simp only [F,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul,second]
  let M := max (72*K*T*(T/2)^2) (K*T^3)
  simp_rw [← he]
  refine Cusp.uniform_sq_moment_limit F _ (fun n s ↦ (row_two hT b K n s).const_mul _)
    (((width_continuous T).pow 3).const_mul _) (by norm_num : (0:ℝ)<2)
    (show 0 ≤ M by unfold M; positivity) ?_ ?_ ?_
  · filter_upwards with n s t
    simp only [F,← mul_sub,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul,rpow_two]
    exact (row_inc hT b hK n s t).trans
      (mul_le_mul_of_nonneg_right (le_max_left _ _) (sq_nonneg _))
  · filter_upwards [hk] with n hg s
    rw [he]
    rcases (width_bounds hT s).1.eq_or_lt with hz|hs
    · simpa [second,row_zero hz.symm] using (show 0 ≤ M by unfold M; positivity)
    apply le_trans _ (le_max_right _ _)
    simp only [second,row,ite_eq_left hg]
    exact (hg.two _ hs (width_bounds hT s).2).trans
      (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hs.le (width_bounds hT s).2 _) hK.le)
  intro t
  simp_rw [he]
  exact second_limit hb hT hk t

end
end Asymptotics.HuberTail
end
