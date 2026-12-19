module

public import Asymptotics.Basic.BlockPacking
public import Mathlib.Analysis.SpecialFunctions.Exp
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Negligible pair errors on a growing block

Two standardized Gaussian values with correlation bounded by ρ < 1
produce an exponential gain in the pair tail relative to the single
excursion scale. This dominates both the block length and grid sizes.

## Deviations

The estimate treats the deterministic error term only. Block lengths
are bounded by the sixth power of the level and the grid scale is the
inverse square of that level.
-/

public section
open Filter Topology Real
namespace Asymptotics.BlockPacking

private theorem sizes {B u d : ℝ} (hb : 0 < B) (hd : 0 < d) (hu : 1 ≤ u)
    (hB : B ≤ u ^ 6) :
    (count B d : ℝ) ^ 2 *
        ((size d (1 / u ^ 2) : ℝ) * size d (1 / u ^ 2)) / B ≤
      ((d + 1) ^ 2 / d ^ 2) * u ^ 10 := by
  have hu' := one_pos.trans_le hu
  have hc : (count B d : ℝ) ≤ B / d := Nat.floor_le (div_nonneg hb.le hd.le)
  have hs : (size d (1 / u ^ 2) : ℝ) ≤ (d + 1) * u ^ 2 := by
    unfold size
    rw [Nat.cast_add, Nat.cast_one]
    have h := Nat.floor_le (show 0 ≤ d / (1 / u ^ 2) by positivity)
    rw [div_div_eq_mul_div, div_one] at h ⊢
    linarith [one_le_pow₀ hu (n := 2)]
  calc
    _ ≤ (B / d) ^ 2 * (((d + 1) * u ^ 2) * ((d + 1) * u ^ 2)) / B := by
      gcongr
    _ = (d + 1) ^ 2 / d ^ 2 * B * u ^ 4 := by field_simp
    _ ≤ (d + 1) ^ 2 / d ^ 2 * u ^ 6 * u ^ 4 := by gcongr
    _ = _ := by ring

theorem block_error {u B : ℕ → ℝ} {d ρ : ℝ} (hu : Tendsto u atTop atTop)
    (hb : Tendsto B atTop atTop) (hB : ∀ᶠ n in atTop, B n ≤ (u n) ^ 6)
    (hd : 0 < d) (hp : 0 ≤ ρ) (hp' : ρ < 1) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) / B n * ((count (B n) d : ℝ) ^ 2 *
      ((size d (1 / (u n) ^ 2) : ℝ) * size d (1 / (u n) ^ 2) *
        exp (-(u n ^ 2) / (1 + ρ))))) atTop (𝓝 0) := by
  let c : ℝ := 1 / (1 + ρ) - 1 / 2
  have hc : 0 < c := sub_pos.mpr
    ((div_lt_div_iff₀ (by norm_num) (by positivity)).mpr (by linarith))
  have ht := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero 5).comp
    (((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hu).const_mul_atTop hc)).const_mul
      ((d + 1) ^ 2 / d ^ 2 / c ^ 5)
  rw [mul_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht ?_ ?_
  · filter_upwards [hb.eventually (eventually_gt_atTop 0)] with n hn
    positivity
  filter_upwards [hu.eventually (eventually_ge_atTop 1),
    hb.eventually (eventually_gt_atTop 0), hB] with n hn hn' h
  refine le_trans ?_ ((mul_le_mul_of_nonneg_right (sizes hn' hd hn h)
    (exp_pos (-(c * u n ^ 2))).le).trans_eq ?_)
  · apply le_of_eq
    rw [show -(c * u n ^ 2) = u n ^ 2 / 2 + -(u n ^ 2) / (1 + ρ) by unfold c; ring, exp_add]
    ring
  · simp only [Function.comp_apply]
    field_simp

end Asymptotics.BlockPacking
end
