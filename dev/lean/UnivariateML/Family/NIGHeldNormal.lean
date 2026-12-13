module

public import UnivariateML.Family.NIGNormalFace

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
# Normal limits with held NIG location

For fixed location z and tilt b, the density ratio at z + 1 and z - 1
determines the only possible normal center at a given precision. Conversely
a diverging scale and a matching shape realize this center. Allowing the
tilt to vary gives every normal center at each positive precision.

## Deviations

These results address the normal face only. Center identification needs
pointwise convergence and the eventual holds, with no additional assumptions
on how the shape and scale escape.
-/

@[expose] public section

namespace UnivariateML.NIGHeldNormal

open Real Filter NIGExponent NIGCollapse
open scoped Topology

private theorem reflected (a b d : ℝ) :
    density a b d 1 = density a b d (-1) * exp (2 * b) := by
  unfold density exponent q
  rw [neg_sq, mul_assoc, ← exp_add]
  congr 2
  ring

/-- The ratio across two points symmetric about the held location identifies
the tilt in any pointwise normal limit. -/
theorem center_eq {α β δ μ : ℕ → ℝ} {κ c z b : ℝ} (hk : 0 < κ)
    (hz : ∀ᶠ k in atTop, μ k = z) (hb : ∀ᶠ k in atTop, β k = b)
    (hd : ∀ y : ℝ, Tendsto (fun k ↦ density (α k) (β k) (δ k) (y - μ k))
      atTop (𝓝 (√(κ / (2 * π)) * exp (-(κ * (y - c) ^ 2 / 2))))) :
    c = z + b / κ := by
  have h := (hd (z - 1)).mul (tendsto_const_nhds (x := exp (2 * b)))
  have e := tendsto_nhds_unique (hd (z + 1)) (h.congr' (by
    filter_upwards [hz, hb] with k hk₁ hk₂
    simp only [hk₁, hk₂, add_sub_cancel_left, sub_right_comm z 1 z, sub_self,
      zero_sub, reflected]))
  rw [mul_assoc, ← exp_add] at e
  have hp : 0 < √(κ / (2 * π)) := by positivity
  have he := exp_injective (mul_left_cancel₀ hp.ne' e)
  rw [← sub_eq_iff_eq_add', eq_div_iff hk.ne']
  linear_combination he / 2

private theorem radius_ratio {d : ℕ → ℝ} (hd : ∀ k, 0 < d k)
    (ht : Tendsto d atTop atTop) (y : ℝ) :
    Tendsto (fun k ↦ q (d k) y / d k) atTop (𝓝 1) := by
  have hy : Tendsto (fun k ↦ y / d k) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop ht
  have h : Tendsto (fun k ↦ √(1 + (y / d k) ^ 2)) atTop (𝓝 1) := by
    simpa using ((hy.pow 2).const_add 1).sqrt
  apply h.congr
  intro k
  have hp := hd k
  apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos (show 0 < q (d k) y by
    unfold q
    positivity) hp)).mpr
  rw [← sq, div_pow, q, sq_sqrt (by positivity)]
  field_simp

/-- With fixed location and tilt every compatible normal face is reachable. -/
theorem fixed_tilt_path {n : ℕ} (x : Fin n → ℝ) (z b : ℝ) {κ : ℝ} (hk : 0 < κ) :
    ∃ a d : ℕ → ℝ, (∀ k, 0 < d k ∧ |b| < a k) ∧
      Tendsto (fun k ↦ likelihood x (a k) b (d k) z) atTop
        (𝓝 (∏ i, √(κ / (2 * π)) * exp (-(κ * (x i - (z + b / κ)) ^ 2 / 2)))) := by
  let d (k : ℕ) := (k : ℝ) + 1
  let a (k : ℕ) := κ * q (d k) (b / κ)
  have hd (k : ℕ) : 0 < d k := by unfold d; positivity
  have ht : Tendsto d atTop atTop :=
    tendsto_atTop_add_const_right _ _ tendsto_natCast_atTop_atTop
  have hq (k : ℕ) (y : ℝ) : 0 < q (d k) y := by
    have := hd k
    unfold q
    positivity
  have hp (k : ℕ) : 0 < d k ∧ |b| < a k := by
    have hu : |b / κ| < q (d k) (b / κ) := by
      rw [← sqrt_sq_eq_abs]
      exact sqrt_lt_sqrt (sq_nonneg _) (lt_add_of_pos_left _ (sq_pos_of_pos (hd k)))
    rw [abs_div, abs_of_pos hk, div_lt_iff₀ hk, mul_comm] at hu
    exact ⟨hd k, hu⟩
  have hQ : Tendsto (fun k ↦ q (d k) z) atTop atTop := by
    apply tendsto_atTop_mono _ ht
    intro k
    exact (sqrt_sq (hd k).le).symm.trans_le (sqrt_le_sqrt (le_add_of_nonneg_right (sq_nonneg z)))
  have hκ : Tendsto (fun k ↦ a k * d k ^ 2 / q (d k) z ^ 3) atTop (𝓝 κ) := by
    have h := ((radius_ratio hd ht (b / κ)).const_mul κ).div
      ((radius_ratio hd ht z).pow 3) (by norm_num)
    simp only [one_pow, mul_one, div_one] at h
    apply h.congr
    intro k
    dsimp [a]
    field_simp [(hd k).ne', (hq k z).ne']
  refine ⟨a, d, hp, tendsto_finsetProd _ fun i _ ↦ ?_⟩
  apply NIGNormalFace.normal_escaping_radius_face (α := a) (δ := d)
    (μ := fun _ ↦ z) (β := fun _ ↦ b)
    (c := fun _ ↦ z + b / κ) hk (x i) hQ hκ tendsto_const_nhds
  apply Eventually.of_forall
  intro k
  refine ⟨(hp k).1, (hp k).2, ?_⟩
  rw [add_sub_cancel_left]
  unfold a
  field_simp [(hq k (b / κ)).ne']

/-- Any center is reachable when the tilt is free and location is fixed. -/
theorem free_tilt_path {n : ℕ} (x : Fin n → ℝ) (z c : ℝ) {κ : ℝ} (hk : 0 < κ) :
    ∃ a d : ℕ → ℝ, (∀ k, 0 < d k ∧ |(c - z) * κ| < a k) ∧
      Tendsto (fun k ↦ likelihood x (a k) ((c - z) * κ) (d k) z) atTop
        (𝓝 (∏ i, √(κ / (2 * π)) * exp (-(κ * (x i - c) ^ 2 / 2)))) := by
  simpa only [mul_div_cancel_right₀ _ hk.ne', add_sub_cancel] using
    fixed_tilt_path x z ((c - z) * κ) hk

end UnivariateML.NIGHeldNormal
