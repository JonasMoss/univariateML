module

public import UnivariateML.Family.NIG2Contact

import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# Vanishing NIG likelihood for fixed tilt at a collapsing scale

At a fixed location and tilt the likelihood is bounded in absolute value by
the zero-tilt likelihood times a constant depending only on the residuals
and tilt. Thus a diverging shape kills even a half-mass contact.

## Deviations

The bound applies to contacts of at most half the sample, with at least one
observation off the held location. The scale tends to zero.
-/

@[expose] public section

namespace UnivariateML.NIGHeldRate

open Real Filter Finset NIGCollapse NIGExponent
open scoped Topology

private theorem tilt_bound {d : ℝ} (hd : 0 < d) (a b y : ℝ) :
    |density a b d y| ≤ |density a 0 d y| * exp (b * y) := by
  unfold density
  rw [abs_mul, abs_mul, abs_of_pos (exp_pos _), abs_of_pos (exp_pos _),
    mul_assoc, ← exp_add]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
  apply exp_le_exp.mpr
  have h : √(a ^ 2 - b ^ 2) ≤ √(a ^ 2 - (0 : ℝ) ^ 2) :=
    sqrt_le_sqrt (sub_le_sub_left (by simpa using sq_nonneg b) _)
  unfold exponent
  linarith only [mul_le_mul_of_nonneg_left h hd.le]

/-- A fixed tilt cannot sustain a competitive large-shape contact when at
most half the sample lies at the held location. -/
theorem fixed_rate_vanishes {n : ℕ} (x : Fin n → ℝ) {α β δ μ : ℕ → ℝ}
    {z b : ℝ} {i : Fin n} (hi : x i ≠ z) (hm : 2 * NIGCollapse.multiplicity x z ≤ n)
    (hα : Tendsto α atTop atTop) (hδ : Tendsto δ atTop (𝓝 0))
    (hz : ∀ᶠ k in atTop, μ k = z) (hb : ∀ᶠ k in atTop, β k = b)
    (hp : ∀ᶠ k in atTop, 0 < δ k ∧ |β k| < α k) :
    Tendsto (fun k ↦ likelihood x (α k) (β k) (δ k) (μ k)) atTop (𝓝 0) := by
  have h0 := NIG2Contact.wrong_side_subcritical_vanishes (β := fun _ ↦ 0)
    (μ := fun _ ↦ z) x hi hm hα hδ tendsto_const_nhds (by simp)
    (hp.mono fun k hk ↦ ⟨hk.1, by simpa using (abs_nonneg _).trans_lt hk.2⟩)
  have hu := h0.abs.mul_const (∏ j, exp (b * (x j - z)))
  rw [abs_zero, zero_mul] at hu
  rw [tendsto_zero_iff_abs_tendsto_zero]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (Eventually.of_forall fun _ ↦ abs_nonneg _) ?_
  filter_upwards [hz, hb, hp] with k hk₁ hk₂ hk₃
  simp only [Function.comp_apply, hk₁, hk₂, likelihood, Finset.abs_prod, ← prod_mul_distrib]
  exact prod_le_prod₀ (fun _ _ ↦ abs_nonneg _) (fun j _ ↦ tilt_bound hk₃.1 (α k) b (x j - z))

end UnivariateML.NIGHeldRate
