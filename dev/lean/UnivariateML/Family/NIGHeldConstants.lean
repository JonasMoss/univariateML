module

public import UnivariateML.Family.NIG2Mixture

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Normal inverse Gaussian likelihood at a held location

If all observations have equal positive distance from the location, the
normal with the optimal deterministic variance strictly dominates every
finite NIG at the same tilt. A path with that tilt and location approaches
the normal likelihood, so every finite candidate can be improved.

## Deviations

None. The constant sample at the held location uses scale collapse instead.
-/

@[expose] public section

namespace UnivariateML.NIGHeldConstants

open Real Filter MeasureTheory Set
open UnivariateML.NIGCollapse UnivariateML.NIG2Mixture UnivariateML.NIGNormal

/-- A common nonzero absolute residual gives a strict normal upper bound
at the positive root of the variance score. -/
theorem equal_distance_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {z d α β δ v : ℝ} (hx : ∀ i, |x i - z| = d) (hδ : 0 < δ) (hβ : |β| < α)
    (hv : 0 < v) (he : d ^ 2 = v + β ^ 2 * v ^ 2) :
    likelihood x α β δ z < ∏ i, exp (β * (x i - z)) * kernel |x i - z| β v := by
  have hγ : 0 < √(α ^ 2 - β ^ 2) := by
    apply sqrt_pos.mpr
    simpa only [sq_abs, sub_pos] using
      pow_lt_pow_left₀ hβ (abs_nonneg _) (by decide : 2 ≠ 0)
  let ν := mixingLaw δ (√(α ^ 2 - β ^ 2))
  let : IsProbabilityMeasure ν := mixingLaw_probability hδ hγ
  let : NullSingletonClass ν := by unfold ν mixingLaw; infer_instance
  have hm : Measurable (kernel d β) := by
    unfold kernel
    exact (by fun_prop : Measurable (fun w : ℝ ↦
      exp (-(log (2 * π * w)) / 2 - d ^ 2 / (2 * w) - β ^ 2 * w / 2))).ite
        measurableSet_Ioi measurable_const
  have hi : Integrable (kernel d β) ν := by
    refine (integrable_const (kernel d β v)).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ν.ae_ne v] with w hw
    have h : 0 ≤ kernel d β w := by unfold kernel; split <;> positivity
    rw [Real.norm_eq_abs, abs_of_nonneg h]
    exact (kernel_unique_max β hv he hw).le
  simp only [likelihood, ← gaussianMixture_eq_density hδ hβ, hx]
  exact equal_residual_gaussian_mixture_bound hn (fun i ↦ x i - z) hx hv he ν (ν.ae_ne v) hi

/-- Improve at fixed tilt and location, including on a two-level sample
symmetric about the held location with arbitrary multiplicities. -/
theorem equal_distance_improvement {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {z d α β δ : ℝ} (hd : 0 < d) (hx : ∀ i, |x i - z| = d) (hδ : 0 < δ) (hβ : |β| < α) :
    ∃ a s : ℝ, 0 < s ∧ |β| < a ∧ likelihood x α β δ z < likelihood x a β s z := by
  obtain ⟨v, ⟨hv, he⟩, _⟩ := kernel_positive_root hd β
  have hlt := equal_distance_bound hn x hx hδ hβ hv he
  obtain ⟨j, hj⟩ :=
    ((held_location_nig_normal_likelihood_path x z β hv).eventually (Ioi_mem_nhds hlt)).exists
  obtain ⟨hs, ha⟩ := (held_location_nig_normal_path hv β 0).1 j
  refine ⟨_, _, hs, ha, ?_⟩
  unfold likelihood
  simp only [density_eq_normalized ((abs_nonneg _).trans_lt ha) hs]
  exact hj

/-- No constant nonempty sample has a finite maximum with free shape and
scale, even when both tilt and location are held. -/
theorem constant_improvement {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (c z : ℝ) (hx : ∀ i, x i = c) {α β δ : ℝ} (hδ : 0 < δ) (hβ : |β| < α) :
    ∃ a s : ℝ, 0 < s ∧ |β| < a ∧ likelihood x α β δ z < likelihood x a β s z := by
  by_cases h : c = z
  · subst c
    obtain ⟨s, hs, hlt⟩ := constant_collapse hn z α β hβ (likelihood x α β δ z)
    exact ⟨α, s, hs.1, hβ, by simpa only [funext hx] using hlt⟩
  exact equal_distance_improvement hn x (abs_pos.mpr (sub_ne_zero.mpr h))
    (fun i ↦ by rw [hx i]) hδ hβ

end UnivariateML.NIGHeldConstants

end
