module

public import UnivariateML.Family.Base7GPD

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Joined generalized Pareto threshold and shape claims.

The sub-minus-one branch concerns unbounded finite interior values at the
upper endpoint, as in the source representation.
-/

@[expose] public section

namespace UnivariateML.J4GPD

open Set Filter Real GPD LocScaleGPD
open scoped Topology

/-- Atlas gpd / mu / criterion. Positive excesses attain on the fitted
shape domain, and a threshold contact gives a feasible divergent path. -/
theorem held_threshold {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (hy : ∀ i, 0 ≤ y i) :
    ((∃ s ξ, -1 ≤ ξ ∧ s ∈ scaleDomain y ξ ∧
      ∀ κ ≥ -1, ∀ t ∈ scaleDomain y κ, logLik y t κ ≤ logLik y s ξ) ↔
      ∀ i, 0 < y i) ∧
    ((∃ j, y j = 0) →
      let ξ := 2 * (n : ℝ)
      (∀ t : ℝ, exp (-t) ∈ scaleDomain y ξ) ∧
        Tendsto (fun t : ℝ ↦ logLik y (exp (-t)) ξ) atTop atTop) :=
  ⟨held_threshold_criterion hn y hy, fun ⟨_, hj⟩ ↦ held_threshold_tie_path hn y hy hj⟩

/-- Atlas gpd / xi / failure. The critical finite height is reached in
the scale-zero limit at the minimum and strictly exceeds every finite value. -/
theorem held_shape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {i : Fin n}
    (hi : ∀ k, x i ≤ x k) (ξ : ℝ) :
    let y := fun k ↦ x k - x i
    let V := {v | ∃ m s, s ∈ scaleDomain (fun k ↦ x k - m) ξ ∧
      v = logLik (fun k ↦ x k - m) s ξ}
    ((∀ k, x k = x i) → Tendsto (fun s ↦ logLik y s ξ) (𝓝[>] 0) atTop) ∧
    (0 < ξ → collapseExponent y ξ < 0 →
      Tendsto (fun s ↦ logLik y s ξ) (𝓝[>] 0) atTop) ∧
    ((∃ k, x i < x k) → 0 < ξ → collapseExponent y ξ = 0 →
      let H := ∑ k, if y k = 0 then (0 : ℝ) else -(1 + 1 / ξ) * log (ξ * y k)
      IsLUB V H ∧ (∀ v ∈ V, v < H) ∧
        Tendsto (fun s ↦ logLik y s ξ) (𝓝[>] 0) (𝓝 H)) ∧
    (ξ < -1 → ¬ BddAbove V) := by
  intro y V
  obtain ⟨hc, hd, ht, hu⟩ := Base7GPD.held_shape_failure hn x hi ξ
  refine ⟨hc, hd, ?_, hu⟩
  intro hnc hξ hA H
  obtain ⟨hL, hs⟩ := ht hnc hξ hA
  refine ⟨hL, hs, ?_⟩
  have h := held_positive_shape_collapse_trace y (fun k ↦ sub_nonneg.mpr (hi k)) hξ
  change Tendsto (fun s ↦ logLik y s ξ - collapseExponent y ξ * log s) _ (𝓝 H) at h
  simpa only [hA, zero_mul, sub_zero] using h

end UnivariateML.J4GPD
end
