module

public import UnivariateML.Family.LomaxPeaks
import UnivariateML.Family.LomaxStep
import UnivariateML.Family.LomaxCounts
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sharp multiplicity of the Lomax MLE

The upper bound is `LomaxPeaks.global_bound`. Here we realize every count
strictly below the number of distinct sample values. Every positive count
can occur both at and strictly above the optimized exponential height.

## Deviations

We construct ordinary finite samples of positive reals. The sample size is
existential and values may repeat. We make no algebraicity assumption on
the observations and use no transcendence hypothesis.
-/

public section

namespace UnivariateML.LomaxPeaks

open Lomax LomaxScale

/-- For each positive number `k` of distinct observations, one sample size
suffices to realize every count from zero through `k - 1`. -/
theorem all_counts (k : ℕ) (hk : 0 < k) :
    ∃ n : ℕ, 0 < n ∧ ∀ j : ℕ, j < k →
      ∃ x : Fin n → ℝ, (∀ i, 0 < x i) ∧ (Finset.univ.image x).card = k ∧
        (winners x).Finite ∧ (winners x).ncard = j ∧
        ∀ p ∈ winners x, logLik x p.1 p.2 = bestExp x := by
  cases k with
  | zero => exact (Nat.lt_irrefl _ hk).elim
  | succ k =>
    obtain ⟨n, ⟨a⟩⟩ := charts k
    refine ⟨n, a.hn, fun j hj ↦ ?_⟩
    obtain ⟨x, hx, hc, hw, he⟩ := a.realize j (Nat.le_of_lt_succ hj)
    exact ⟨x, hx, hc, (global_bound a.hn hx).1, hw, he⟩

/-- Even with a strict improvement over the optimized exponential, every
positive count below the number of distinct values occurs. -/
theorem all_counts_above (k : ℕ) (hk : 0 < k) :
    ∃ n : ℕ, 0 < n ∧ ∀ j : ℕ, 0 < j → j < k →
      ∃ x : Fin n → ℝ, (∀ i, 0 < x i) ∧ (Finset.univ.image x).card = k ∧
        (winners x).Finite ∧ (winners x).ncard = j ∧
        ∀ p ∈ winners x, bestExp x < logLik x p.1 p.2 := by
  cases k with
  | zero => exact (Nat.lt_irrefl _ hk).elim
  | succ k =>
    obtain ⟨n, ⟨a⟩⟩ := charts k
    refine ⟨n, a.hn, fun j hj0 hj ↦ ?_⟩
    obtain ⟨x, hx, hc, hw, he⟩ := a.realize_above j hj0 (Nat.le_of_lt_succ hj)
    exact ⟨x, hx, hc, (global_bound a.hn hx).1, hw, he⟩

/-- Exactly `m` global MLEs can occur on just `m + 1` distinct levels.
By `global_bound` fewer levels cannot suffice. -/
theorem sharp (m : ℕ) :
    ∃ n : ℕ, 0 < n ∧ ∃ x : Fin n → ℝ, (∀ i, 0 < x i) ∧
      (Finset.univ.image x).card = m + 1 ∧ (winners x).Finite ∧
      (winners x).ncard = m ∧ ∀ p ∈ winners x, logLik x p.1 p.2 = bestExp x := by
  obtain ⟨n, hn, h⟩ := all_counts (m + 1) (Nat.succ_pos m)
  exact ⟨n, hn, h m (Nat.lt_succ_self m)⟩

end UnivariateML.LomaxPeaks
