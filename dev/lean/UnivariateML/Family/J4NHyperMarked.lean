module

public import UnivariateML.Family.Discrete4NHyper

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Held-marked negative hypergeometric population escape. -/

@[expose] public section

namespace UnivariateML.J4NHyperMarked

open Set Filter Real
open scoped Topology

open Discrete4NHyper

/-- Atlas nhyper / m / failure. Positive observations give a
cutoff at any positive comparison height. On all-zero data both finite
and arbitrarily large populations attain one at stopping count zero. -/
theorem held_mark {h m : ℕ} (x : Fin h → ℕ) :
    ((∃ N r, m ≤ N ∧ r ≤ m ∧ ∀ i, Compatible N m r (x i)) →
      ∃ N r, m ≤ N ∧ r ≤ m ∧ (∀ i, Compatible N m r (x i)) ∧
        ∀ M s, m ≤ M → s ≤ m → (∀ i, Compatible M m s (x i)) →
          totalLikelihood x M m s ≤ totalLikelihood x N m r) ∧
    (∀ C > (0 : ℝ), (∃ i, 0 < x i) →
      ∃ B : ℕ, ∀ N ≥ B, ∀ r, (∀ i, Compatible N m r (x i)) →
      totalLikelihood x N m r < C) ∧
    ((∀ i, x i = 0) → ∀ N ≥ m, (∀ i, Compatible N m 0 (x i)) ∧
      totalLikelihood x N m 0 = 1 ∧ ∀ M k r, totalLikelihood x M k r ≤ 1) := by
  refine ⟨held_mark_attainment x, fun C hC hx ↦ held_mark_positive_cutoff x hx hC, ?_⟩
  intro hx N hN
  refine ⟨fun i ↦ by simp [Compatible, hN, hx i], held_zero_stop_flat x hN hx, ?_⟩
  intro M k r
  rw [show x = fun _ ↦ 0 from funext hx]
  exact (constant_attains_saturated (h := h) 0).2 M k r

end UnivariateML.J4NHyperMarked
end
