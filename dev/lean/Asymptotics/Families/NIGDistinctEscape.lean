module

public import UnivariateML.Family.NIG2Escape
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Finset
open scoped Topology BigOperators

namespace Asymptotics.NIGDistinctEscape

open UnivariateML.NIG2Escape UnivariateML.NIGCollapse

theorem multiplicity_le_one {n : ℕ} {x : Fin n → ℝ}
    (hx : Function.Injective x) (z : ℝ) : UnivariateML.NIGCollapse.multiplicity x z ≤ 1 := by
  classical
  unfold UnivariateML.NIGCollapse.multiplicity
  apply Finset.card_le_one.mpr
  intro a ha b hb
  exact hx ((Finset.mem_filter.mp ha).2.trans (Finset.mem_filter.mp hb).2.symm)

theorem strict_mass_safe {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) : massSafe x := by
  constructor
  · intro z
    have := multiplicity_le_one hx z
    omega
  · intro z _
    have := multiplicity_le_one hx z
    omega

/-- On a block of at least four distinct observations only genuine law
faces can remain competitive. Neither critical contact can occur. -/
theorem law_trace {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) {i j : Fin n} (hij : x i < x j)
    {u : ℕ → Param} {ε : ℝ} (he : 0 < ε)
    (hp : ∀ᶠ k in atTop, u k ∈ feasible)
    (hL : ∀ᶠ k in atTop, ε ≤ joint x (u k)) (hescape : escaping u) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧ ∃ L > 0,
      Tendsto (joint x ∘ u ∘ φ) atTop (𝓝 L) ∧
      (∃ f : ℝ → ℝ,
        (∀ y, Tendsto (fun k ↦ density (u (φ k)).1 (u (φ k)).2.1
          (u (φ k)).2.2.1 (y-(u (φ k)).2.2.2)) atTop (𝓝 (f y))) ∧
        L = ∏ i, f (x i)) := by
  obtain ⟨φ,hφ,L,hpos,hl,ht⟩ :=
    competitive_escape_subsequence x hij (strict_mass_safe hn hx) he hp hL hescape
  refine ⟨φ,hφ,L,hpos,hl,?_⟩
  cases ht with
  | normal κ c hκ hd hL =>
    exact ⟨_,hd,hL⟩
  | boundedShape a b d z ha hb hd hα hβ hδ hμ hpoint hL =>
    exact ⟨_,hpoint,hL⟩
  | inverseGaussian s h t z hs hh ht _ _ _ hd hL =>
    exact ⟨_,hd,hL⟩
  | halfMass z a b v hm ha hb hα hβ hδ hμ hv hL hU =>
    have := multiplicity_le_one hx z
    omega
  | thirdMass z s T hs hside hm hα hδ hμ hh hT ht hr hL =>
    have := multiplicity_le_one hx z
    omega

end Asymptotics.NIGDistinctEscape
