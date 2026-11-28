module

public import UnivariateML.Family.Frechet

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.Frechet

variable {n : ℕ}

/-- Atlas Fréchet, lambda, criterion and failure. Using gaps from the sample
minimum, positive exponent gives attainment, negative exponent gives
divergence, and zero exponent gives an unattained finite collapse height. -/
theorem j5_heldShape_classification (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) (hz : ∃ i, g i = 0) {lam : ℝ} (hl : 0 < lam) :
    ((∃ p ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik g lam q.1 q.2) domain p) ↔
      0 < collapseExponent g lam) ∧
    (collapseExponent g lam < 0 →
      Tendsto (profile g lam) (𝓝[>] 0) atTop ∧
      ∀ B : ℝ, ∃ p ∈ domain, B < logLik g lam p.1 p.2) ∧
    (collapseExponent g lam = 0 →
      Tendsto (profile g lam) (𝓝[>] 0) (𝓝 (collapseValue g lam)) ∧
      IsLUB ((fun p : ℝ × ℝ ↦ logLik g lam p.1 p.2) '' domain) (collapseValue g lam) ∧
      ∀ p ∈ domain, logLik g lam p.1 p.2 < collapseValue g lam) := by
  have hneg := heldShape_unbounded hn hg hz hl
  have heq (he : collapseExponent g lam = 0) :=
    (heldShape_collapse_eq hn hg hz hl he).2
  refine ⟨⟨?_, ?_⟩, hneg, heq⟩
  · rintro ⟨p, hp, hm⟩
    by_contra! he
    rcases he.lt_or_eq with hlt | hzero
    · obtain ⟨q, hq, hbest⟩ := (hneg hlt).2 (logLik g lam p.1 p.2)
      exact hbest.not_ge (hm hq)
    · obtain ⟨_, hLub, hlt⟩ := heq hzero
      apply (hlt p hp).not_ge
      apply hLub.2
      rintro _ ⟨q, hq, rfl⟩
      exact hm hq
  · intro he
    obtain ⟨p, ⟨hp, hm⟩, _⟩ := heldShape_joint_unique hn hg hz hl he
    exact ⟨p, hp, hm⟩

end UnivariateML.Frechet

end
