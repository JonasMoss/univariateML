module

public import UnivariateML.Family.FoldedNormal

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.Positivity

set_option linter.style.header false

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.FoldedNormal

variable {n : ℕ}

/-- Atlas folded normal, sigma, criterion, failure and uniqueness. The
maximizer always exists and is unique. It is zero precisely when the second
moment is at most the held variance. -/
theorem j5_heldScale_classification (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 ≤ x i) {t : ℝ} (ht : 0 < t) :
    (∃! μ, μ ∈ Ici (0 : ℝ) ∧ IsMaxOn (fun m ↦ logLik x m t) (Ici 0) μ) ∧
    (IsMaxOn (fun m ↦ logLik x m t) (Ici 0) 0 ↔ m₂ x ≤ t) := by
  by_cases hm : m₂ x ≤ t
  · have hlt := heldScale_zero hn hx ht hm
    have hmax : IsMaxOn (fun m ↦ logLik x m t) (Ici 0) 0 := by
      intro m hm'
      rcases (show 0 ≤ m from hm').eq_or_lt with he | hp
      · subst m
        exact le_rfl
      · exact (hlt m hp).le
    refine ⟨⟨0, ⟨le_rfl, hmax⟩, ?_⟩, iff_of_true hmax hm⟩
    intro m ⟨hm', hbest⟩
    by_contra he
    exact (hlt m (lt_of_le_of_ne hm' (Ne.symm he))).not_ge (hbest le_rfl)
  · obtain ⟨r, hr, _, _, hlt⟩ := heldScale_positive hn hx ht (lt_of_not_ge hm)
    refine ⟨⟨r, ⟨hr.le, ?_⟩, ?_⟩, iff_of_false ?_ hm⟩
    · intro m hm'
      by_cases he : m = r
      · subst m
        exact le_rfl
      · exact (hlt m hm' he).le
    · intro m ⟨hm', hbest⟩
      by_contra he
      exact (hlt m hm' he).not_ge (hbest hr.le)
    · intro hbest
      exact (hlt 0 le_rfl hr.ne).not_ge (hbest hr.le)

/-- Atlas folded normal, mu, criterion. A positive residual second
moment about the held location is necessary and sufficient. -/
theorem j5_heldLocation_exists_iff (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    {μ : ℝ} (hμ : 0 ≤ μ) :
    (∃ t ∈ Ioi (0 : ℝ), IsMaxOn (logLik x μ) (Ioi 0) t) ↔ 0 < D x μ := by
  constructor
  · rintro ⟨t, _, hm⟩
    by_contra! he
    have hnonneg : 0 ≤ D x μ := by
      unfold D avg
      positivity
    have ht := heldLocation_unbounded (le_antisymm he hnonneg)
    obtain ⟨u, hu, hlt⟩ := ((show ∀ᶠ u : ℝ in 𝓝[>] (0 : ℝ), 0 < u from self_mem_nhdsWithin).and
      (ht.eventually (eventually_gt_atTop (logLik x μ t)))).exists
    exact hlt.not_ge (hm hu)
  · intro h
    obtain ⟨r, _, hr, _, hlt⟩ := heldLocation hn hx hμ h
    refine ⟨r, hr, ?_⟩
    intro t ht
    by_cases he : t = r
    · subst t
      exact le_rfl
    · exact (hlt t ht he).le

end UnivariateML.FoldedNormal

end
