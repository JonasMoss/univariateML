module

public import UnivariateML.Family.GEV

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set Real

namespace UnivariateML.GEV

variable {n : ℕ}

/-- Atlas GEV, xi, criterion, failure and uniqueness. At a held shape,
the minimum-multiplicity test applies for positive shape, and the closed
interval from minus one to zero attains on nonconstant data. Constants and
shapes below minus one diverge. The positive-shape equality branch gives
an unattained finite supremum. -/
theorem j5_fixedShape_classification (hn : 0 < n) (x : Fin n → ℝ) (xi : ℝ) :
    ∃ m, (∀ i, m ≤ x i) ∧ (∃ i, x i = m) ∧
      ((∃ p, IsMLE x xi p) ↔ LocationScale.Nonconstant x ∧ -1 ≤ xi ∧
        (0 < xi → xi * Frechet.minimumCount (lowerGaps x m) <
          n - Frechet.minimumCount (lowerGaps x m))) ∧
      (∀ p q, IsMLE x xi p → IsMLE x xi q → p = q) ∧
      ((¬ LocationScale.Nonconstant x ∨ xi < -1) →
        ¬ BddAbove (logLik x xi '' domain x xi)) ∧
      (0 < xi → Frechet.collapseExponent (lowerGaps x m) xi⁻¹ < 0 →
        ¬ BddAbove (logLik x xi '' domain x xi)) ∧
      (0 < xi → Frechet.collapseExponent (lowerGaps x m) xi⁻¹ = 0 →
        let A := n * (log (1 + xi⁻¹) - 1) - (1 + xi⁻¹) * ∑ i, log (x i - m)
        IsLUB (logLik x xi '' domain x xi) A ∧ ∀ p ∈ domain x xi, logLik x xi p < A) := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  obtain ⟨i, _, hi⟩ := Finset.exists_min_image Finset.univ x Finset.univ_nonempty
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ x Finset.univ_nonempty
  have hmin (k : Fin n) := hi k (Finset.mem_univ k)
  have hmax (k : Fin n) := hj k (Finset.mem_univ k)
  have hz : ∃ k, x k = x i := ⟨i, rfl⟩
  have hc (h : ¬ LocationScale.Nonconstant x) : ¬ BddAbove (logLik x xi '' domain x xi) := by
    apply constant_unbounded hn (m := x i)
    intro k
    by_contra he
    exact h ⟨k, i, he⟩
  have hv {p : ℝ × ℝ} (hp : IsMLE x xi p) : LocationScale.Nonconstant x := by
    by_contra he
    refine hc he ⟨logLik x xi p, ?_⟩
    rintro _ ⟨q, hq, rfl⟩
    exact hp.2 hq
  refine ⟨x i, hmin, hz, ⟨?_, ?_⟩, ?_, ?_, ?_, ?_⟩
  · rintro ⟨p, hp⟩
    exact ⟨hv hp, (fixed_shape_exists_iff (hv hp) hmin hz).mp ⟨p, hp⟩⟩
  · rintro ⟨h, ht⟩
    exact (fixed_shape_exists_iff h hmin hz).mpr ht
  · intro p q hp hq
    exact fixed_shape_unique (hv hp) hp hq
  · rintro (h | h)
    · exact hc h
    · exact negative_unbounded h hmax ⟨j, rfl⟩
  · intro hxi he
    exact positive_unbounded hn hxi hmin hz he
  · intro hxi he
    exact positive_collapse_eq hn hxi hmin hz he

end UnivariateML.GEV

end
