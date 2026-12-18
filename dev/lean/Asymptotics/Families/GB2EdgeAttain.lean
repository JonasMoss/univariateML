module

public import Mathlib.Topology.Instances.Real.Lemmas
import Mathlib.Topology.Sequences
import Mathlib.Topology.Order.Compact

set_option linter.style.header false

/-! # Attainment by a competitive trial or the hard fit

The nonnegative gains form a compact set if every competitive sequence
has a subsequence of gains converging to the gain of a trial. No topology
on the space of trials is needed.

## Deviations

This deterministic result treats the hard value as zero. It makes no
claim of uniqueness or measurability of a maximizer.
-/

@[expose] public section
open Set Filter Topology
namespace Asymptotics.GB2Edge

theorem attain_or_hard {α : Type*} (f : α → ℝ)
    (hc : ∀ p : ℕ → α, (∀ n, 0 ≤ f (p n)) → ∃ q : α, ∃ φ : ℕ → ℕ, StrictMono φ ∧
      Tendsto (fun n ↦ f (p (φ n))) atTop (𝓝 (f q))) :
    (∀ p, f p ≤ 0) ∨ ∃ q, 0 < f q ∧ ∀ p, f p ≤ f q := by
  by_cases h : ∀ p, f p ≤ 0
  · exact Or.inl h
  obtain ⟨p₀,h₀⟩ := not_forall.mp h
  have hp₀ := lt_of_not_ge h₀
  let S := {y : ℝ | ∃ p, 0 ≤ f p ∧ f p = y}
  have hS : IsCompact S := by
    apply isCompact_iff_isSeqCompact.mpr
    intro y hy
    choose p hp he using hy
    obtain ⟨q,φ,hφ,ht⟩ := hc p hp
    have hq := ge_of_tendsto ht (Eventually.of_forall fun n ↦ hp (φ n))
    exact ⟨f q,⟨q,hq,rfl⟩,φ,hφ,ht.congr fun n ↦ he (φ n)⟩
  have hm : f p₀ ∈ S := ⟨p₀,hp₀.le,rfl⟩
  obtain ⟨_,⟨q,_,rfl⟩,hmax⟩ := hS.exists_isMaxOn ⟨f p₀,hm⟩ continuousOn_id
  have hq : 0 < f q := hp₀.trans_le (hmax hm)
  refine Or.inr ⟨q,hq,fun p ↦ ?_⟩
  rcases le_total (f p) 0 with hp|hp
  · exact hp.trans hq.le
  exact hmax (show f p ∈ S from ⟨p,hp,rfl⟩)

end Asymptotics.GB2Edge
end
