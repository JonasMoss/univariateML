module

public import Asymptotics.Families.GenBetaRidgeBlockEvent
public import Asymptotics.Basic.BlockPacking
import Asymptotics.Basic.Bonferroni

set_option linter.style.header false

/-! # Covering the ridge scan by short blocks

Every grid point belongs to a short block. An upper bound for a single
sign on any such block therefore gives an upper bound for the full scan.

## Deviations

Blocks can overlap at their boundaries and the final block may be empty.
No disjointness or independence is needed for the union bound.
-/

public section
open Set MeasureTheory
namespace Asymptotics.GenBetaRidge
open BlockPacking Bonferroni

theorem blocks_upper {J S : Type*} [Fintype J] [Fintype S] (t : J → ℝ) (σ : S → ℝ)
    {B d u upper : ℝ} (hd : 0 < d) (ht : ∀ j, t j ∈ Icc 0 B)
    (h : ∀ (U : Set J) [Fintype U] (c : ℝ), (∀ j : U, t j - c ∈ Icc 0 d) → ∀ s,
      (blockLaw t).real (hit (fun j : U ↦ j.val) (σ s) u) ≤ upper) :
    blockProb t σ u ≤ (Fintype.card S : ℝ) * (↑(count B d + 1) * upper) := by
  classical
  let U (i : Fin (count B d + 1)) := {j | t j - i.val * d ∈ Icc 0 d}
  let E (s : S) (i) := hit (fun j : U i ↦ j.val) (σ s) u
  have hs : exceed (J := J) σ u ⊆ ⋃ s, ⋃ i, E s i := by
    rintro x ⟨s, j, hx⟩
    obtain ⟨i, hi⟩ := cover t hd ht j
    exact mem_iUnion.mpr ⟨s, mem_iUnion.mpr ⟨i, ⟨⟨j, hi⟩, hx⟩⟩⟩
  refine (measureReal_mono (μ := blockLaw t) hs).trans (union_upper _ fun s ↦ ?_)
  simpa only [Fintype.card_fin] using
    (union_upper (P := blockLaw t) (E s) fun i ↦ h (U i) (i.val * d) (fun j ↦ j.property) s)

end Asymptotics.GenBetaRidge
end
