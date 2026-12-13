module

public import Mathlib.Topology.Connected.Basic
public import Mathlib.Topology.Compactness.Compact
import Mathlib.Data.Set.Finite.Lattice

set_option linter.style.header false

/-!
# Gluing local descriptions of a set into a finite component bound

The coordinates may send a noncompact set into a compact rectangle.
The pieces over a neighborhood may extend past it and need only be
preconnected. This allows the local descriptions to come from graphs
with open ends.
-/

@[expose] public section

namespace UnivariateML.ComponentCover

open Set Topology

variable {X Y : Type} [TopologicalSpace X] [TopologicalSpace Y]

/-- Finitely many preconnected subsets of S cover the points over U. -/
def pieces (S : Set X) (p : X → Y) (U : Set Y) : Prop :=
  ∃ C : Set (Set X), C.Finite ∧ (∀ c ∈ C, IsPreconnected c ∧ c ⊆ S) ∧
    S ∩ p ⁻¹' U ⊆ ⋃₀ C

/-- No continuity of the coordinates is needed once local covers are given. -/
theorem finite_components {S : Set X} {p : X → Y} {K : Set Y}
    (hk : IsCompact K) (hp : MapsTo p S K)
    (hl : ∀ y ∈ K, ∃ U ∈ 𝓝[K] y, pieces S p U) :
    (connectedComponentIn S '' S).Finite := by
  have h : pieces S p K := by
    apply hk.induction_on (p := pieces S p) _ _ _ hl
    · exact ⟨∅,finite_empty,by simp,by simp⟩
    · rintro U V hUV ⟨C,hf,hc,hcov⟩
      exact ⟨C,hf,hc,(inter_subset_inter_right _ (preimage_mono hUV)).trans hcov⟩
    · rintro U V ⟨C,hf,hc,hcov⟩ ⟨D,hg,hd,hcov'⟩
      refine ⟨C ∪ D,hf.union hg,?_,?_⟩
      · rintro c (h | h)
        · exact hc c h
        · exact hd c h
      · rw [sUnion_union,preimage_union,inter_union_distrib_left]
        exact union_subset_union hcov hcov'
  obtain ⟨C,hf,hc,hcov⟩ := h
  have hfin (c : Set X) (h : c ∈ C) : (connectedComponentIn S '' c).Finite := by
    apply Set.Subsingleton.finite
    rintro _ ⟨x,hx,rfl⟩ _ ⟨y,hy,rfl⟩
    exact connectedComponentIn_eq ((hc c h).1.subset_connectedComponentIn hx (hc c h).2 hy)
  apply (hf.biUnion hfin).subset
  rintro _ ⟨x,hx,rfl⟩
  obtain ⟨c,hc',hxc⟩ := hcov ⟨hx,hp hx⟩
  exact mem_iUnion₂.mpr ⟨c,hc',mem_image_of_mem _ hxc⟩

end UnivariateML.ComponentCover
