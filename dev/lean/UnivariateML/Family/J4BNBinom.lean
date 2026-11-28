module

public import UnivariateML.Family.Discrete3BNBinom

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! The canonical beta-negative-binomial orbit and the zero-count branch.

## Deviations

The Poisson mixture representation and its strict comparison for
positive-count samples are outside this statement. -/

@[expose] public section

namespace UnivariateML.J4BNBinom

open Set Filter Discrete3BNBinom

/-- Atlas bnbinom / all free / uniqueness, orbit and all-zero clauses.
The winning labels are invariant under interchange of size and beta.
The orbit contains one label on the seam and two off the seam. -/
theorem winning_orbits {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ × ℝ ↦ logLikelihood x p.1 p.2.1 p.2.2
    let W := {p ∈ D | IsMaxOn L D p}
    let swap := fun p : ℝ × ℝ × ℝ ↦ (p.2.2,p.2.1,p.1)
    (∀ p, p ∈ W ↔ swap p ∈ W) ∧
    (∀ p ∈ W,
      (p.1 = p.2.2 ↔ {p, swap p} = ({p} : Set (ℝ × ℝ × ℝ))) ∧
      (p.1 ≠ p.2.2 → p ≠ swap p) ∧
      ∃! q, q ∈ ({p, swap p} : Set (ℝ × ℝ × ℝ)) ∧ q.1 ≤ q.2.2) ∧
    ((∀ i, x i = 0) → W = ∅) := by
  intro D L W swap
  have hinv (p : ℝ × ℝ × ℝ) : swap (swap p) = p := by rcases p with ⟨r,a,b⟩; rfl
  have hD (p : ℝ × ℝ × ℝ) (hp : p ∈ D) : swap p ∈ D := ⟨hp.2.2,hp.2.1,hp.1⟩
  have hL (p : ℝ × ℝ × ℝ) : L p = L (swap p) :=
    logLikelihood_swap x p.1 p.2.1 p.2.2
  have transport (p : ℝ × ℝ × ℝ) (hp : p ∈ W) : swap p ∈ W := by
    refine ⟨hD p hp.1, fun q hq ↦ ?_⟩
    change L q ≤ L (swap p)
    rw [← hL p, hL q]
    exact hp.2 (hD q hq)
  refine ⟨fun p ↦ ⟨transport p, fun h ↦ hinv p ▸ transport (swap p) h⟩, ?_, ?_⟩
  · intro p _
    have hfixed : p = swap p ↔ p.1 = p.2.2 := by
      constructor
      · exact fun he ↦ congrArg Prod.fst he
      · rcases p with ⟨r,a,b⟩
        intro h
        change r = b at h
        subst b
        rfl
    refine ⟨⟨fun h ↦ by rw [← hfixed.mpr h]; simp, ?_⟩, mt hfixed.mp, ?_⟩
    · intro h
      have he : swap p ∈ ({p} : Set (ℝ × ℝ × ℝ)) := h ▸ mem_insert_of_mem _ rfl
      exact hfixed.mp (mem_singleton_iff.mp he).symm
    · by_cases h : p.1 ≤ p.2.2
      · refine ⟨p, ⟨mem_insert _ _, h⟩, ?_⟩
        rintro q ⟨hq,hq'⟩
        rcases mem_insert_iff.mp hq with rfl | hs
        · rfl
        · have h' := mem_singleton_iff.mp hs
          subst q
          exact (hfixed.mpr (h.antisymm hq')).symm
      · have h' := (lt_of_not_ge h).le
        refine ⟨swap p, ⟨mem_insert_of_mem _ rfl, h'⟩, ?_⟩
        rintro q ⟨hq,hq'⟩
        rcases mem_insert_iff.mp hq with rfl | hs
        · exact (h hq').elim
        · exact mem_singleton_iff.mp hs
  · intro hz
    apply eq_empty_iff_forall_notMem.mpr
    rintro ⟨r,a,b⟩ ⟨hp,hm⟩
    obtain ⟨hlt,hlim,_,_⟩ := all_zero_held_faces hn hz hp.1 hp.2.1 hp.2.2
    have hb : 0 ≤ L (r,a,b) := le_of_tendsto hlim <|
      Filter.Eventually.mono self_mem_nhdsWithin fun t ht ↦
        hm (show (t,a,b) ∈ D from ⟨ht,hp.2.1,hp.2.2⟩)
    exact hlt.not_ge hb

end UnivariateML.J4BNBinom
end
