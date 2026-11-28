module

public import UnivariateML.Generic.Compactification
public import UnivariateML.Generic.Escape
public import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Attainment by compact superlevels and sequential boundary envelopes -/

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.SS3Sequence

variable {X : Type*} [TopologicalSpace X]

/-- A subsequence either converges at a feasible point or has an eventual
upper bound arbitrarily close to a named boundary height. -/
def Exhausts (D : Set X) (f : X → ℝ) (face : ℝ → Prop) : Prop :=
  ∀ p : ℕ → X, (∀ j, p j ∈ D) → ∃ φ : ℕ → ℕ, StrictMono φ ∧
    ((∃ z ∈ D, Tendsto (p ∘ φ) atTop (𝓝 z)) ∨
      ∃ B, face B ∧ ∀ A > B, ∀ᶠ j in atTop, f (p (φ j)) < A)

/-- Finite face heights and continuity of the objective exclude divergence. -/
theorem bddAbove {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) : BddAbove (f '' D) := by
  by_contra h
  have hn (j : ℕ) : ∃ p ∈ D, (j : ℝ) < f p := by
    obtain ⟨_,⟨p,hp,rfl⟩,hlt⟩ := not_bddAbove_iff.mp h j
    exact ⟨p,hp,hlt⟩
  choose p hp hval using hn
  obtain ⟨φ,hφ,⟨z,hz,ht⟩ | ⟨B,_,ht⟩⟩ := hex p hp
  · have hnat := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hφ.tendsto_atTop
    have ht' := tendsto_nhdsWithin_iff.mpr ⟨ht, Eventually.of_forall fun j ↦ hp (φ j)⟩
    have hlim := (hc z hz).tendsto.comp ht'
    have he := hlim.eventually (gt_mem_nhds (lt_add_one (f z)))
    obtain ⟨j,hj,hj'⟩ := (he.and (hnat.eventually_ge_atTop (f z+1))).exists
    exact hj.not_ge (hj'.trans (hval (φ j)).le)
  · have hnat := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hφ.tendsto_atTop
    obtain ⟨j,hj,hj'⟩ := ((ht (B+1) (lt_add_one B)).and (hnat.eventually_ge_atTop (B+1))).exists
    exact hj.not_ge (hj'.trans (hval (φ j)).le)

variable [TopologicalSpace.PseudoMetrizableSpace X]

/-- Above all face heights a closed superlevel is compact in the
uncompactified chart. -/
theorem superlevel_compact {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) {a : ℝ}
    (ha : ∀ b, face b → b < a) : IsCompact {x ∈ D | a ≤ f x} := by
  apply IsSeqCompact.isCompact
  intro p hp
  obtain ⟨φ,hφ,⟨z,hz,ht⟩ | ⟨B,hB,ht⟩⟩ := hex p (fun j ↦ (hp j).1)
  · have ht' := tendsto_nhdsWithin_iff.mpr ⟨ht, Eventually.of_forall fun j ↦ (hp (φ j)).1⟩
    have hlim := (hc z hz).tendsto.comp ht'
    exact ⟨z,⟨hz,ge_of_tendsto hlim (.of_forall fun j ↦ (hp (φ j)).2)⟩,φ,hφ,ht⟩
  · obtain ⟨j,hj⟩ := (ht a (ha B hB)).exists
    exact (hj.not_ge (hp (φ j)).2).elim

/-- A feasible point tying every face suffices. If a higher feasible
point exists, its superlevel is compact and gives a maximum. -/
theorem max_of_witness {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) {x : X} (hx : x ∈ D)
    (hw : ∀ b, face b → b ≤ f x) : ∃ z ∈ D, IsMaxOn f D z := by
  by_cases hm : IsMaxOn f D x
  · exact ⟨x,hx,hm⟩
  · rw [IsMaxOn, IsMaxFilter, eventually_principal] at hm
    push Not at hm
    obtain ⟨y,hy,hxy⟩ := hm
    let K := {z ∈ D | f y ≤ f z}
    have hK : IsCompact K := superlevel_compact hc hex (fun b hb ↦ (hw b hb).trans_lt hxy)
    obtain ⟨z,hz,hzm⟩ := hK.exists_isMaxOn ⟨y,hy,le_rfl⟩ (hc.mono fun _ h ↦ h.1)
    exact ⟨z,hz.1,fun t ht ↦ if h : f y ≤ f t then hzm ⟨ht,h⟩ else (le_of_not_ge h).trans hz.2⟩


/-- With reachable boundary heights, bounded nonattainment is exactly
strict loss of every feasible point to the boundary supremum. -/
theorem nonattainment_iff {D : Set X} {f : X → ℝ} {face : ℝ → Prop}
    (hc : ContinuousOn f D) (hex : Exhausts D f face) (hface : (Set.ofPred face).Nonempty)
    (hreach : ∀ b, face b → ∀ M, (∀ x ∈ D, f x ≤ M) → b ≤ M) :
    let B := sSup (Set.ofPred face)
    IsLUB (Set.ofPred face) B ∧
      ((¬ ∃ x ∈ D, IsMaxOn f D x) ↔ IsLUB (f '' D) B ∧ ∀ x ∈ D, f x < B) := by
  intro B
  obtain ⟨M,hM⟩ := bddAbove hc hex
  have hbounded : BddAbove (Set.ofPred face) :=
    ⟨M,fun _ hb ↦ hreach _ hb M fun x hx ↦ hM ⟨x,hx,rfl⟩⟩
  have hB : IsLUB (Set.ofPred face) B := isLUB_csSup hface hbounded
  refine ⟨hB,?_⟩
  constructor
  · intro hn
    have hlt (x : X) (hx : x ∈ D) : f x < B := by
      by_contra! h
      exact hn (max_of_witness hc hex hx (fun b hb ↦ (hB.1 hb).trans h))
    refine ⟨⟨?_,?_⟩,hlt⟩
    · rintro _ ⟨x,hx,rfl⟩
      exact (hlt x hx).le
    · intro a ha
      exact hB.2 (fun b hb ↦ hreach b hb a fun x hx ↦ ha ⟨x,hx,rfl⟩)
  · rintro ⟨hlub,hlt⟩ ⟨x,hx,hm⟩
    exact (hlt x hx).not_ge (hlub.2 (by rintro _ ⟨y,hy,rfl⟩; exact hm hy))

end UnivariateML.SS3Sequence
end
