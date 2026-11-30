module

public import Mathlib.Topology.Order.Compact
public import Mathlib.Topology.Order.Monotone
public import Mathlib.Topology.Instances.Real.Lemmas

/-! Compactness argument for the first strict improvement over a moving baseline. -/

@[expose] public section

namespace UnivariateML.CX1Crossing

open Set

/-- Suppose every strict improvement can be represented in a compact set of
weak improvements by separated competitors. If the compact set has no point
at the left endpoint and strict improvements persist to the left, then the
infimum of the strict-improvement set is interior. At that infimum there is a
separated weak improvement, but there is no strict improvement. -/
theorem first_improvement {X : Type*} [TopologicalSpace X]
    {a b : ℝ} {W : Set ℝ} {K : Set (ℝ × X)}
    (hK : IsCompact K) (hW : W ⊆ Prod.fst '' K)
    (hKI : Prod.fst '' K ⊆ Icc a b) (ha : a ∉ Prod.fst '' K) (hb : b ∈ W)
    (hleft : ∀ t ∈ W, a < t → ∃ u ∈ W, u < t) :
    sInf W ∈ Ioo a b ∧ sInf W ∉ W ∧ ∃ x, (sInf W, x) ∈ K := by
  have hP : closure W ⊆ Prod.fst '' K :=
    closure_minimal hW (hK.image continuous_fst).isClosed
  have hB : BddBelow W := ⟨a, fun _ hw ↦ (hKI (hW hw)).1⟩
  have hInf := hP (csInf_mem_closure ⟨b, hb⟩ hB)
  have hI := hKI hInf
  have hA : a < sInf W := lt_of_le_of_ne hI.1 (fun h ↦ ha (h.symm ▸ hInf))
  obtain ⟨u, hu, hub⟩ := hleft b hb (hA.trans_le hI.2)
  refine ⟨⟨hA, (csInf_le hB hu).trans_lt hub⟩, ?_, ?_⟩
  · intro ht
    obtain ⟨v, hv, hvt⟩ := hleft (sInf W) ht hA
    exact hvt.not_ge (csInf_le hB hv)
  · obtain ⟨⟨t, x⟩, hx, htx⟩ := hInf
    exact ⟨x, htx ▸ hx⟩

/-- The analogous last strict-improvement transition. -/
theorem last_improvement {X : Type*} [TopologicalSpace X]
    {a b : ℝ} {W : Set ℝ} {K : Set (ℝ × X)}
    (hK : IsCompact K) (hW : W ⊆ Prod.fst '' K)
    (hKI : Prod.fst '' K ⊆ Icc a b) (ha : a ∈ W) (hb : b ∉ Prod.fst '' K)
    (hright : ∀ t ∈ W, t < b → ∃ u ∈ W, t < u) :
    sSup W ∈ Ioo a b ∧ sSup W ∉ W ∧ ∃ x, (sSup W, x) ∈ K := by
  have hP : closure W ⊆ Prod.fst '' K :=
    closure_minimal hW (hK.image continuous_fst).isClosed
  have hB : BddAbove W := ⟨b, fun _ hw ↦ (hKI (hW hw)).2⟩
  have hSup := hP (csSup_mem_closure ⟨a, ha⟩ hB)
  have hI := hKI hSup
  have hB' : sSup W < b := lt_of_le_of_ne hI.2 (fun h ↦ hb (h ▸ hSup))
  obtain ⟨u, hu, hau⟩ := hright a ha (hI.1.trans_lt hB')
  refine ⟨⟨hau.trans_le (le_csSup hB hu), hB'⟩, ?_, ?_⟩
  · intro ht
    obtain ⟨v, hv, hvt⟩ := hright (sSup W) ht hB'
    exact hvt.not_ge (le_csSup hB hv)
  · obtain ⟨⟨t, x⟩, hx, htx⟩ := hSup
    exact ⟨x, htx ▸ hx⟩

end UnivariateML.CX1Crossing

end
