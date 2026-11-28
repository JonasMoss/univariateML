module

public import UnivariateML.Generic.SG4Envelope
public import Mathlib.Topology.Semicontinuity.Basic

set_option linter.style.header false

/-! # Exact critical-height comparison on a compact region -/

@[expose] public section

open Set

namespace UnivariateML.TL3CriticalBox

/-- A compact comparison region excludes the full complement strictly
below a reachable critical height. Equality at the compact maximum
counts as attainment and identifies every maximizer. -/
theorem critical_box {X : Type*} [TopologicalSpace X]
    {D K : Set X} {f : X → ℝ} {B : ℝ}
    (hK : IsCompact K) (hne : K.Nonempty) (hsub : K ⊆ D)
    (hc : UpperSemicontinuousOn f K) (hout : ∀ x ∈ D \ K, f x < B)
    (hreach : ∀ M, (∀ x ∈ D, f x ≤ M) → B ≤ M) :
    ∃ v ∈ K, IsMaxOn f K v ∧
      ((∃ x ∈ D, IsMaxOn f D x) ↔ B ≤ f v) ∧
      (B ≤ f v → {x ∈ D | IsMaxOn f D x} = {x ∈ K | f x = f v}) ∧
      (f v < B → IsLUB (f '' D) B) := by
  obtain ⟨v,hv,hm⟩ := UpperSemicontinuousOn.exists_isMaxOn hne hK hc
  have hglobal (h : B ≤ f v) : IsMaxOn f D v := by
    intro x hx
    by_cases hk : x ∈ K
    · exact hm hk
    · exact (hout x ⟨hx,hk⟩).le.trans h
  refine ⟨v,hv,hm,⟨?_,fun h ↦ ⟨v,hsub hv,hglobal h⟩⟩,?_,?_⟩
  · rintro ⟨x,hx,hmax⟩
    have hb := hreach (f x) (fun z hz ↦ hmax hz)
    by_cases hk : x ∈ K
    · exact hb.trans (hm hk)
    · exact ((hout x ⟨hx,hk⟩).not_ge hb).elim
  · intro hb
    ext x
    constructor
    · rintro ⟨hx,hmax⟩
      have he := le_antisymm (hglobal hb hx) (hmax (hsub hv))
      have hk : x ∈ K := by
        by_contra hn
        exact (hout x ⟨hx,hn⟩).not_ge (he.symm ▸ hb)
      exact ⟨hk,he⟩
    · rintro ⟨hx,he⟩
      exact ⟨hsub hx,fun z hz ↦ he.symm ▸ hglobal hb hz⟩
  · intro hb
    refine ⟨?_,?_⟩
    · rintro _ ⟨x,hx,rfl⟩
      by_cases hk : x ∈ K
      · exact (hm hk).trans hb.le
      · exact (hout x ⟨hx,hk⟩).le
    · intro M hM
      exact hreach M (fun x hx ↦ hM (mem_image_of_mem f hx))

end UnivariateML.TL3CriticalBox
end
