module

public import Mathlib.Topology.Order.Compact
public import Mathlib.Topology.Instances.Real.Lemmas
public import Mathlib.Topology.Order.IntermediateValue

@[expose] public section

namespace UnivariateML.W1Crossing

open Set

private theorem continuousOn_height {X : Type*} [TopologicalSpace X]
    (F : ℝ → X → ℝ) {I K : Set _}
    (hK : IsCompact K) (hF : ContinuousOn (fun p : ℝ × X ↦ F p.1 p.2) (I ×ˢ K)) :
    ContinuousOn (fun t ↦ sSup (F t '' K)) I := by
  rw [continuousOn_iff_continuous_domRestrict]
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  have hC : Continuous (fun p : I × K ↦ F p.1 p.2) :=
    hF.comp_continuous
      ((continuous_subtype_val.comp continuous_fst).prodMk
        (continuous_subtype_val.comp continuous_snd))
      (fun p ↦ ⟨p.1.property, p.2.property⟩)
  convert (isCompact_univ (X := K)).continuous_sSup (f := fun (t : I) (x : K) ↦ F t x) hC using 1
  ext t
  apply congrArg sSup
  ext r
  constructor
  · rintro ⟨x, hx, rfl⟩
    exact ⟨⟨x, hx⟩, mem_univ _, rfl⟩
  · rintro ⟨x, _, rfl⟩
    exact ⟨x, x.property, rfl⟩

/-- Opposite height comparisons and strict exterior domination give separated
global maximizers at the first tie. The final equality characterizes all
winners by the maximizing sets on the two windows. -/
theorem first_crossing {X : Type*} [TopologicalSpace X] (F : ℝ → X → ℝ)
    {a b : ℝ} (hab : a < b) {L R D : Set X}
    (hL : IsCompact L) (hR : IsCompact R) (nL : L.Nonempty) (nR : R.Nonempty)
    (hLD : L ⊆ D) (hRD : R ⊆ D)
    (hCL : ContinuousOn (fun p : ℝ × X ↦ F p.1 p.2) (Icc a b ×ˢ L))
    (hCR : ContinuousOn (fun p : ℝ × X ↦ F p.1 p.2) (Icc a b ×ˢ R))
    (ha : sSup (F a '' R) < sSup (F a '' L))
    (hb : sSup (F b '' L) < sSup (F b '' R))
    (hloss : ∀ t ∈ Icc a b, ∀ x ∈ (D \ (L ∪ R)) ∪ (L ∩ R),
      F t x < max (sSup (F t '' L)) (sSup (F t '' R))) :
    ∃ t ∈ Ioo a b,
      IsLeast {s ∈ Icc a b | sSup (F s '' L) = sSup (F s '' R)} t ∧
      (∃ u ∈ L \ R, ∃ v ∈ R \ L, IsMaxOn (F t) D u ∧ IsMaxOn (F t) D v) ∧
      {x ∈ D | IsMaxOn (F t) D x} =
        {x ∈ L | IsMaxOn (F t) L x} ∪ {x ∈ R | IsMaxOn (F t) R x} := by
  let G := fun t ↦ sSup (F t '' L) - sSup (F t '' R)
  have hG : ContinuousOn G (Icc a b) :=
    (continuousOn_height F hL hCL).sub (continuousOn_height F hR hCR)
  have hGa : 0 < G a := sub_pos.mpr ha
  have hGb : G b < 0 := sub_neg.mpr hb
  obtain ⟨s, hs, hz⟩ := intermediate_value_Icc' hab.le hG ⟨hGb.le, hGa.le⟩
  have hclosed : IsClosed ({0} : Set ℝ) := isClosed_singleton
  obtain ⟨t, ht, hleast⟩ := (isCompact_Icc.of_isClosed_subset (hG.preimage_isClosed_of_isClosed isClosed_Icc hclosed) inter_subset_left).exists_isLeast
    ⟨s, hs, hz⟩
  have heq : sSup (F t '' L) = sSup (F t '' R) := sub_eq_zero.mp ht.2
  have hti : t ∈ Ioo a b := ⟨lt_of_le_of_ne ht.1.1 (by rintro rfl; exact hGa.ne' ht.2),
    lt_of_le_of_ne ht.1.2 (by rintro rfl; exact hGb.ne ht.2)⟩
  have hLc : ContinuousOn (F t) L :=
    hCL.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ hx ↦ ⟨ht.1, hx⟩)
  have hRc : ContinuousOn (F t) R :=
    hCR.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ hx ↦ ⟨ht.1, hx⟩)
  obtain ⟨u, hu, hum⟩ := hL.exists_isMaxOn nL hLc
  obtain ⟨v, hv, hvm⟩ := hR.exists_isMaxOn nR hRc
  have huval : sSup (F t '' L) = F t u := (hum.isLUB hu).csSup_eq (nL.image _)
  have hvval : sSup (F t '' R) = F t v := (hvm.isLUB hv).csSup_eq (nR.image _)
  have huv : F t u = F t v := huval.symm.trans (heq.trans hvval)
  have hlt : ∀ x ∈ (D \ (L ∪ R)) ∪ (L ∩ R), F t x < F t u := by
    intro x hx
    simpa only [← heq, max_self, huval] using hloss t ht.1 x hx
  have hglobal : IsMaxOn (F t) D u := by
    intro x hx
    by_cases h : x ∈ L ∪ R
    · rcases h with h | h
      · exact hum h
      · exact (hvm h).trans_eq huv.symm
    · exact (hlt x (Or.inl ⟨hx, h⟩)).le
  have hvglobal : IsMaxOn (F t) D v := fun _ hx ↦ (hglobal hx).trans_eq huv
  refine ⟨t, hti, ⟨⟨ht.1, heq⟩, fun _ hx ↦ hleast ⟨hx.1, sub_eq_zero.mpr hx.2⟩⟩,
    ⟨u, ⟨hu, fun h ↦ (hlt u (Or.inr ⟨hu, h⟩)).false⟩,
      v, ⟨hv, fun h ↦ (hlt v (Or.inr ⟨h, hv⟩)).not_ge huv.le⟩, hglobal, hvglobal⟩, ?_⟩
  ext x
  constructor
  · rintro ⟨hx, hxm⟩
    by_cases h : x ∈ L ∪ R
    · rcases h with h | h
      · exact Or.inl ⟨h, fun _ hy ↦ hxm (hLD hy)⟩
      · exact Or.inr ⟨h, fun _ hy ↦ hxm (hRD hy)⟩
    · exact ((hlt x (Or.inl ⟨hx, h⟩)).not_ge (hxm (hLD hu))).elim
  · rintro (⟨hx, hxm⟩ | ⟨hx, hxm⟩)
    · exact ⟨hLD hx, fun _ hy ↦ (hglobal hy).trans (hxm hu)⟩
    · exact ⟨hRD hx, fun _ hy ↦ (hvglobal hy).trans (hxm hv)⟩

/-- The first point approached by strict improvements over a continuous
baseline is an interior equality, provided the endpoint differences have
strict opposite signs. Earlier equalities may exist. -/
theorem first_strict_improvement {g : ℝ → ℝ} {a b : ℝ} (hab : a < b)
    (hg : ContinuousOn g (Icc a b)) (ha : g a < 0) (hb : 0 < g b) :
    ∃ t ∈ Ioo a b, IsLeast (closure {s ∈ Icc a b | 0 < g s}) t ∧ g t = 0 := by
  let S := {s ∈ Icc a b | 0 < g s}
  have hS : S.Nonempty := ⟨b, ⟨⟨hab.le, le_rfl⟩, hb⟩⟩
  have hsubset : closure S ⊆ Icc a b ∩ g ⁻¹' Ici 0 :=
    closure_minimal (fun _ hs ↦ ⟨hs.1, hs.2.le⟩)
      (hg.preimage_isClosed_of_isClosed isClosed_Icc isClosed_Ici)
  have hcompact : IsCompact (closure S) :=
    isCompact_Icc.of_isClosed_subset isClosed_closure (hsubset.trans inter_subset_left)
  obtain ⟨t, ht⟩ := hcompact.exists_isLeast (hS.mono subset_closure)
  have htI := (hsubset ht.1).1
  have hgt : 0 ≤ g t := (hsubset ht.1).2
  have hta : a < t := lt_of_le_of_ne htI.1 (by rintro rfl; exact ha.not_ge hgt)
  have below (u : ℝ) (hu : u ∈ Icc a b) (hgu : 0 < g u) :
      ∃ v ∈ S, v < u := by
    have hrestrict : ContinuousOn g (Icc a u) :=
      hg.mono (fun _ hv ↦ ⟨hv.1, hv.2.trans hu.2⟩)
    obtain ⟨v, hv, hgv⟩ := intermediate_value_Icc hu.1 hrestrict
      (show g u / 2 ∈ Icc (g a) (g u) from ⟨by linarith, by linarith⟩)
    refine ⟨v, ⟨⟨hv.1, hv.2.trans hu.2⟩, by linarith⟩, lt_of_le_of_ne hv.2 ?_⟩
    rintro rfl
    linarith
  obtain ⟨v, hv, hvb⟩ := below b ⟨hab.le, le_rfl⟩ hb
  refine ⟨t, ⟨hta, (ht.2 (subset_closure hv)).trans_lt hvb⟩, ht, le_antisymm ?_ hgt⟩
  by_contra! hn
  obtain ⟨w, hw, hwt⟩ := below t htI hn
  exact hwt.not_ge (ht.2 (subset_closure hw))

end UnivariateML.W1Crossing

end
