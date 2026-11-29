module

public import Mathlib.Topology.Order.Compact
public import Mathlib.Topology.Order.IntermediateValue
public import Mathlib.Topology.Instances.Real.Lemmas

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.BW1Crossing

/-- Opposite endpoint orders give a least equality in the interior of
the deformation interval. -/
theorem least_crossing {L R : ℝ → ℝ} {a b : ℝ} (hab : a ≤ b)
    (hL : ContinuousOn L (Icc a b)) (hR : ContinuousOn R (Icc a b))
    (ha : R a < L a) (hb : L b < R b) :
    ∃ t ∈ Ioo a b, L t = R t ∧
      ∀ v ∈ Icc a b, L v = R v → t ≤ v := by
  let G := fun t ↦ R t - L t
  have hG : ContinuousOn G (Icc a b) := hR.sub hL
  obtain ⟨v, hv, he⟩ := intermediate_value_Icc hab hG
    (show 0 ∈ Icc (G a) (G b) from ⟨sub_nonpos.mpr ha.le, sub_nonneg.mpr hb.le⟩)
  obtain ⟨t, ht, hm⟩ := (isCompact_Icc.of_isClosed_subset
    (hG.preimage_isClosed_of_isClosed isClosed_Icc isClosed_singleton)
    inter_subset_left).exists_isLeast ⟨v, hv, he⟩
  have ht' : t ∈ Icc a b := ht.1
  have he' : L t = R t := (sub_eq_zero.mp ht.2).symm
  refine ⟨t, ⟨lt_of_le_of_ne ht'.1 ?_, lt_of_le_of_ne ht'.2 ?_⟩, he', ?_⟩
  · rintro rfl
    exact ha.ne he'.symm
  · rintro rfl
    exact hb.ne he'
  · intro u hu heq
    exact hm ⟨hu, sub_eq_zero.mpr heq.symm⟩

/-- If the regional heights are attained, their least crossing gives
two equal global winners when all other parameters lose to the left
height. A strict common bound excludes both the separator and competitors
such as limiting models. -/
theorem global_winners {P : Type*} {S A B : Set P}
    {f : ℝ → P → ℝ} {L R F : ℝ → ℝ} {a b : ℝ} (hab : a ≤ b)
    (hL : ContinuousOn L (Icc a b)) (hR : ContinuousOn R (Icc a b))
    (ha : R a < L a) (hb : L b < R b)
    (hl : ∀ t ∈ Icc a b, ∃ p ∈ A, f t p = L t ∧ IsMaxOn (f t) A p)
    (hr : ∀ t ∈ Icc a b, ∃ q ∈ B, f t q = R t ∧ IsMaxOn (f t) B q)
    (hsep : ∀ t ∈ Icc a b, ∀ p ∈ A ∩ B, f t p < L t)
    (hext : ∀ t ∈ Icc a b, ∀ p ∈ S \ (A ∪ B), f t p < L t)
    (hface : ∀ t ∈ Icc a b, F t < L t) :
    ∃ t ∈ Ioo a b, L t = R t ∧
      (∀ v ∈ Icc a b, L v = R v → t ≤ v) ∧
      ∃ p ∈ A \ B, ∃ q ∈ B \ A,
        IsMaxOn (f t) S p ∧ IsMaxOn (f t) S q ∧
        F t < f t p ∧ f t p = f t q := by
  obtain ⟨t, ht, he, hmin⟩ := least_crossing hab hL hR ha hb
  have ht' := Ioo_subset_Icc_self ht
  obtain ⟨p, hp, hpv, hpmax⟩ := hl t ht'
  obtain ⟨q, hq, hqv, hqmax⟩ := hr t ht'
  have hpq := hpv.trans (he.trans hqv.symm)
  refine ⟨t, ht, he, hmin, p, ⟨hp, ?_⟩, q, ⟨hq, ?_⟩, ?_, ?_,
    (hface t ht').trans_eq hpv.symm, hpq⟩
  · intro h
    exact (hsep t ht' p ⟨hp, h⟩).ne hpv
  · intro h
    exact (hsep t ht' q ⟨h, hq⟩).ne (hqv.trans he.symm)
  · intro r hrs
    by_cases hra : r ∈ A
    · exact hpmax hra
    by_cases hrb : r ∈ B
    · exact (hqmax hrb).trans_eq hpq.symm
    exact ((hext t ht' r ⟨hrs, fun h ↦ h.elim hra hrb⟩).trans_eq hpv.symm).le
  · intro r hrs
    by_cases hrb : r ∈ B
    · exact hqmax hrb
    by_cases hra : r ∈ A
    · exact (hpmax hra).trans_eq hpq
    exact ((hext t ht' r ⟨hrs, fun h ↦ h.elim hra hrb⟩).trans_eq
      (hpv.symm.trans hpq)).le

end UnivariateML.BW1Crossing

end
