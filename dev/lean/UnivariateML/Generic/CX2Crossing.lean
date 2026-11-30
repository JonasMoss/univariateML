module

public import Mathlib.Topology.Order.Compact
public import Mathlib.Topology.Order.IntermediateValue
public import Mathlib.Analysis.SpecialFunctions.Pow.Real

set_option linter.style.header false

/-! # Least crossings of compactly profiled heights -/

@[expose] public section

open Set

namespace UnivariateML.CX2Crossing

/-- Opposite endpoint comparisons put the first equality of two continuous
heights in the interior of the bracket. -/
theorem least_height_equality {f g : ℝ → ℝ} {a b : ℝ} (hab : a < b)
    (hf : Continuous f) (hg : Continuous g) (ha : g a < f a) (hb : f b < g b) :
    let E := {t ∈ Icc a b | f t = g t}
    IsLeast E (sInf E) ∧ sInf E ∈ Ioo a b := by
  intro E
  have hclosed : IsClosed E := isClosed_Icc.inter (isClosed_eq hf hg)
  have hne : E.Nonempty := by
    obtain ⟨t, ht, he⟩ := intermediate_value_Icc' hab.le
      (hf.sub hg).continuousOn (show (0 : ℝ) ∈ Icc (f b - g b) (f a - g a) from
        ⟨sub_nonpos.mpr hb.le, sub_nonneg.mpr ha.le⟩)
    exact ⟨t, ht, sub_eq_zero.mp he⟩
  have hlo : BddBelow E := ⟨a, fun _ ht ↦ ht.1.1⟩
  have hm := hclosed.isLeast_csInf hne hlo
  refine ⟨hm, lt_of_le_of_ne hm.1.1.1 ?_, lt_of_le_of_ne hm.1.1.2 ?_⟩
  · intro h
    apply ha.ne
    rw [h]
    exact hm.1.2.symm
  · intro h
    apply hb.ne
    rw [← h]
    exact hm.1.2

/-- At the first crossing, both branch maxima are global under an exterior
height bound. A strict inequality at the overlap separates the winners. -/
theorem least_profile_crossing {X : Type*} [TopologicalSpace X]
    (F : ℝ → X → ℝ) {a b : ℝ} (hab : a < b) {L R D : Set X}
    (hL : IsCompact L) (hR : IsCompact R) (nL : L.Nonempty) (nR : R.Nonempty)
    (hLD : L ⊆ D) (hRD : R ⊆ D)
    (hC : Continuous (fun p : ℝ × X ↦ F p.1 p.2))
    (hsep : ∀ t ∈ Icc a b, ∀ x ∈ L ∩ R,
      F t x < max (sSup (F t '' L)) (sSup (F t '' R)))
    (hout : ∀ t ∈ Icc a b, ∀ x ∈ D \ (L ∪ R),
      F t x ≤ max (sSup (F t '' L)) (sSup (F t '' R)))
    (ha : sSup (F a '' R) < sSup (F a '' L))
    (hb : sSup (F b '' L) < sSup (F b '' R)) :
    let E := {t ∈ Icc a b | sSup (F t '' L) = sSup (F t '' R)}
    let t := sInf E
    IsLeast E t ∧ t ∈ Ioo a b ∧
      ∃ u ∈ L \ R, ∃ v ∈ R \ L,
        u ∈ D ∧ v ∈ D ∧ IsMaxOn (F t) D u ∧ IsMaxOn (F t) D v := by
  intro E t
  obtain ⟨hleast, hint⟩ :=
    least_height_equality hab (hL.continuous_sSup hC) (hR.continuous_sSup hC) ha hb
  have ht : t ∈ Icc a b := hleast.1.1
  have he : sSup (F t '' L) = sSup (F t '' R) := hleast.1.2
  have heMax : max (sSup (F t '' L)) (sSup (F t '' R)) = sSup (F t '' L) := by
    rw [← he, max_self]
  have hc : Continuous (F t) := hC.comp (continuous_const.prodMk continuous_id)
  obtain ⟨u, hu, hum⟩ := hL.exists_isMaxOn nL hc.continuousOn
  obtain ⟨v, hv, hvm⟩ := hR.exists_isMaxOn nR hc.continuousOn
  have hlu : sSup (F t '' L) = F t u := (hum.isLUB hu).csSup_eq (nL.image _)
  have hrv : sSup (F t '' R) = F t v := (hvm.isLUB hv).csSup_eq (nR.image _)
  have huv : F t u = F t v := hlu.symm.trans (he.trans hrv)
  have hmax : IsMaxOn (F t) D u := by
    intro x hx
    by_cases hxL : x ∈ L
    · exact hum hxL
    by_cases hxR : x ∈ R
    · rw [huv]
      exact hvm hxR
    exact (hout t ht x ⟨hx, fun hxU ↦ hxU.elim hxL hxR⟩).trans_eq (heMax.trans hlu)
  refine ⟨hleast, hint, u, ⟨hu, ?_⟩, v, ⟨hv, ?_⟩, hLD hu, hRD hv, hmax, ?_⟩
  · intro huR
    exact (hsep t ht u ⟨hu, huR⟩).ne (heMax.trans hlu).symm
  · intro hvL
    exact (hsep t ht v ⟨hvL, hv⟩).ne (huv.symm.trans (heMax.trans hlu).symm)
  · intro x hx
    exact (hmax hx).trans_eq huv

end UnivariateML.CX2Crossing
