module

public import Asymptotics.Basic.SigmaCompactSelection

set_option linter.style.header false

/-!
# Measurable choice with a moving open domain

For a jointly continuous criterion on an open data-parameter domain,
a strict improvement remains feasible and better on a neighborhood.
Hence the maximum relation is closed relative to that open domain.

## Deviations

The spaces are locally compact Polish spaces. Outside the event of
attainment the measurable choice can be arbitrary.
-/

public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.Edge.PairScore

theorem select_when_attained {X A : Type*}
    [MetricSpace X] [PolishSpace X] [LocallyCompactSpace X]
    [MeasurableSpace X] [BorelSpace X]
    [MetricSpace A] [PolishSpace A] [LocallyCompactSpace A]
    [MeasurableSpace A] [BorelSpace A] [Nonempty A]
    {D : Set (X × A)} (ho : IsOpen D)
    {F : X × A → ℝ} (hc : ∀ z ∈ D, ContinuousAt F z) :
    ∃ f : X → A, Measurable f ∧ ∀ x a, (x,a) ∈ D →
      (∀ t, (x,t) ∈ D → t ≠ a → F (x,t) < F (x,a)) → f x = a := by
  let _ := ho.isLocallyClosed.locallyCompactSpace
  let S : Set D := {z | ∀ t, (z.val.1,t) ∈ D → F (z.val.1,t) ≤ F z.val}
  have hs : IsClosed S := by
    rw [← isOpen_compl_iff, isOpen_iff_mem_nhds]
    intro z hz
    change ¬ ∀ t, (z.val.1,t) ∈ D → F (z.val.1,t) ≤ F z.val at hz
    push Not at hz
    obtain ⟨t,ht,hlt⟩ := hz
    have hc' : Continuous (fun y : D ↦ (y.val.1,t)) :=
      continuous_subtype_val.fst.prodMk continuous_const
    have h₁ := (hc z.val z.property).comp (continuous_subtype_val.continuousAt (x:=z))
    have h₂ := (hc _ ht).comp (f := fun y : D ↦ (y.val.1,t)) (hc'.continuousAt (x:=z))
    filter_upwards [hc'.continuousAt.eventually (ho.mem_nhds ht),
      h₁.eventually_lt h₂ hlt] with y hy hy' h
    exact hy'.not_ge (h t hy)
  have hσ := (isSigmaCompact_univ.of_isClosed_subset hs (subset_univ _)).image
    continuous_subtype_val
  obtain ⟨f,hf,hspec⟩ := SigmaCompactSelection.selector hσ
  refine ⟨f,hf,?_⟩
  intro x a ha h
  have hw : (x,a) ∈ Subtype.val '' S := by
    refine ⟨⟨(x,a),ha⟩,?_,rfl⟩
    intro t ht
    by_cases ht' : t = a
    · subst t; exact le_rfl
    · exact (h t ht ht').le
  obtain ⟨z,hz,he⟩ := hspec x ⟨a,hw⟩
  by_contra hne
  have hb := hz a (by rw [he]; exact ha)
  rw [he] at hb
  exact (h _ (he ▸ z.property) hne).not_ge hb

end Asymptotics.Edge.PairScore
end
