module

public import Asymptotics.Basic.ExtendedArgmax

set_option linter.style.header false

/-! # Measurable comparison with a distinguished hard fit

An upper semicontinuous extension on the positive-width trials gives
a measurable selector on that branch whenever its maximum is attained.
When no positive-width trial can improve on hard support, the selector
returns the hard fit even if the smooth supremum is unattained.

## Deviations

Correctness requires attainment on the union and agreement with the
extension on the smooth trials. The rule gives priority to the hard
fit in a tie. On inputs where the assumptions fail it is only a
measurable member of the trial set.
-/

public section
open Set MeasureTheory

namespace Asymptotics.SmoothingWinner

variable {D A : Type*} [TopologicalSpace D] [MeasurableSpace D] [OpensMeasurableSpace D]
  [TopologicalSpace A] [PolishSpace A] [MeasurableSpace A] [BorelSpace A]

theorem selector {S : Set A} (h : A) (hs : IsSigmaCompact S) (hne : S.Nonempty)
    {F : D → A → ℝ} (hf : Measurable (Function.uncurry F))
    {G : D → A → EReal} (hg : UpperSemicontinuousOn (Function.uncurry G) (univ ×ˢ S)) :
    ∃ a : D → A, Measurable a ∧ ∀ x, a x ∈ insert h S ∧
      ((∀ p ∈ S, G x p = F x p) → (∃ q ∈ insert h S, IsMaxOn (F x) (insert h S) q) →
        IsMaxOn (F x) (insert h S) (a x) ∧ (a x = h ↔ IsMaxOn (F x) (insert h S) h)) := by
  obtain ⟨b, hb, hopt⟩ := exists_measurable_argmax_when_attained hs hne (F := G)
    (fun _ hk _ _ ↦ hg.mono (prod_mono Subset.rfl hk))
  let a (x : D) := if F x h < F x (b x) then b x else h
  have hmm (f : D → A) (hm : Measurable f) : Measurable (fun x ↦ F x (f x)) :=
    hf.comp (measurable_id.prodMk hm)
  refine ⟨a, Measurable.ite (measurableSet_lt (hmm _ measurable_const) (hmm _ hb))
    hb measurable_const, ?_⟩
  intro x
  obtain ⟨hx, hx'⟩ := hopt x
  refine ⟨by unfold a; split <;> simp [hx], ?_⟩
  rintro he ⟨q,hq,hm⟩
  by_cases hh : IsMaxOn (F x) (insert h S) h
  · have heq : a x = h := ite_eq_right (not_lt.mpr (hh (Or.inr hx)))
    rw [heq]
    exact ⟨hh, iff_of_true rfl hh⟩
  have hqs : q ∈ S := hq.resolve_left fun heq ↦ hh (heq ▸ hm)
  have hlt : F x h < F x q := lt_of_not_ge fun hle ↦ hh fun _ hy ↦ (hm hy).trans hle
  have hq' : IsMaxOn (G x) S q := by
    intro y hy
    change G x y ≤ G x q
    rw [he _ hy, he _ hqs]
    exact EReal.coe_le_coe (hm (Or.inr hy))
  have hle : G x q ≤ G x (b x) := hx' ⟨q, hqs, hq'⟩ hqs
  rw [he _ hqs, he _ hx, EReal.coe_le_coe_iff] at hle
  have ha : a x = b x := ite_eq_left (hlt.trans_le hle)
  have hma : IsMaxOn (F x) (insert h S) (a x) := by
    rw [ha]
    exact fun _ hy ↦ (hm hy).trans hle
  exact ⟨hma, iff_of_false (fun heq ↦ hh (heq ▸ hma)) hh⟩

end Asymptotics.SmoothingWinner
