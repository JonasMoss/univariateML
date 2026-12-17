module

public import Asymptotics.Basic.Model
import Mathlib.Tactic

set_option linter.style.header false

/-! # A measurable approximate selector without compactness

Optimize over a dense sequence in a nonempty separable parameter set.
The first index within the requested tolerance of every other index is
measurable. Continuity extends its guarantee to the whole parameter set.

## Deviations

The approximation is additive with strictly positive tolerance. On
samples where the criterion is unbounded above, the rule still returns
an admissible parameter but gives no optimization guarantee.
-/

public section
open Set MeasureTheory TopologicalSpace

namespace Asymptotics.ApproxSelector

theorem exists_rule {X Θ : Type*} [MeasurableSpace X] [MeasurableSpace Θ]
    [TopologicalSpace Θ] {D : Set Θ} [SeparableSpace D] (hd : D.Nonempty)
    (F : X → Θ → ℝ) (hm : ∀ p ∈ D, Measurable fun x ↦ F x p)
    (hc : ∀ x, ContinuousOn (F x) D) {ε : ℝ} (he : 0 < ε) :
    ∃ g : X → Θ, Measurable g ∧ ∀ x, g x ∈ D ∧
      (BddAbove (F x '' D) → ∀ p ∈ D, F x p ≤ F x (g x) + ε) := by
  classical
  let _ : Nonempty D := hd.to_subtype
  let a := denseSeq D
  let good (x : X) (k : ℕ) := ∀ j, F x (a j) ≤ F x (a k) + ε
  have hgood (k) : MeasurableSet {x | good x k} := by
    unfold good
    rw [ofPred_forall]
    exact MeasurableSet.iInter fun j ↦
      measurableSet_le (hm _ (a j).2) ((hm _ (a k).2).add_const _)
  have hex (x) : ∃ k, good x k ∨ ¬ ∃ j, good x j := by
    by_cases h : ∃ j, good x j
    · exact ⟨_, Or.inl h.choose_spec⟩
    · exact ⟨0, Or.inr h⟩
  let k (x) := Nat.find (hex x)
  have hk : Measurable k := by
    apply measurable_find hex
    intro i
    change MeasurableSet ({x | good x i} ∪ {x | ∃ j, good x j}ᶜ)
    rw [ofPred_exists]
    exact (hgood i).union (MeasurableSet.iUnion hgood).compl
  refine ⟨fun x ↦ (a (k x)).val, (measurable_of_countable (fun i ↦ (a i).val)).comp hk,
    fun x ↦ ⟨(a _).2, ?_⟩⟩
  intro hb p hp
  let S := range fun j ↦ F x (a j)
  have hs : BddAbove S := hb.mono (by rintro _ ⟨j, rfl⟩; exact ⟨_, (a j).2, rfl⟩)
  obtain ⟨_, ⟨j, rfl⟩, hj⟩ := exists_lt_of_lt_csSup (s := S) (range_nonempty _)
    (sub_lt_self _ he)
  have hg : good x j := fun i ↦ (le_csSup hs (mem_range_self i)).trans
    (sub_lt_iff_lt_add.mp hj).le
  have hw : good x (k x) := (Nat.find_spec (hex x)).resolve_right (not_not.mpr ⟨j, hg⟩)
  exact (denseRange_denseSeq D).induction_on (p := fun q ↦ F x q.val ≤ F x (a (k x)) + ε)
    ⟨p, hp⟩ (isClosed_le (hc x).domRestrict continuous_const) hw

end Asymptotics.ApproxSelector
