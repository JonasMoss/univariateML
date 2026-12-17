module

public import Mathlib.MeasureTheory.Measure.Typeclasses.Probability
public import Mathlib.MeasureTheory.Measure.Real
import Mathlib.Topology.Instances.ENNReal.Lemmas

set_option linter.style.header false

/-! # Recovering attainment probabilities from opposite tie rules

Suppose two rules maximize the same criterion and prefer opposite
branches. If the probability of choosing the first branch has the
same limit for both rules, simultaneous attainment vanishes. The
individual existence probabilities follow even for events defined
by existential quantification over an uncountable parameter set.

## Deviations

The two selection events must be measurable. The agreements with
the two existence events need only hold outside sets of vanishing
outer measure. No uniqueness within a branch follows.
-/

public section
open Set Filter MeasureTheory Topology
open scoped ENNReal

namespace Asymptotics.SelectionPriority
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
variable {A B H F G : ℕ → Set Ω} {p : ℝ≥0∞}

theorem transfer (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (he : ∀ n, ∀ ω ∈ G n, ω ∈ H n ↔ ω ∈ A n)
    (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 p)) :
    Tendsto (fun n ↦ P (H n)) atTop (𝓝 p) := by
  have hu := ha.add hG
  have hl := ENNReal.Tendsto.sub ha hG (Or.inr (by simp))
  rw [add_zero] at hu
  rw [tsub_zero] at hl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le hl hu ?_ ?_
  · intro n
    apply tsub_le_iff_right.mpr
    refine (measure_mono ?_).trans (measure_union_le _ _)
    exact fun ω h ↦ or_iff_not_imp_left.mpr fun hh hg ↦ hh ((he n ω hg).mpr h)
  · intro n
    refine (measure_mono ?_).trans (measure_union_le _ _)
    exact fun ω h ↦ or_iff_not_imp_left.mpr fun hh hg ↦ hh ((he n ω hg).mp h)

theorem limits [IsProbabilityMeasure P]
    (hA : ∀ n, MeasurableSet (A n)) (hB : ∀ n, MeasurableSet (B n))
    (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 p))
    (hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 p))
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (he : ∀ n, ∀ ω ∈ G n, (ω ∈ H n ↔ ω ∈ A n) ∧
      (ω ∈ F n ↔ ω ∉ B n) ∧ (ω ∈ B n → ω ∈ A n)) :
    Tendsto (fun n ↦ P (H n)) atTop (𝓝 p) ∧
    Tendsto (fun n ↦ P (F n)) atTop (𝓝 (1 - p)) ∧
    Tendsto (fun n ↦ P (H n ∩ F n)) atTop (𝓝 0) := by
  refine ⟨transfer hG (fun n ω h ↦ (he n ω h).1) ha, ?_, ?_⟩
  · apply transfer (A := fun n ↦ (B n)ᶜ) hG (fun n ω h ↦ (he n ω h).2.1)
    simp_rw [prob_compl_eq_one_sub (hB _)]
    exact ENNReal.Tendsto.sub tendsto_const_nhds hb (Or.inl (by simp))
  have hi : Tendsto (fun n ↦ P (A n ∩ B n)) atTop (𝓝 p) :=
    transfer hG (fun n ω h ↦ ⟨fun h ↦ h.2, fun hb ↦ ⟨(he n ω h).2.2 hb,hb⟩⟩) hb
  have hp : p ≤ 1 := le_of_tendsto ha (.of_forall fun n ↦ prob_le_one)
  have ht := ENNReal.Tendsto.sub ha hi (Or.inl (ne_top_of_le_ne_top (by simp) hp))
  rw [tsub_self] at ht
  apply transfer (A := fun n ↦ A n \ (A n ∩ B n)) hG
  · intro n ω h
    simp only [mem_inter_iff, Set.mem_sdiff, (he n ω h).1, (he n ω h).2.1]
    tauto
  exact ht.congr fun n ↦ (measure_sdiff inter_subset_left
    ((hA n).inter (hB n)).nullMeasurableSet (measure_ne_top P _)).symm

end Asymptotics.SelectionPriority
