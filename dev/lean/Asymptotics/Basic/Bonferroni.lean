module

public import Mathlib.MeasureTheory.Measure.Real
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Probability bounds for finite unions

The first two Bonferroni terms bound the probability of at least one
exceedance using marginal lower bounds and pairwise overlap bounds.
Two different families of events admit a corresponding upper bound
on the probability that both have an exceedance.

## Deviations

The lower bound requires measurable events. Neither bound requires
independence. All comparisons use real-valued probabilities.
-/

public section
open MeasureTheory Set
namespace Asymptotics.Bonferroni

variable {Ω I : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem union_upper [Fintype I] (E : I → Set Ω) {p : ℝ} (h : ∀ i, P.real (E i) ≤ p) :
    P.real (⋃ i, E i) ≤ Fintype.card I * p := by
  refine (measureReal_iUnion_fintype_le E).trans ((Finset.sum_le_sum fun i _ ↦ h i).trans_eq ?_)
  rw [Finset.sum_const, Finset.card_univ, nsmul_eq_mul]

theorem union_inter_upper {J K : Type*} [Fintype J] [Fintype K] (E : J → Set Ω) (F : K → Set Ω)
    {q : ℝ} (h : ∀ i j, P.real (E i ∩ F j) ≤ q) :
    P.real ((⋃ i, E i) ∩ (⋃ j, F j)) ≤ (Fintype.card J : ℝ) * Fintype.card K * q := by
  simp_rw [iUnion_inter, inter_iUnion]
  rw [mul_assoc]
  exact union_upper _ fun i ↦ union_upper _ (h i)

variable [IsProbabilityMeasure P]

theorem union_lower_pairs [Fintype I] (E : I → Set Ω) (hm : ∀ i, MeasurableSet (E i))
    {p q : ℝ} (hp : ∀ i, p ≤ P.real (E i)) (h : ∀ i j, i ≠ j → P.real (E i ∩ E j) ≤ q) :
    Fintype.card I * p - Fintype.card I * (Fintype.card I - 1 : ℝ) / 2 * q ≤
      P.real (⋃ i, E i) := by
  classical
  have hb (s : Finset I) :
      s.card * p - s.card * (s.card - 1 : ℝ) / 2 * q ≤ P.real (⋃ i ∈ s, E i) := by
    induction s using Finset.induction_on with
    | empty => simp
    | @insert i s hi ih =>
      have hu : P.real (E i ∩ ⋃ j ∈ s, E j) ≤ s.card * q := by
        simp_rw [inter_iUnion]
        refine (measureReal_biUnion_finset_le s (fun j ↦ E i ∩ E j)).trans ?_
        refine (Finset.sum_le_sum (fun j hj ↦ h i j (by rintro rfl; contradiction))).trans_eq ?_
        rw [Finset.sum_const, nsmul_eq_mul]
      have he := measureReal_union_add_inter' (μ := P) (t := ⋃ j ∈ s, E j) (hm i)
        (measure_ne_top _ _) (measure_ne_top _ _)
      simp only [Finset.mem_insert, iUnion_iUnion_eq_or_left, Finset.card_insert_of_notMem hi,
        Nat.cast_add, Nat.cast_one]
      linarith [hp i]
  simpa using hb Finset.univ

theorem union_lower [Fintype I] (E : I → Set Ω) (hm : ∀ i, MeasurableSet (E i))
    {p q : ℝ} (hp : ∀ i, p ≤ P.real (E i)) (hq : 0 ≤ q)
    (h : ∀ i j, i ≠ j → P.real (E i ∩ E j) ≤ q) :
    Fintype.card I * p - (Fintype.card I : ℝ) ^ 2 * q ≤ P.real (⋃ i, E i) := by
  refine le_trans ?_ (union_lower_pairs E hm hp h)
  have hn : 0 ≤ (Fintype.card I : ℝ) := Nat.cast_nonneg _
  exact sub_le_sub (le_refl _) (mul_le_mul_of_nonneg_right (by nlinarith) hq)

end Asymptotics.Bonferroni
end
