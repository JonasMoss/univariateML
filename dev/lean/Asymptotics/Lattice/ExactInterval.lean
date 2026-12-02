module

public import Mathlib.Probability.Distributions.Binomial
import Mathlib.MeasureTheory.Measure.Real

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set
open scoped unitInterval

namespace Asymptotics.Lattice

/-- Equal-tailed Clopper–Pearson confidence set by inclusive exact test inversion. -/
def cpSet (N k : ℕ) (α : ℝ) : Set I :=
  {p | α / 2 ≤ (binomial N p).real (Iic k) ∧
       α / 2 ≤ (binomial N p).real (Ici k)}

theorem upper_tail_error (μ : Measure ℕ) [IsProbabilityMeasure μ] {β : ℝ}
    (hβ : 0 ≤ β) : μ.real {k | μ.real (Ici k) < β} ≤ β := by
  classical
  by_cases h : ∃ k : ℕ, μ.real (Ici k) < β
  · let k := Nat.find h
    have hk : μ.real (Ici k) < β := Nat.find_spec h
    have hs : {j | μ.real (Ici j) < β} ⊆ Ici k := by
      intro j hj
      exact Nat.find_min' h hj
    exact (measureReal_mono hs).trans hk.le
  · have he : {k | μ.real (Ici k) < β} = ∅ := by
      ext k
      simp only [mem_ofPred_eq, mem_empty_iff_false, iff_false]
      exact fun hk ↦ h ⟨k,hk⟩
    simpa [he] using hβ

theorem lower_tail_error (μ : Measure ℕ) [IsProbabilityMeasure μ]
    (N : ℕ) (hN : μ.real (Iic N) = 1) {β : ℝ} (hβ : 0 ≤ β) (hβ1 : β ≤ 1) :
    μ.real {k | μ.real (Iic k) < β} ≤ β := by
  classical
  have h : ∃ k : ℕ, β ≤ μ.real (Iic k) := ⟨N, hN ▸ hβ1⟩
  let k := Nat.find h
  have hk : β ≤ μ.real (Iic k) := Nat.find_spec h
  have hs : {j | μ.real (Iic j) < β} ⊆ Iio k := by
    intro j hj
    by_contra hn
    have hn' : k ≤ j := le_of_not_gt hn
    exact (not_lt_of_ge (hk.trans (measureReal_mono (Iic_subset_Iic.mpr hn')))) hj
  cases hk' : k with
  | zero =>
    have he : {j | μ.real (Iic j) < β} = ∅ := by
      apply eq_empty_iff_forall_notMem.mpr
      intro j hj
      have := hs hj
      simp [hk'] at this
    simpa [he] using hβ
  | succ l =>
    have hl : μ.real (Iic l) < β := by
      apply lt_of_not_ge
      have hh : l < Nat.find h := by change l < k; omega
      exact Nat.find_min h hh
    have hsub : {j | μ.real (Iic j) < β} ⊆ Iic l := by
      intro j hj
      have hj' := hs hj
      change j < k at hj'
      change j ≤ l
      omega
    exact (measureReal_mono hsub).trans hl.le

theorem binomial_support_real (N : ℕ) (p : I) : (binomial N p).real (Iic N) = 1 := by
  have h : ∀ᵐ k ∂binomial N p, k ≤ N :=
    ae_le_of_hasLaw_binomial (X := id) ⟨aemeasurable_id, Measure.map_id⟩
  have hc : binomial N p (Iic N) = 1 := by
    rw [← measure_univ (μ := binomial N p)]
    exact (ae_eq_univ_iff_measure_eq (measurableSet_Iic).nullMeasurableSet).1 (show (Iic N : Set ℕ) =ᵐ[binomial N p] Set.univ from h.mono fun k hk ↦ by simp [hk])
  simp [measureReal_def, hc]

/-- Exact binomial inversion has at least nominal coverage, including endpoints. -/
theorem cp_coverage (N : ℕ) (p : I) {α : ℝ} (hα : 0 ≤ α) (hα1 : α ≤ 1) :
    1 - α ≤ (binomial N p).real {k | p ∈ cpSet N k α} := by
  let μ := binomial N p
  let L := {k | μ.real (Iic k) < α/2}
  let U := {k | μ.real (Ici k) < α/2}
  have he : {k | p ∈ cpSet N k α} = (L ∪ U)ᶜ := by
    ext k
    simp [cpSet, L, U, μ, not_lt]
  rw [he, probReal_compl_eq_one_sub (MeasurableSet.of_discrete)]
  have hL := lower_tail_error μ N (binomial_support_real N p) (by linarith : 0 ≤ α/2)
    (by linarith : α/2 ≤ 1)
  have hU := upper_tail_error μ (by linarith : 0 ≤ α/2)
  have h := measureReal_union_le (μ := μ) L U
  change μ.real L ≤ α/2 at hL
  change μ.real U ≤ α/2 at hU
  change 1 - α ≤ 1 - μ.real (L ∪ U)
  linarith

end Asymptotics.Lattice

end
