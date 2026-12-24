module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite compensated FKML fractional score

The feasible reciprocal sum decreases strictly with the shift. At clearance
1/C of the nearest observation its term alone equals C. At clearance n/C
every term is at most C/n. This yields a bracket even for ties.

## Deviations
The result is deterministic and assumes positive total compensation.
It does not establish convergence of the root or of the sample process.
-/

public section

namespace Asymptotics.FKMLFractional

/-- Existence and exact strict threshold test for the finite score zero.
Every infeasible shift lies strictly below the solution. -/
theorem finite_root {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (C : ℝ) (hc : 0 < C) :
    ∃ z : ℝ, (∀ i < n, 0 < d i + z) ∧ (∑ i ∈ Finset.range n, (d i + z)⁻¹) = C ∧
      ∀ v : ℝ, v < z ↔ (¬ (∀ i < n, 0 < d i + v)) ∨
        C < ∑ i ∈ Finset.range n, (d i + v)⁻¹ := by
  have hs := Finset.nonempty_range_iff.mpr hn.ne'
  obtain ⟨k, hk, hmin⟩ := Finset.exists_min_image _ d hs
  let l := C⁻¹ - d k
  let r := (n : ℝ) / C - d k
  let f := fun z : ℝ ↦ ∑ i ∈ Finset.range n, (d i + z)⁻¹
  have hn' : 1 ≤ (n : ℝ) := by exact_mod_cast hn
  have hlr : l ≤ r := by
    unfold l r
    rw [← one_div]
    exact sub_le_sub_right (div_le_div_of_nonneg_right hn' hc.le) _
  have hd (z : ℝ) (hz : l ≤ z) (i : ℕ) (hi : i ∈ Finset.range n) : 0 < d i + z := by
    unfold l at hz
    linarith [inv_pos.mpr hc, hmin i hi]
  have hleft : C ≤ f l := by
    have hb := Finset.single_le_sum (f := fun i ↦ (d i + l)⁻¹)
      (fun i hi ↦ (inv_pos.mpr (hd l le_rfl i hi)).le) hk
    rw [show d k + l = C⁻¹ by unfold l; ring, inv_inv] at hb
    exact hb
  have hright : f r ≤ C := by
    calc
      f r ≤ ∑ _i ∈ Finset.range n, ((n : ℝ) / C)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        refine (inv_le_inv₀ (hd r hlr i hi) (by positivity)).mpr ?_
        unfold r
        linarith [hmin i hi]
      _ = C := by
        rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, inv_div]
        exact mul_div_cancel₀ _ (by positivity)
  have hcont : ContinuousOn f (Set.Icc l r) := by
    refine continuousOn_finsetSum _ ?_
    intro i hi
    exact (continuousOn_const.add continuousOn_id).inv₀ fun z hz ↦ (hd z hz.1 i hi).ne'
  obtain ⟨z, hz, he⟩ := intermediate_value_Icc' hlr hcont (show C ∈ Set.Icc (f r) (f l)
    from ⟨hright, hleft⟩)
  have hpos (i : ℕ) (hi : i < n) := hd z hz.1 i (Finset.mem_range.mpr hi)
  refine ⟨z, hpos, he, ?_⟩
  intro v
  constructor
  · intro hv
    by_cases hv' : ∀ i < n, 0 < d i + v
    · right
      rw [← he]
      refine Finset.sum_lt_sum_of_nonempty hs ?_
      intro i hi
      have hi' := Finset.mem_range.mp hi
      exact (inv_lt_inv₀ (hpos i hi') (hv' i hi')).mpr (by linarith)
    · exact Or.inl hv'
  · intro hv
    by_contra! hle
    have hv' (i : ℕ) (hi : i < n) : 0 < d i + v := by linarith [hpos i hi]
    have hle' : f v ≤ f z := by
      apply Finset.sum_le_sum
      intro i hi
      have hi' := Finset.mem_range.mp hi
      exact (inv_le_inv₀ (hv' i hi') (hpos i hi')).mpr (by linarith)
    exact hv.elim (fun h ↦ h hv') (fun h ↦ h.not_ge (hle'.trans he.le))

end Asymptotics.FKMLFractional
