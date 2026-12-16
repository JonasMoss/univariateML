module

public import Asymptotics.Families.EdgeLoss
public import Mathlib.Analysis.SumIntegralComparisons

set_option linter.style.header false

/-!
# Lower bound for an equally spaced edge loss

Reflect the grid around its right endpoint. The loss along the reflected
grid is decreasing, so its left rectangle sum bounds the integral above.
Scaling back gives an error term equal to the reciprocal mesh size.

## Deviations

This deterministic comparison assumes the integrated lower bound for the
loss. It uses no differentiability or strict monotonicity.
-/

public section

open Set MeasureTheory

namespace Asymptotics.ThinEdge

theorem grid_lower {L : ℝ → ℝ} (hc : ContinuousOn L (Ici 0)) (hm : MonotoneOn L (Ici 0))
    {b : ℝ} (hb : ∀ x : ℝ, 0 ≤ x → b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L t)
    {r A : ℝ} (hr : 0 < r) (hA : 0 < A) (n : ℕ) :
    b * n - A / r ≤ ∑ i ∈ Finset.range n, L (r * (n - (i : ℝ)) / A) := by
  let c := r / A
  have hp : 0 < c := div_pos hr hA
  let g := fun t : ℝ ↦ c * (n - t)
  have hmap : MapsTo g (Icc 0 (0 + (n : ℝ))) (Ici 0) := by
    intro t ht
    exact mul_nonneg hp.le (sub_nonneg.mpr (by simpa using ht.2))
  have hanti : AntitoneOn (fun t ↦ L (g t)) (Icc 0 (0 + (n : ℝ))) := by
    intro t ht u hu htu
    exact hm (hmap hu) (hmap ht) (mul_le_mul_of_nonneg_left (sub_le_sub_left htu _) hp.le)
  have hg : Continuous g := by unfold g; fun_prop
  have hsum := (hanti.mono Ico_subset_Icc_self).integral_le_sum_of_integrableOn
    ((hc.comp hg.continuousOn hmap).integrableOn_compact isCompact_Icc)
  simp only [zero_add, g] at hsum
  rw [intervalIntegral.integral_comp_sub_left (fun t ↦ L (c * t)) (n : ℝ),
    sub_self, sub_zero, intervalIntegral.integral_comp_mul_left L hp.ne',
    mul_zero, smul_eq_mul] at hsum
  calc
    _ = c⁻¹ * (b * (c * n) - 1) := by unfold c; field_simp
    _ ≤ _ := (mul_le_mul_of_nonneg_left (hb _ (mul_nonneg hp.le (Nat.cast_nonneg n)))
        (inv_pos.mpr hp).le).trans hsum
    _ = _ := Finset.sum_congr rfl fun _ _ ↦ by unfold c; rw [div_mul_eq_mul_div]

end Asymptotics.ThinEdge
end
