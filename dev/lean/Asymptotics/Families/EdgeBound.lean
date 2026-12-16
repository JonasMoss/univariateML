module

public import Asymptotics.Families.EdgeGrid
public import Asymptotics.Families.EdgeIntegral
public import Asymptotics.Families.EdgeGlobal

set_option linter.style.header false

/-! # Uniform bounds from an upper bound on the arrival times

An affine upper bound on the arrivals gives a lower bound on each residual
along a regular grid. For a mesh r between one and the slope b of the
integrated loss, both coefficients of the resulting upper bound on the
criterion are strictly negative.

## Deviations

The prefix inequality is deterministic and requires the grid to fit in
the available observations. The infinite series is used only when the
arrivals diverge and the loss vanishes at zero.
-/

public section
open Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ}

theorem prefix_bound {Y : ℕ → ℝ} (hc : ContinuousOn L (Ici 0))
    (hm : MonotoneOn L (Ici 0)) {b : ℝ}
    (hb : ∀ x : ℝ, 0 ≤ x → b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L t)
    {r M D A : ℝ} (hr : 0 < r) (hA : 0 < A) {n : ℕ}
    (hY : ∀ i < n, Y i ≤ M + r * i) (hD : M + r * n ≤ D) :
    b * n - A / r ≤ ∑ i ∈ Finset.range n, L (max ((D - Y i) / A) 0) := by
  refine (grid_lower hc hm hb hr hA n).trans (Finset.sum_le_sum fun i hi ↦ ?_)
  have hin := Finset.mem_range.mp hi
  have hi' : (i : ℝ) ≤ n := by exact_mod_cast hin.le
  apply hm _ (le_max_right _ _)
  · apply le_max_of_le_left
    exact div_le_div_of_nonneg_right (by linarith [hY i hin]) hA.le
  · exact div_nonneg (mul_nonneg hr.le (sub_nonneg.mpr hi')) hA.le

theorem penalty_summable {Y : ℕ → ℝ} (ht : Tendsto Y atTop atTop) (h0 : L 0 = 0)
    (D : ℝ) {A : ℝ} (hA : 0 < A) :
    Summable (fun i ↦ L (max ((D - Y i) / A) 0)) := by
  obtain ⟨k, hk⟩ := eventually_atTop.mp (ht.eventually (eventually_ge_atTop D))
  apply summable_of_ne_finset_zero (s := Finset.range k)
  intro i hi
  have hle := hk i (le_of_not_gt (mt Finset.mem_range.mpr hi))
  rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hle) hA.le), h0]

/-- A single bound uniform over every width and join. -/
theorem criterion_bound {Y : ℕ → ℝ} (hc : ContinuousOn L (Ici 0))
    (hm : MonotoneOn L (Ici 0)) (h0 : L 0 = 0) {b : ℝ} (hb0 : 0 < b)
    (hb : ∀ x : ℝ, 0 ≤ x → b * x - 1 ≤ ∫ t in (0 : ℝ)..x, L t)
    {r M : ℝ} (hr : 0 < r) (ht : Tendsto Y atTop atTop)
    (hY : ∀ i, Y i ≤ M + r * i) (D : ℝ) {A : ℝ} (hA : 0 < A) :
    r * criterion L Y (some (D, A)) + (b - r) * D + (r - 1) * A ≤ b * (M + r) := by
  let P (i : ℕ) := L (max ((D - Y i) / A) 0)
  have hp (i : ℕ) : 0 ≤ P i :=
    h0.ge.trans (hm le_rfl (le_max_right _ _) (le_max_right _ _))
  change r * (D - A - ∑' i, P i) + _ + _ ≤ _
  rcases le_total D M with h | h
  · linarith only [mul_le_mul_of_nonneg_left h hb0.le, mul_pos hb0 hr, hA,
      mul_nonneg hr.le (show 0 ≤ ∑' i, P i from tsum_nonneg hp)]
  let n := ⌊(D - M) / r⌋₊
  have hn : (n : ℝ) * r ≤ D - M :=
    (le_div_iff₀ hr).mp (Nat.floor_le (div_nonneg (sub_nonneg.mpr h) hr.le))
  have hu : D - M < ((n : ℝ) + 1) * r :=
    (div_lt_iff₀ hr).mp (Nat.lt_floor_add_one _)
  have hg : b * n - A / r ≤ ∑' i, P i :=
    (prefix_bound hc hm hb hr hA (n := n) (Y := Y) (M := M)
      (fun i _ ↦ hY i) (by linarith : M + r * n ≤ D)).trans
      ((penalty_summable ht h0 D hA).sum_le_tsum _ (fun i _ ↦ hp i))
  have hg' := mul_le_mul_of_nonneg_right hg hr.le
  rw [sub_mul, div_mul_cancel₀ A hr.ne'] at hg'
  linarith only [hg', mul_lt_mul_of_pos_left hu hb0]

end Asymptotics.ThinEdge
