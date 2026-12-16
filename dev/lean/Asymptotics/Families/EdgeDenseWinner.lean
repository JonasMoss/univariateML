module

public import Asymptotics.Families.EdgeFitFamilies

set_option linter.style.header false

/-! # Exact hard contact for arrivals below a line through the first mark

Integrating a decreasing loss up to the actual fractional crossing time
retains the last partial cell. The resulting bound is sharp enough to
exclude every positive width when arrivals stay below the line.

## Deviations

The condition is sufficient and deterministic. It requires a divergent
arrival sequence and a bound on all its marks.
-/

public section

open Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

private theorem fractional_grid {l : ℝ → ℝ} (hc : Continuous l) (hm : MonotoneOn l (Ici 0))
    (hz : l 0 = 0) {b : ℝ} (hb : ∀ x : ℝ, 0 ≤ x → b * x - 1 ≤ ∫ t in (0 : ℝ)..x, l t)
    {c x : ℝ} (hp : 0 < c) (hx : 0 ≤ x) :
    b * x - c⁻¹ ≤ ∑ i ∈ Finset.range ⌈x⌉₊, l (max (c * (x - (i : ℝ))) 0) := by
  let f (t : ℝ) := l (max t 0)
  let g (t : ℝ) := f (c * (x - t))
  have hg : Continuous g := by unfold g f; fun_prop
  have hpos (t : ℝ) : 0 ≤ g t :=
    hz.ge.trans (hm le_rfl (le_max_right _ _) (le_max_right _ _))
  have hanti : AntitoneOn g (Icc 0 (0 + (⌈x⌉₊ : ℝ))) := by
    intro t _ u _ htu
    exact hm (le_max_right _ _) (le_max_right _ _)
      (max_le_max_right 0 (mul_le_mul_of_nonneg_left (sub_le_sub_left htu _) hp.le))
  have hsum := hanti.integral_le_sum
  simp only [zero_add] at hsum
  have hi : (∫ t in (0 : ℝ)..x, g t) ≤ ∫ t in (0 : ℝ)..(⌈x⌉₊ : ℝ), g t :=
    intervalIntegral.integral_mono_interval le_rfl hx (Nat.le_ceil x)
      (ae_of_all _ hpos) (hg.intervalIntegrable _ _)
  refine le_trans ?_ (hi.trans hsum)
  have hcx := mul_nonneg hp.le hx
  have he : (∫ t in (0 : ℝ)..c * x, f t) = ∫ t in (0 : ℝ)..c * x, l t := by
    apply intervalIntegral.integral_congr
    rw [uIcc_of_le hcx]
    intro t ht
    exact congrArg l (max_eq_left ht.1)
  unfold g
  rw [intervalIntegral.integral_comp_sub_left (fun t ↦ f (c * t)) x, sub_self, sub_zero,
    intervalIntegral.integral_comp_mul_left f hp.ne', mul_zero, smul_eq_mul, he]
  refine le_trans ?_ (mul_le_mul_of_nonneg_left (hb _ hcx) (inv_pos.mpr hp).le)
  apply le_of_eq
  field_simp

variable {L : ℝ → ℝ → ℝ} {c v : ℝ}

theorem Family.dense_strict (h : Family L c v) :
    ∃ r : ℝ, 1 < r ∧ ∀ {Y : ℕ → ℝ}, Tendsto Y atTop atTop →
      (∀ i : ℕ, Y i ≤ Y 0 + r * i) → ∀ D A : ℝ, 0 < A →
        criterion (L v) Y (some (D, A)) < Y 0 := by
  obtain ⟨b, hb, hgain⟩ := integral_gain h.cont.continuousOn h.growth h.mass
  obtain ⟨r, hr, hrb⟩ := exists_between hb
  have hr' : 0 < r := zero_lt_one.trans hr
  refine ⟨r, hr, ?_⟩
  intro Y ht hy D A ha
  let P (i : ℕ) := L v (max ((D - Y i) / A) 0)
  have hm := h.mono v h.shape
  have hz := h.zero v h.shape
  have hp (i : ℕ) : 0 ≤ P i :=
    hz.ge.trans (hm le_rfl (le_max_right _ _) (le_max_right _ _))
  change D - A - ∑' i, P i < Y 0
  rcases le_total D (Y 0) with hd | hd
  · linarith only [hd, ha, show 0 ≤ ∑' i, P i from tsum_nonneg hp]
  let x := (D - Y 0) / r
  have hx : 0 ≤ x := div_nonneg (sub_nonneg.mpr hd) hr'.le
  have hgrid := fractional_grid h.cont hm hz hgain (div_pos hr' ha) hx
  have hl : b * x - (r / A)⁻¹ ≤ ∑' i, P i := by
    apply hgrid.trans
    refine le_trans ?_ ((penalty_summable ht hz D ha).sum_le_tsum (Finset.range ⌈x⌉₊)
      (fun i _ ↦ hp i))
    refine Finset.sum_le_sum fun i _ ↦ hm (le_max_right _ _) (le_max_right _ _) ?_
    apply max_le_max_right
    rw [div_mul_eq_mul_div, mul_sub, show r * x = D - Y 0 by unfold x; field_simp]
    exact div_le_div_of_nonneg_right (by linarith [hy i]) ha.le
  have hl' := mul_le_mul_of_nonneg_right hl hr'.le
  rw [sub_mul, mul_assoc, show x * r = D - Y 0 from div_mul_cancel₀ _ hr'.ne',
    inv_div, div_mul_cancel₀ _ hr'.ne'] at hl'
  apply lt_of_mul_lt_mul_right _ hr'.le
  linarith only [hl', mul_le_mul_of_nonneg_right hrb.le (sub_nonneg.mpr hd),
    mul_lt_mul_of_pos_right hr ha]

theorem Family.dense_winner (h : Family L c v) :
    ∃ r : ℝ, 1 < r ∧ ∀ {Y : ℕ → ℝ}, Tendsto Y atTop atTop →
      (∀ i : ℕ, Y i ≤ Y 0 + r * i) → none ∈ winners (L v) Y := by
  obtain ⟨r, hr, hw⟩ := h.dense_strict
  refine ⟨r, hr, ?_⟩
  intro Y ht hy
  refine ⟨by simp [feasible], isMaxOn_iff.mpr ?_⟩
  rintro (_ | ⟨D, A⟩) hf
  · exact le_rfl
  exact (hw ht hy D A (hf _ rfl)).le

end Asymptotics.ThinEdge
