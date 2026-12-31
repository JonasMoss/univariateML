module

public import Asymptotics.Families.FKMLPivotInfoFlux
public import Asymptotics.Families.FKMLPivotBasic
import all Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLShiftSlope
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Vanishing FKML transport flux at the fast end

## Deviations
Issue #114. The location or log-scale component compensates for the
fast-shape motion of the endpoint to first order. This proof needs no
square integrability of the separate location or fast-shape scores.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t r : ℝ}

private theorem opposite_sqrt (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun p : ℝ ↦ tail r (1 - p) / √p) (𝓝[>] 0) (𝓝 0) := by
  have h := power_zero (by norm_num : (0 : ℝ) < 1 / 2)
  have hi := h.const_mul 2
  rw [mul_zero] at hi
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hi
  · filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    have ho := FKMLWindows.opposite_bounds hr.1 (by linarith [hr.2]) hp.1.le hp.2
    exact div_nonneg (hp.1.le.trans ho.1) (sqrt_nonneg _)
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1 / 2)] with p hp
  have ho := FKMLWindows.opposite_bounds hr.1 (by linarith [hr.2]) hp.1.le
    (by linarith [hp.2])
  rw [← sqrt_eq_rpow, div_le_iff₀ (sqrt_pos.mpr hp.1), mul_assoc, mul_self_sqrt hp.1.le]
  refine ho.2.trans ?_
  rw [div_le_iff₀ (by linarith [hp.2] : 0 < 1 - p)]
  nlinarith [hp.1, hp.2]

private theorem pivot_speed_sqrt (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun p : ℝ ↦ speed t r p (pivotAxis k t) / √p) (𝓝[>] 0) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have lh := tendsto_log_mul_rpow_nhdsGT_zero (sub_pos.mpr ht.1)
  have lp := power_zero (sub_pos.mpr ht.1)
  have h := (((opposite_sqrt hr).const_mul (if k then 1 / t else 0)).add (lh.div_const t)).sub
    (lp.const_mul (if k then 0 else 1 / t ^ 2))
  simp only [mul_zero, zero_div, add_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have hx := hp.1
  cases k <;> simp [speed, pivotAxis, scaleAxisSS, fastAxisBoth, locAxis, quantile, tail,
    fast_velocity ht0 hp, ht0.ne', rpow_sub hx, sqrt_eq_rpow] <;> field_simp <;> ring

private theorem accel_lim (ht : 0 < t) :
    Tendsto (acceleration t) (𝓝[>] 0) (𝓝 (-2 / t ^ 3)) := by
  have lh := tendsto_log_mul_rpow_nhdsGT_zero ht
  have h := (((((tendsto_log_mul_rpow_nhdsGT_zero (half_pos ht)).pow 2).div_const t).const_add
    (-2 / t ^ 3)).sub ((lh.const_mul 2).div_const (t ^ 2))).add
    (((power_zero ht).const_mul 2).div_const (t ^ 3))
  norm_num at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [fast_acceleration ht hp, mul_pow, ← rpow_mul_natCast hp.1.le]
  norm_num
  ring

private theorem speed_cross {W : ℝ → ℝ}
    (hw : Tendsto (fun p : ℝ ↦ W p / √p) (𝓝[>] 0) (𝓝 0))
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto W (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun p ↦ (W p * log p) * (p ^ (t - 1) * displacement t r p))
      (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun p ↦ W p ^ 2 * locationScore t r p) (𝓝[>] 0) (𝓝 0) := by
  have hi : ∀ᶠ p in 𝓝[>] (0 : ℝ), p ∈ Ioo (0 : ℝ) (1 / 2) := Ioo_mem_nhdsGT (by norm_num)
  have hhalf : (0 : ℝ) < 1 / 2 := by norm_num
  have h := hw.mul (power_zero hhalf)
  rw [mul_zero] at h
  have h' := hw.mul (tendsto_log_mul_rpow_nhdsGT_zero hhalf)
  rw [mul_zero] at h'
  refine ⟨h.congr' ?_, ?_, ?_⟩
  · filter_upwards [hi] with p hp
    rw [← sqrt_eq_rpow, div_mul_cancel₀ _ (sqrt_pos.mpr hp.1).ne']
  · apply squeeze_zero_norm' _ (tendsto_zero_iff_norm_tendsto_zero.mp h')
    filter_upwards [hi] with p hp
    have hx := hp.1
    have hy : 0 < 1 - p := by linarith [hp.2]
    have hb : |p ^ (t - 1) * displacement t r p| ≤ 1 := by
      rw [displacement, abs_mul, abs_of_pos (rpow_pos_of_pos hx _), abs_neg, abs_inv,
        abs_of_pos (by positivity : 0 < p ^ (t - 1) + (1 - p) ^ (r - 1)),
        ← div_eq_mul_inv, div_le_one (by positivity)]
      exact le_add_of_nonneg_right (by positivity)
    rw [norm_mul, ← sqrt_eq_rpow, show W p / √p * (log p * √p) = W p * log p by field_simp]
    exact mul_le_of_le_one_right (norm_nonneg _) hb
  have hs := (hw.pow 2).mul_const 4
  norm_num at hs
  apply squeeze_zero_norm' _ hs
  filter_upwards [hi] with p hp
  rw [norm_mul, Real.norm_eq_abs, abs_of_nonneg (sq_nonneg _), div_pow, sq_sqrt hp.1.le]
  exact (mul_le_mul_of_nonneg_left (bounds ⟨ht.1.le, ht.2⟩ hr ⟨hp.1, hp.2.le⟩).2.2
    (sq_nonneg _)).trans_eq (by ring)

theorem pivot_flux_left (k : Bool) (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (FKMLRegular.flux q (pivotAxis k q.2.1)) (𝓝[>] 0) (𝓝 0) := by
  let v := pivotAxis k q.2.1
  let W := fun p ↦ speed q.2.1 q.2.2 p v
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hV : Tendsto (velocity q.2.1) (𝓝[>] 0) (𝓝 (1 / q.2.1 ^ 2)) := by
    have h := (((tendsto_log_mul_rpow_nhdsGT_zero ht0).div_const q.2.1).const_add
      (1 / q.2.1 ^ 2)).sub ((power_zero ht0).div_const (q.2.1 ^ 2))
    simp only [zero_div, add_zero, sub_zero] at h
    apply h.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    rw [fast_velocity ht0 hp, mul_comm (log p)]
  obtain ⟨hw, hc, hk⟩ := speed_cross (W := W) (pivot_speed_sqrt k ht hr) ht hr
  have h₁ := ((hV.const_mul (v 1)).const_add (-v 1 * v 0)).add (accel_lim ht0)
  have h₂ := (((h₁.add (hc.const_mul 2)).add hk).sub (hw.const_mul (v 1)))
  have h := (left_limit (b := q.2.2) ht.2).mul h₂
  rw [zero_mul] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have h₂ : v 2 = 1 := by cases k <;> simp [v, pivotAxis, scaleAxisSS, fastAxisBoth, locAxis]
  have h₃ : v 3 = 0 := by cases k <;> simp [v, pivotAxis, scaleAxisSS, fastAxisBoth, locAxis]
  rw [fast_flux_formula hs ht0 hp h₂ h₃, mul_assoc 2]

end Asymptotics.FKMLMixed
