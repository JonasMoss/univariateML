module

public import Asymptotics.Families.FKMLMultiScore
public import Asymptotics.Families.FKMLMultiScoreFlux
public import Asymptotics.Families.FKMLPivotInfoLeft
import all Asymptotics.Families.FKMLPivotInfoLeft
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Vanishing mixed transport flux on the entire tangent space

## Deviations
Issue #114. The tangent must hold the fractional endpoint fixed to
first order. No restriction on the relative sizes of its components.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t r : ℝ}

private theorem slow_terms (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun p : ℝ ↦ velocity r (1 - p) / √p) (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun p : ℝ ↦ velocity r (1 - p)) (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun p : ℝ ↦ acceleration r (1 - p)) (𝓝[>] 0) (𝓝 0) := by
  have hh : Tendsto (fun p : ℝ ↦ 1 - p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1 - p) by fun_prop).continuousAt
      (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  have hl := (hh.log one_ne_zero).abs
  rw [log_one, abs_zero] at hl
  have hs : Tendsto (fun p : ℝ ↦ √p) (𝓝[>] 0) (𝓝 0) := by
    simpa using (continuous_sqrt.continuousAt (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
  have hv : Tendsto (fun p : ℝ ↦ velocity r (1 - p) / √p) (𝓝[>] 0) (𝓝 0) := by
    have h := hl.mul (opposite_sqrt hr)
    rw [mul_zero] at h
    apply squeeze_zero_norm' _ h
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    rw [norm_eq_abs, abs_div, abs_of_nonneg (sqrt_nonneg _), ← mul_div_assoc]
    exact div_le_div_of_nonneg_right
      (velocity_bound ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩ r) (sqrt_nonneg _)
  have hv' := hv.mul hs
  rw [mul_zero] at hv'
  have ha := ((hl.pow 2).mul (opposite_sqrt hr)).mul hs
  rw [mul_zero] at ha
  refine ⟨hv, hv'.congr' ?_, squeeze_zero_norm' ?_ ha⟩
  · filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    rw [div_mul_cancel₀ _ (sqrt_pos.mpr hp.1).ne']
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [norm_eq_abs, mul_assoc, div_mul_cancel₀ _ (sqrt_pos.mpr hp.1).ne']
  exact acceleration_bound ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩ r

private theorem multi_speed_sqrt (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (v : V) :
    Tendsto (fun p : ℝ ↦ speed t r p (multiAxis t v) / √p) (𝓝[>] 0) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h := (((pivot_speed_sqrt true ht hr).const_mul (v 0 * t)).add
    ((pivot_speed_sqrt false ht hr).const_mul (v 1 - v 0 * t))).sub
      ((slow_terms hr).1.const_mul (v 2))
  simp only [mul_zero, add_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  obtain ⟨h₀, h₁, h₂, h₃⟩ := multiAxis_coord t v
  simp [speed, h₀, h₁, h₂, h₃, pivotAxis, scaleAxisSS, fastAxisBoth, locAxis]
  have hx := hp.1
  field_simp
  ring

theorem multi_flux_left (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (u : V) :
    Tendsto (FKMLRegular.flux q (multiAxis q.2.1 u)) (𝓝[>] 0) (𝓝 0) := by
  let v := multiAxis q.2.1 u
  let W := fun p ↦ speed q.2.1 q.2.2 p v
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hV : Tendsto (velocity q.2.1) (𝓝[>] 0) (𝓝 (1 / q.2.1 ^ 2)) := by
    have h := (((tendsto_log_mul_rpow_nhdsGT_zero ht0).div_const q.2.1).const_add
      (1 / q.2.1 ^ 2)).sub ((power_zero ht0).div_const (q.2.1 ^ 2))
    simp only [zero_div, add_zero, sub_zero] at h
    apply h.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    rw [fast_velocity ht0 hp, mul_comm (log p)]
  obtain ⟨hw, hc, hk⟩ := speed_cross (W := W) (multi_speed_sqrt ht hr u) ht hr
  obtain ⟨_, hv, ha⟩ := slow_terms hr
  have hh : Tendsto (fun p : ℝ ↦ 1 - p) (𝓝[>] 0) (𝓝 1) := by
    simpa using ((show Continuous (fun p : ℝ ↦ 1 - p) by fun_prop).continuousAt
      (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
  have hd := left_limit (b := q.2.2) ht.2
  have he := (hw.mul (hh.log one_ne_zero)).mul
    ((hh.rpow_const (Or.inl one_ne_zero) (r := q.2.2 - 1)).mul hd)
  have h₁ := ((((hV.const_mul (v 2)).sub (hv.const_mul (v 3))).const_mul
    (v 1)).const_add (-v 1 * v 0)).add
      (((accel_lim ht0).const_mul (v 2 ^ 2)).sub (ha.const_mul (v 3 ^ 2)))
  have h₂ := (((h₁.add (hc.const_mul (2 * v 2))).add
    (he.const_mul (2 * v 3))).add hk).sub (hw.const_mul (v 1))
  have h := hd.mul h₂
  rw [zero_mul] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  exact (multi_flux_formula hs hp v).symm

end Asymptotics.FKMLMixed
