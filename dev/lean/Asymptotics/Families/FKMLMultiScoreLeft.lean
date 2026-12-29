module

public import Asymptotics.Families.FKMLMultiScore
public import Asymptotics.Families.FKMLMultiScoreFlux
public import Asymptotics.Families.FKMLPivotInfoLeft
import all Asymptotics.Families.FKMLPivotInfoLeft
import all Asymptotics.Families.FKMLRegularShape
import all Asymptotics.Families.FKMLRegularInverse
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

private theorem scaled_location (r : ℝ) :
    Tendsto (fun p : ℝ ↦ √p * locationScore (1/2) r p) (𝓝[>] 0) (𝓝 (-(1/2))) := by
  have h : Tendsto (fun p : ℝ ↦ 1 - p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1 - p) by fun_prop).continuousAt
      (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  have hs : Tendsto (fun p : ℝ ↦ √p) (𝓝[>] 0) (𝓝 0) := by
    simpa using (continuous_sqrt.continuousAt (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
  have hb := h.rpow_const (p := r - 1) (Or.inl one_ne_zero)
  have hc := h.rpow_const (p := r - 2) (Or.inl one_ne_zero)
  have hd := ((hs.mul hb).const_add 1).pow 2
  have ht := (((hs.pow 3).mul (hc.const_mul (1 - r))).sub_const (1/2)).div hd (by norm_num)
  norm_num at ht
  apply ht.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have h1 : p ^ ((1:ℝ)/2 - 1) = (√p)⁻¹ := by
    rw [sqrt_eq_rpow, ← Real.rpow_neg hp.1.le]; norm_num
  have h2 : p ^ ((1:ℝ)/2 - 2) = ((√p)⁻¹)^3 := by
    rw [sqrt_eq_rpow, ← Real.rpow_neg hp.1.le, ← Real.rpow_mul_natCast hp.1.le]; norm_num
  simp only [Pi.div_apply]
  rw [locationScore, contribution, contribution, sub_sub_cancel, h1, h2]
  have hpos := sqrt_pos.mpr hp.1
  have hu := sub_pos.mpr hp.2
  field_simp
  ring

private theorem quarter {W : ℝ → ℝ}
    (h : Tendsto (fun p : ℝ ↦ W p / √p) (𝓝[>] 0) (𝓝 0)) :
    Tendsto (fun p : ℝ ↦ W p / p ^ ((1:ℝ)/4)) (𝓝[>] 0) (𝓝 0) := by
  have h' := h.mul (power_zero (by norm_num : (0:ℝ) < 1/4))
  rw [mul_zero] at h'
  apply h'.congr'
  filter_upwards [self_mem_nhdsWithin] with p hp
  have hx : 0 < p := hp
  rw [sqrt_eq_rpow, show (1:ℝ)/2 = 1/4 + 1/4 by norm_num, rpow_add hx]
  field_simp

private theorem pivot_speed_quarter (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Tendsto (fun p : ℝ ↦ speed t r p (pivotAxis k t) / p ^ ((1:ℝ)/4)) (𝓝[>] 0) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have lh := tendsto_log_mul_rpow_nhdsGT_zero (show 0 < t - 1/4 by linarith [ht.1])
  have lp := power_zero (show 0 < t - 1/4 by linarith [ht.1])
  have h := (((quarter (opposite_sqrt hr)).const_mul (if k then 1 / t else 0)).add (lh.div_const t)).sub
    (lp.const_mul (if k then 0 else 1 / t ^ 2))
  simp only [mul_zero, zero_div, add_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have hx := hp.1
  cases k <;> simp [speed, pivotAxis, scaleAxisSS, fastAxisBoth, locAxis, quantile, tail,
    fast_velocity ht0 hp, ht0.ne', rpow_sub hx] <;> field_simp <;> ring

private theorem multi_speed_quarter (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (v : V) :
    Tendsto (fun p : ℝ ↦ speed t r p (multiAxis t v) / p ^ ((1:ℝ)/4)) (𝓝[>] 0) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h := (((pivot_speed_quarter true ht hr).const_mul (v 0 * t)).add
    ((pivot_speed_quarter false ht hr).const_mul (v 1 - v 0 * t))).sub
      ((quarter (slow_terms hr).1).const_mul (v 2))
  simp only [mul_zero, add_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  obtain ⟨h₀, h₁, h₂, h₃⟩ := multiAxis_coord t v
  simp [speed, h₀, h₁, h₂, h₃, pivotAxis, scaleAxisSS, fastAxisBoth, locAxis]
  have hx := hp.1
  field_simp
  ring

private theorem critical_cross {W : ℝ → ℝ}
    (hw : Tendsto (fun p : ℝ ↦ W p / p ^ ((1:ℝ)/4)) (𝓝[>] 0) (𝓝 0))
    (ht : t = 1/2) :
    Tendsto W (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun p ↦ (W p * log p) * (p ^ (t - 1) * displacement t r p))
      (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun p ↦ W p ^ 2 * locationScore t r p) (𝓝[>] 0) (𝓝 0) := by
  subst t
  have hi : ∀ᶠ p in 𝓝[>] (0 : ℝ), p ∈ Ioo (0 : ℝ) (1 / 2) := Ioo_mem_nhdsGT (by norm_num)
  have hhalf : (0 : ℝ) < 1 / 4 := by norm_num
  have h := hw.mul (power_zero hhalf)
  rw [mul_zero] at h
  have h' := hw.mul (tendsto_log_mul_rpow_nhdsGT_zero hhalf)
  rw [mul_zero] at h'
  refine ⟨h.congr' ?_, ?_, ?_⟩
  · filter_upwards [hi] with p hp
    rw [div_mul_cancel₀ _ (rpow_pos_of_pos hp.1 _).ne']
  · apply squeeze_zero_norm' _ (tendsto_zero_iff_norm_tendsto_zero.mp h')
    filter_upwards [hi] with p hp
    have hx := hp.1
    have hy : 0 < 1 - p := by linarith [hp.2]
    have hb : |p ^ ((1:ℝ)/2 - 1) * displacement (1/2) r p| ≤ 1 := by
      rw [displacement, abs_mul, abs_of_pos (rpow_pos_of_pos hx _), abs_neg, abs_inv,
        abs_of_pos (by positivity : 0 < p ^ ((1:ℝ)/2 - 1) + (1 - p) ^ (r - 1)),
        ← div_eq_mul_inv, div_le_one (by positivity)]
      exact le_add_of_nonneg_right (by positivity)
    rw [norm_mul, show W p / p ^ ((1:ℝ)/4) * (log p * p ^ ((1:ℝ)/4)) = W p * log p by field_simp]
    exact mul_le_of_le_one_right (norm_nonneg _) hb

  have hsq := (hw.pow 2).mul (scaled_location r)
  norm_num at hsq
  apply hsq.congr'
  filter_upwards [hi] with p hp
  have hx := hp.1
  rw [div_pow, ← rpow_mul_natCast hx.le, show (1:ℝ)/4 * (↑(2:ℕ):ℝ) = 1/2 by norm_num,
    sqrt_eq_rpow]
  field_simp

theorem multi_flux_left_closed (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (u : V) :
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
  have hcross : Tendsto W (𝓝[>] 0) (𝓝 0) ∧
      Tendsto (fun p ↦ (W p * log p) * (p ^ (q.2.1 - 1) * displacement q.2.1 q.2.2 p))
        (𝓝[>] 0) (𝓝 0) ∧
      Tendsto (fun p ↦ W p ^ 2 * locationScore q.2.1 q.2.2 p) (𝓝[>] 0) (𝓝 0) := by
    rcases ht.1.eq_or_lt with h | h
    · exact critical_cross (W := W) (multi_speed_quarter ht hr u) h.symm
    exact speed_cross (W := W) (multi_speed_sqrt ⟨h,ht.2⟩ hr u) ⟨h,ht.2⟩ hr
  obtain ⟨hw, hc, hk⟩ := hcross
  obtain ⟨_, hv, ha⟩ := slow_terms hr
  have hh : Tendsto (fun p : ℝ ↦ 1 - p) (𝓝[>] 0) (𝓝 1) := by
    simpa using ((show Continuous (fun p : ℝ ↦ 1 - p) by fun_prop).continuousAt
      (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
  have hd := left_limit (b := q.2.2) ht.2
  have he := (hw.mul (hh.log one_ne_zero)).mul
    ((hh.rpow_const (Or.inl one_ne_zero) (p := q.2.2 - 1)).mul hd)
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

theorem multi_flux_left (hs : 0 < q.1.2)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (u : V) :
    Tendsto (FKMLRegular.flux q (multiAxis q.2.1 u)) (𝓝[>] 0) (𝓝 0) :=
  multi_flux_left_closed hs ⟨ht.1.le, ht.2⟩ hr u

end Asymptotics.FKMLMixed
