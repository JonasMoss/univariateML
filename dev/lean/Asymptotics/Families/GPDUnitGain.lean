module

public import Asymptotics.Endpoint.GPDJoint
public import Asymptotics.Endpoint.UnitSpacing
import Asymptotics.Face.NBinomUnconditional
import Mathlib.Analysis.MeanInequalitiesPow
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

/-!
# The gain over uniform contact

The log shift is bounded by the empirical inverse moment of order 3/4.
This allows the shape depth to be unbounded on the root-n scale when
comparing the winning value with the value at contact.

## Deviations

These are deterministic inequalities for supported data at unit width.
The upper bound only needs ordinary consistency and a moment bound.
The lower bound uses a trial strictly above the sample maximum.
-/

@[expose] public section

open Real Filter Set Topology
open Asymptotics.Endpoint.UnitProfile

namespace Asymptotics.Endpoint.GPDJoint.Unit

variable {n : ℕ} {m h a α δ z ε : ℝ}

noncomputable def moment (d : ℝ) := d ^ (-(3 / 4 : ℝ))

private theorem log_up {d m h : ℝ} (hd : 0 < d) (hm : 0 ≤ m) (hle : m ≤ d)
    (hh : 0 < h) :
    log (d - m + h) - log d ≤ 2 * h ^ (3 / 4 : ℝ) * moment d := by
  have hp : 0 < 1 + h / d := by positivity
  have hr := Real.rpow_add_le_add_rpow zero_le_one (div_pos hh hd).le
    (by norm_num : (0 : ℝ) ≤ 3 / 4) (by norm_num)
  rw [one_rpow] at hr
  have ht := log_le_sub_one_of_pos (rpow_pos_of_pos hp (3 / 4 : ℝ))
  rw [log_rpow hp] at ht
  rw [← log_div (by linarith : d - m + h ≠ 0) hd.ne']
  have hl : (d - m + h) / d ≤ 1 + h / d := by
    rw [div_le_iff₀ hd, add_mul, div_mul_cancel₀ _ hd.ne']
    linarith
  apply (log_le_log (div_pos (by linarith) hd) hl).trans
  unfold moment
  rw [rpow_neg hd.le, mul_assoc, ← div_eq_mul_inv, ← div_rpow hh.le hd.le]
  linarith [rpow_pos_of_pos (div_pos hh hd) (3 / 4 : ℝ)]

theorem shift_upper (D : Fin n → ℝ) (hn : 0 < n)
    (hm : 0 < m) (hmin : ∀ i, m ≤ D i) (hh : 0 < h) {K ρ : ℝ}
    (hb : ∑ i, moment (D i) ≤ n * K) (hr : 2 * h ^ (1 / 4 : ℝ) * K ≤ ρ) :
    logShift D m h ≤ ρ * sqrt (n * h) := by
  have hn' : 0 < (n : ℝ) := by positivity
  unfold logShift
  rw [div_le_iff₀ (sqrt_pos.mpr hn')]
  refine (Finset.sum_le_sum (fun i _ ↦ log_up (hm.trans_le (hmin i)) hm.le (hmin i) hh)).trans ?_
  rw [← Finset.mul_sum]
  refine (mul_le_mul_of_nonneg_left hb (by positivity : 0 ≤ 2 * h ^ (3 / 4 : ℝ))).trans ?_
  rw [sqrt_mul hn'.le, show h ^ (3 / 4 : ℝ) = h ^ (1 / 4 : ℝ) * sqrt h by
    rw [sqrt_eq_rpow, ← rpow_add hh]; norm_num]
  have hs := mul_le_mul_of_nonneg_right hr (show 0 ≤ n * sqrt h by positivity)
  convert hs using 1
  · ring
  · rw [show ρ * (sqrt n * sqrt h) * sqrt n = ρ * (sqrt n ^ 2 * sqrt h) by ring,
      sq_sqrt hn'.le]

/-- Twice the log likelihood gain relative to the inclusive uniform fit. -/
noncomputable def gain (D : Fin n → ℝ) (m h α : ℝ) : ℝ :=
  2 * (jointLog (fun i ↦ 1 - D i) (1 - m + h) α + n * log (1 - m))

private theorem gain_eq (D : Fin n → ℝ) (hn : 0 < n)
    (hz : z * sqrt n = n + ∑ i, log (D i)) :
    gain D m h α =
      2 * n * (log α - (α - 1)) + 2 * z * (sqrt n * (α - 1)) +
      2 * (sqrt n * (α - 1)) * logShift D m h -
      2 * n * α * (log (1 - m + h) - log (1 - m)) -
      2 * n * (α - 1) * log (1 - m) := by
  have ht : 0 < sqrt (n : ℝ) := by positivity
  have hs : sqrt n * logShift D m h =
      (∑ i, log (D i - m + h)) - ∑ i, log (D i) := by
    rw [logShift, mul_div_cancel₀ _ ht.ne', Finset.sum_sub_distrib]
  unfold gain jointLog logLik
  simp only [show ∀ i, 1 - m + h - (1 - D i) = D i - m + h from fun i ↦ by ring]
  linear_combination -2 * (α - 1) * hz - 2 * (α - 1) * hs

private theorem log_diff {x y : ℝ} (hx : 0 < x) (hy : 0 < y) :
    (x - y) / x ≤ log x - log y ∧ log x - log y ≤ (x - y) / y := by
  have hl := log_le_sub_one_of_pos (div_pos hy hx)
  have hu := log_le_sub_one_of_pos (div_pos hx hy)
  rw [log_div hy.ne' hx.ne'] at hl
  rw [log_div hx.ne' hy.ne'] at hu
  rw [sub_div, sub_div, div_self hx.ne', div_self hy.ne']
  constructor <;> linarith

theorem gain_upper (D : Fin n → ℝ) (hn : 0 < n) (hm : 0 < m) (hm' : m ≤ 1 / 2)
    (hz : z * sqrt n = n + ∑ i, log (D i))
    (hh : 0 ≤ h) (ha : 1 - m + h ≤ 2) (hα : 1 ≤ α)
    (hw : α - 1 ≤ δ / 2) (hδ : 0 < δ) (hb : 4 * n * m ≤ δ * sqrt n)
    {ρ : ℝ} (hr : ρ ^ 2 ≤ δ / 2)
    (hs : logShift D m h ≤ ρ * sqrt (n * h)) :
    let t := sqrt n * (α - 1)
    gain D m h α ≤ 2 * z * t - t ^ 2 + δ * (t + t ^ 2) := by
  intro t
  have hw' := sub_nonneg.mpr hα
  have ht : 0 ≤ t := mul_nonneg (sqrt_nonneg _) hw'
  have ht2 : t ^ 2 = n * (α - 1) ^ 2 := by
    unfold t
    rw [mul_pow, sq_sqrt (by positivity)]
  have hq := (Face.NBinom.log_quadratic_remainder hw').2
  rw [show 1 + (α - 1) = α by ring] at hq
  have hQ : 2 * n * (log α - (α - 1)) ≤ -t ^ 2 + δ / 2 * t ^ 2 := by
    rw [ht2]
    have hk : (α - 1) ^ 3 / 3 ≤ δ / 4 * (α - 1) ^ 2 := by
      nlinarith only [mul_le_mul_of_nonneg_right (show α - 1 ≤ 3 * δ / 4 by linarith)
        (sq_nonneg (α - 1))]
    linarith only [mul_le_mul_of_nonneg_left (hq.trans hk) (Nat.cast_nonneg (α := ℝ) n)]
  have hL := (log_diff (show 0 < 1 - m + h by linarith) (show 0 < 1 - m by linarith)).1
  have hL' : h / 2 ≤ log (1 - m + h) - log (1 - m) := by
    rw [add_sub_cancel_left] at hL
    exact (div_le_div_of_nonneg_left hh (by linarith) ha).trans hL
  have hcost : n * h ≤ 2 * n * α * (log (1 - m + h) - log (1 - m)) := by
    have hd := mul_le_mul hα hL' (by positivity) (by linarith)
    linarith only [mul_le_mul_of_nonneg_left hd (Nat.cast_nonneg (α := ℝ) n)]
  have hmL : -log (1 - m) ≤ 2 * m := by
    have h1 := (log_diff one_pos (show 0 < 1 - m by linarith)).2
    rw [log_one, zero_sub, sub_sub_cancel] at h1
    exact h1.trans ((div_le_iff₀ (by linarith)).mpr (by nlinarith))
  have hM : -(2 * n * (α - 1) * log (1 - m)) ≤ δ * t := by
    unfold t
    linarith only [mul_le_mul_of_nonneg_left hmL (mul_nonneg (Nat.cast_nonneg n) hw'),
      mul_le_mul_of_nonneg_right hb hw']
  have hS : 2 * t * logShift D m h ≤ δ / 2 * t ^ 2 + n * h := by
    nlinarith only [mul_le_mul_of_nonneg_left hs ht, sq_nonneg (ρ*t - sqrt (n*h)),
      sq_sqrt (show 0 ≤ n*h by positivity), mul_le_mul_of_nonneg_right hr (sq_nonneg t)]
  rw [gain_eq D hn hz]
  change 2 * n * _ + 2 * z * t + 2 * t * _ - _ - _ ≤ _
  linarith only [hQ, hM, hS, hcost]


theorem gain_lower (D : Fin n → ℝ) (hn : 0 < n) (hm : 0 < m) (hm' : m ≤ 1 / 2)
    (hz : z * sqrt n = n + ∑ i, log (D i))
    (he : 0 < ε) (hα : 1 ≤ α) (ha : α ≤ 2)
    (ht : sqrt n * (α - 1) = max z 0)
    (hs : -ε ≤ logShift D m (ε / n)) :
    max z 0 ^ 2 ≤ gain D m (ε / n) α + (2 * max z 0 + 8) * ε := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hw := sub_nonneg.mpr hα
  have ht2 : (max z 0) ^ 2 = n * (α - 1) ^ 2 := by
    rw [← ht, mul_pow, sq_sqrt hn'.le]
  have hq := (Face.NBinom.log_quadratic_remainder hw).1
  rw [show 1 + (α - 1) = α by ring] at hq
  have hQ : -max z 0 ^ 2 ≤ 2 * n * (log α - (α - 1)) := by
    rw [ht2]
    linarith only [mul_nonneg hn'.le hq]
  have hM := log_nonpos (show 0 ≤ 1 - m by linarith) (show 1 - m ≤ 1 by linarith)
  have hd : log (1 - m + ε / n) - log (1 - m) ≤ 2 * (ε / n) := by
    have hpos : 0 < 1 - m := by linarith
    have hl := (log_diff (add_pos hpos (div_pos he hn')) hpos).2
    rw [add_sub_cancel_left] at hl
    apply hl.trans
    apply (div_le_iff₀ hpos).mpr
    nlinarith only [mul_le_mul_of_nonneg_left hm' (div_pos he hn').le]
  have hcost : 2 * n * α * (log (1 - m + ε / n) - log (1 - m)) ≤ 8 * ε := by
    have hv := mul_le_mul_of_nonneg_left hd (show 0 ≤ 2 * n * α by
      have : 0 < α := by linarith
      positivity)
    apply hv.trans
    rw [show 2 * n * α * (2 * (ε / n)) = 4 * α * ε by field_simp; ring]
    nlinarith
  have hpeak : z * max z 0 = max z 0 ^ 2 := by
    rcases le_total z 0 with h | h
    · simp [max_eq_right h]
    · simp [max_eq_left h, sq]
  rw [gain_eq D hn hz, ht]
  linarith only [hQ, hcost, hpeak, mul_le_mul_of_nonneg_left hs (le_max_right z 0),
    mul_nonpos_of_nonneg_of_nonpos (mul_nonneg hn'.le hw) hM]

end Asymptotics.Endpoint.GPDJoint.Unit

end
