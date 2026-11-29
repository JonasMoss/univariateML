module

public import UnivariateML.Family.BW1HeldPower
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.longLine false

@[expose] public section

open Real Set MeasureTheory Filter UnivariateML.BW1HeldPower

namespace UnivariateML.BW1HeldCells

local notation "logSum" => BW1Bounds.logSum
local notation "logError" => BW1Bounds.logError

local macro "bw_num" : tactic => `(tactic| norm_num [mem_Icc, BW1Bounds.logSum, BW1Bounds.logError])
local macro "exp_num" : tactic => `(tactic| norm_num [Finset.sum_range_succ])

private theorem log_cell (x y : ℝ) (e : ℤ) (l h : ℝ)
    (hy : y ∈ Icc (1 : ℝ) 2) (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) - |(e : ℝ)| / 20000000000 + logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) + |(e : ℝ)| / 20000000000 +
      logSum y + logError y ≤ h) : log x ∈ Icc l h :=
  BW1Bounds.log_enclosure hy he hl hh

/-- Throughout the reported crossing interval the same finite log rate
beats the optimized Weibull by more than one quarter per observation. -/
theorem uniform_witness :
    ∀ r ∈ Icc (599/100 : ℝ) (602/100), 1/4 < profile r (-453/100) := by
  have e0 : exp (-453/100) ≤ (5391/500000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h0 := log_cell (505391/500000) (505391/500000) (0) (10723/1000000) (5363/500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d0 := log_le_log (show 0 < 1 + exp (-453/100) by positivity)
    (add_le_add_right e0 1)
  rw [show (1 : ℝ) + (5391/500000) = (505391/500000) by norm_num] at d0
  have s0 := d0.trans h0.2
  have e1 : exp (57/100) ≤ (1768269/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h1 := log_cell (2768269/1000000) (2768269/2000000) (1) (1018221/1000000) (63639/62500)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d1 := log_le_log (show 0 < 1 + exp (57/100) by positivity)
    (add_le_add_right e1 1)
  rw [show (1 : ℝ) + (1768269/1000000) = (2768269/1000000) by norm_num] at d1
  have s1 := d1.trans h1.2
  have e2 : exp (149/100) ≤ (4437097/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h2 := log_cell (5437097/1000000) (5437097/4000000) (2) (423311/250000) (1693247/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d2 := log_le_log (show 0 < 1 + exp (149/100) by positivity)
    (add_le_add_right e2 1)
  rw [show (1 : ℝ) + (4437097/1000000) = (5437097/1000000) by norm_num] at d2
  have s2 := d2.trans h2.2
  have e3 : exp (347/100) ≤ (4017093/125000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h3 := log_cell (4142093/125000) (4142093/4000000) (5) (3500641/1000000) (875161/250000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d3 := log_le_log (show 0 < 1 + exp (347/100) by positivity)
    (add_le_add_right e3 1)
  rw [show (1 : ℝ) + (4017093/125000) = (4142093/125000) by norm_num] at d3
  have s3 := d3.trans h3.2
  have hG := log_cell (249/160) (249/160) (0) (221139/500000) (442281/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have hA := log_cell 885 (885/512) (9) (3392793/500000) (6785589/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  apply uniform_witness_of_cells
  · exact s0.trans (by norm_num)
  · exact s1.trans (by norm_num)
  · exact s2.trans (by norm_num)
  · exact s3.trans (by norm_num)
  · norm_num
    linarith only [hG.2]
  · exact BW1Bounds.exp_lower (by norm_num) (by exp_num)
  · exact BW1Bounds.exp_lower (by norm_num) (by exp_num)
  · exact BW1Bounds.exp_lower (by norm_num) (by exp_num)
  · exact (by norm_num : (6785/1000 : ℝ) ≤ 3392793/500000).trans hA.1

/-- The upper-minus-lower band height is strictly increasing on the whole
deformation interval. Its zero is unique if it exists. -/
theorem height_difference_strict :
    StrictMonoOn (fun r ↦ bandHeight rightBand r - bandHeight leftBand r)
      (Icc (599/100 : ℝ) (602/100)) := by
  apply height_difference_increases
  · have e0 : exp (-9/2) ≤ (1111/100000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    have h0 := log_cell (101111/100000) (101111/100000) (0) (11047/1000000) (221/20000)
      (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have d0 := log_le_log (show 0 < 1 + exp (-9/2) by positivity)
      (add_le_add_right e0 1)
    rw [show (1 : ℝ) + (1111/100000) = (101111/100000) by norm_num] at d0
    have s0 := d0.trans h0.2
    have e1 : exp (3/5) ≤ (45553/25000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    have h1 := log_cell (70553/25000) (70553/50000) (1) (1037487/1000000) (103749/100000)
      (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have d1 := log_le_log (show 0 < 1 + exp (3/5) by positivity)
      (add_le_add_right e1 1)
    rw [show (1 : ℝ) + (45553/25000) = (70553/25000) by norm_num] at d1
    have s1 := d1.trans h1.2
    have e2 : exp (38/25) ≤ (4572227/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    have h2 := log_cell (5572227/1000000) (5572227/4000000) (2) (1717793/1000000) (429449/250000)
      (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have d2 := log_le_log (show 0 < 1 + exp (38/25) by positivity)
      (add_le_add_right e2 1)
    rw [show (1 : ℝ) + (4572227/1000000) = (5572227/1000000) by norm_num] at d2
    have s2 := d2.trans h2.2
    have e3 : exp (7/2) ≤ (33115453/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    have h3 := log_cell (34115453/1000000) (34115453/32000000) (5) (3529749/1000000) (441219/125000)
      (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have d3 := log_le_log (show 0 < 1 + exp (7/2) by positivity)
      (add_le_add_right e3 1)
    rw [show (1 : ℝ) + (33115453/1000000) = (34115453/1000000) by norm_num] at d3
    have s3 := d3.trans h3.2
    apply lower_band_mean_of_cells
    all_goals
      norm_num [BurrHeld.softplus] at s0 s1 s2 s3 ⊢
      linarith only [s0,s1,s2,s3]
  · exact (by norm_num : (4 : ℝ) < 41/10).trans_le
      (BW1Bounds.exp_lower (by norm_num) (by exp_num))


end UnivariateML.BW1HeldCells

end
