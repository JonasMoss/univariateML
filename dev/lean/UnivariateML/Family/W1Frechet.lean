module

public import UnivariateML.Family.Frechet
public import UnivariateML.Generic.W1Bounds
import Mathlib.Tactic

/-!
# Held-scale Fréchet witness bounds

The large-shape exclusion below is one part of the crossing certificate
for three zeros, four observations at one twentieth, and one outlier.
The compact-window endpoint and separator comparisons are completed in
`CX1Frechet.held_sigma_crossing`. The number of winners within each band is
not determined there.
-/

@[expose] public section

namespace UnivariateML.W1Frechet

open Real

private theorem log_two_bounds : (2 : ℝ) / 3 ≤ log 2 ∧ log 2 ≤ 7 / 10 := by
  have hlo := le_log_one_add_of_nonneg (show (0 : ℝ) ≤ 1 by norm_num)
  have hhi := W1Bounds.log_mem_Icc (show (1 : ℝ) ≤ 2 by norm_num) 3
  constructor
  · norm_num at hlo ⊢
    exact hlo
  · have h := hhi.2
    norm_num [Finset.sum_range_succ] at h ⊢
    linarith

private theorem log_mul_power_two {x : ℝ} (hx : 0 < x) (n : ℕ) :
    log (x * 2 ^ n) = log x + n * log 2 := by
  rw [log_mul hx.ne' (by positivity), log_pow]

private theorem log_constants : 7 / 2 < log 39 ∧ log 11 < 5 / 2 ∧ log 41 < 4 := by
  have h39 := log_mul_power_two (show 0 < (39 : ℝ) / 32 by norm_num) 5
  have h11 := log_mul_power_two (show 0 < (11 : ℝ) / 8 by norm_num) 3
  have h41 := log_mul_power_two (show 0 < (41 : ℝ) / 32 by norm_num) 5
  norm_num at h39 h11 h41
  have hlo := le_log_one_add_of_nonneg (show (0 : ℝ) ≤ 7 / 32 by norm_num)
  have h11hi := log_le_sub_one_of_pos (show 0 < (11 : ℝ) / 8 by norm_num)
  have h41hi := log_le_sub_one_of_pos (show 0 < (41 : ℝ) / 32 by norm_num)
  norm_num at hlo h11hi h41hi
  obtain ⟨hlo2, hhi2⟩ := log_two_bounds
  exact ⟨by linarith, by linarith, by linarith⟩

private theorem density_bound {k x : ℝ} (hk : 1 ≤ k) (hx : 0 < x) :
    Frechet.logDensity k 1 x ≤ log (k + 1) := by
  have hk0 : 0 < k := by linarith
  let c := 1 + 1 / k
  have hc0 : 0 < c := by dsimp [c]; positivity
  have hc2 : c ≤ 2 := by
    dsimp [c]
    linarith [(div_le_one hk0).mpr hk]
  have hc1 : 1 ≤ c := by dsimp [c]; linarith [one_div_pos.mpr hk0]
  let y := x ^ (-k)
  have hy : 0 < y := rpow_pos_of_pos hx _
  have ht := log_le_sub_one_of_pos (div_pos hy hc0)
  rw [log_div hy.ne' hc0.ne'] at ht
  have hopt : c * log y - y ≤ c * log c - c := by
    have h := mul_le_mul_of_nonneg_left ht hc0.le
    have hcancel : c * (y / c) = y := by field_simp
    linarith [show c * (y / c - 1) = y - c by rw [mul_sub, hcancel, mul_one]]
  have hlogy : log y = -k * log x := by
    dsimp [y]
    rw [rpow_def_of_pos hx, log_exp, mul_comm]
  have hcK : k * c = k + 1 := by dsimp [c]; field_simp
  have hlogK : log (k + 1) = log k + log c := by
    rw [← hcK, log_mul hk0.ne' hc0.ne']
  have hcut : c * log c - c ≤ log c := by
    have h := mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hc0) (sub_nonneg.mpr hc1)
    nlinarith [mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hc1) (sub_nonpos.mpr hc2)]
  simp only [Frechet.logDensity, log_one, sub_zero, div_one]
  change log k - (1 + k) * log x - y ≤ _
  rw [hlogK]
  nlinarith [show c * log y = -(1 + k) * log x by
    rw [hlogy, ← mul_assoc, mul_neg, mul_comm c k, hcK, add_comm k 1]]

/-- The exact held-scale Fréchet sample used by the crossing construction. -/
noncomputable def sample (r : ℝ) (i : Fin 8) : ℝ :=
  if i.val < 3 then 0 else if i.val < 7 then 1 / 20 else r

/-- Uniform tail exclusion for the written outlier bracket. At every
shape at least ten, every feasible location loses to shape one and
physical location minus one, at held scale one. -/
theorem held_sigma_tail {r k d : ℝ} (hr : r ∈ Set.Icc 39 40) (hk : 10 ≤ k)
    (hd : 0 < d) :
    Frechet.logLik (sample r) k d 1 < Frechet.logLik (sample r) 1 1 1 := by
  obtain ⟨h39, h11, h41⟩ := log_constants
  have hk1 : 1 ≤ k := by linarith
  have hk0 : 0 < k := by linarith
  have hout : Frechet.logDensity k 1 (r + d) ≤ log (k + 1) - (1 + k) * (7 / 2) := by
    have hlog : 7 / 2 ≤ log (r + d) :=
      h39.le.trans (log_le_log (by norm_num) (by linarith [hr.1]))
    have hpk := rpow_nonneg (by linarith [hr.1] : 0 ≤ r + d) (-k)
    have hlk := log_le_log hk0 (show k ≤ k + 1 by linarith)
    simp only [Frechet.logDensity, log_one, sub_zero, div_one]
    linarith [mul_le_mul_of_nonneg_left hlog (show 0 ≤ 1 + k by linarith)]
  have hsum : Frechet.logLik (sample r) k d 1 ≤
      8 * log (k + 1) - (1 + k) * (7 / 2) := by
    have h0 := density_bound hk1 hd
    have hm := density_bound hk1 (show 0 < 1 / 20 + d by positivity)
    simp [Frechet.logLik, Fin.sum_univ_succ, sample]
    linarith
  have hlog := log_le_sub_one_of_pos (show 0 < (k + 1) / 11 by positivity)
  rw [log_div (by positivity) (by norm_num)] at hlog
  have htail : Frechet.logLik (sample r) k d 1 < -17 := by linarith
  have hmidlog := log_le_sub_one_of_pos (show 0 < (21 : ℝ) / 20 by norm_num)
  have hlastlog := log_le_log (show 0 < r + 1 by linarith [hr.1])
    (show r + 1 ≤ 41 by linarith [hr.2])
  have hlastinv : (r + 1)⁻¹ ≤ 1 :=
    inv_le_one_of_one_le₀ (show 1 ≤ r + 1 by linarith [hr.1])
  have hwit : -17 ≤ Frechet.logLik (sample r) 1 1 1 := by
    norm_num [Frechet.logLik, Fin.sum_univ_succ, sample, Frechet.logDensity, rpow_neg_one]
    norm_num at hmidlog
    linarith
  exact htail.trans_le hwit

end UnivariateML.W1Frechet

end
