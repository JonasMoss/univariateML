module

public import Asymptotics.Families.GenBetaRidgeScale
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # A central scan window with vanishing likelihood error

Removing ten log-log units at either end of the log-power scan leaves
room for both score scales and their ratio. The approximation error
vanishes even on a box whose scaled radius grows like log log n.

## Deviations

The central window omits the two ends. Its scale bounds require strictly
positive transverse information.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def window (n : ℕ) : Set ℝ :=
  Icc (10 * log (log n)) (log n - 10 * log (log n))

def radius (n : ℕ) := log (log n)

def small (n : ℕ) := 1 / (log n)^4

theorem radius_atTop : Tendsto radius atTop atTop :=
  tendsto_log_atTop.comp (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)

private theorem radius_power_zero {k : ℕ} (hk : k ≤ 3) :
    Tendsto (fun n ↦ radius n ^ k * small n) atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    hlog.inv_tendsto_atTop ?_ ?_
  · filter_upwards [radius_atTop.eventually (eventually_ge_atTop 0)] with n hn
    unfold small
    positivity
  filter_upwards [radius_atTop.eventually (eventually_ge_atTop 1),
    hlog.eventually (eventually_gt_atTop 0)] with n hn hn'
  change 0 < log n at hn'
  change radius n ^ k * (1 / (log n)^4) ≤ (log n)⁻¹
  have hl : radius n ≤ log n := (log_le_sub_one_of_pos hn').trans (by linarith)
  calc
    _ ≤ log n ^ 3 * (1 / (log n)^4) := by
      exact mul_le_mul_of_nonneg_right ((pow_le_pow_right₀ hn hk).trans
        (pow_le_pow_left₀ (zero_le_one.trans hn) hl 3)) (by positivity)
    _ = _ := by field_simp

theorem tolerance_zero (C : ℝ) :
    Tendsto (fun n ↦ tolerance C (radius n) (small n)) atTop (𝓝 0) := by
  simpa only [tolerance, mul_assoc, mul_zero] using
    (radius_power_zero (k := 3) le_rfl).const_mul (2 + 3 * C / info)

private theorem central_of_bounds {n : ℕ} {L a : ℝ} (hn : 0 < n) (hL : 1 ≤ L)
    (hi : 0 < info) (hlo : 1 ≤ L ^ 2 * info) (hhi : info ≤ L ^ 2)
    (ha : L ^ 10 ≤ a) (ha' : a ≤ n / L ^ 10) : Central n a (1 / L ^ 4) := by
  have hL' := zero_lt_one.trans_le hL
  have ho : 1 ≤ a := (one_le_pow₀ hL).trans ha
  have hap := zero_lt_one.trans_le ho
  have hna := (le_div_iff₀ (by positivity : 0 < L ^ 10)).mp ha'
  have hnL : L ^ 10 ≤ (n : ℝ) :=
    (le_mul_of_one_le_left (by positivity) ho).trans hna
  have he : L ^ 8 ≤ (n : ℝ) * info / a := by
    rw [le_div_iff₀ hap]
    have hx := mul_le_mul_of_nonneg_left hlo (show 0 ≤ L ^ 8 * a by positivity)
    linarith only [hx, mul_le_mul_of_nonneg_right hna hi.le]
  have hg : info * L ^ 8 ≤ a := by
    refine le_trans ?_ ha
    linarith only [mul_le_mul_of_nonneg_right hhi (show 0 ≤ L ^ 8 by positivity)]
  refine ⟨hn, ho, by positivity, one_div_le_one_div_of_le (by positivity)
    ((pow_le_pow_right₀ hL (show 4 ≤ 10 by decide)).trans ha), ?_, ?_, ?_⟩
  · rw [one_div, inv_mul_eq_div, one_le_div (by positivity)]
    exact le_sqrt_of_sq_le (by
      rw [← pow_mul]
      exact (pow_le_pow_right₀ hL (show 4 * 2 ≤ 10 by decide)).trans hnL)
  · rw [one_div, inv_mul_eq_div, one_le_div (by positivity)]
    exact le_sqrt_of_sq_le (by rw [← pow_mul]; exact he)
  rw [sqrt_le_iff]
  refine ⟨by positivity, ?_⟩
  rw [mul_pow, sq_sqrt (by positivity), div_pow, one_pow, ← pow_mul]
  field_simp
  exact hg

private theorem window_nonempty : ∀ᶠ n : ℕ in atTop, (window n).Nonempty := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n : ℕ ↦ log (log n) / log n) atTop (𝓝 0) := by
    simpa only [Function.comp_def, Real.rpow_one] using
      (isLittleO_log_rpow_atTop (show (0 : ℝ) < 1 by norm_num)).tendsto_div_nhds_zero.comp hlog
  filter_upwards [hlog.eventually (eventually_gt_atTop 0),
    ht.eventually (gt_mem_nhds (show (0 : ℝ) < 1 / 20 by norm_num))] with n hp h
  change 0 < log n at hp
  exact nonempty_Icc.mpr (by linarith [(div_lt_iff₀ hp).mp h])

theorem central_window (hi : 0 < info) :
    ∀ᶠ n : ℕ in atTop, (window n).Nonempty ∧ 1 ≤ radius n ∧ radius n * small n ≤ 1 / 2 ∧
      ∀ t ∈ window n, Central n (exp t) (small n) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have hsq := (tendsto_pow_atTop (show 2 ≠ 0 by decide)).comp hlog
  have hs : Tendsto (fun n ↦ radius n * small n) atTop (𝓝 0) := by
    simpa only [pow_one] using radius_power_zero (k := 1) (by decide)
  filter_upwards [window_nonempty, radius_atTop.eventually (eventually_ge_atTop 1),
    hs.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num)),
    eventually_gt_atTop (0 : ℕ), hlog.eventually (eventually_ge_atTop 1),
    hsq.eventually (eventually_ge_atTop info),
    hsq.eventually (eventually_ge_atTop (1 / info))] with n hn hr hb hn' hl hu hd
  refine ⟨hn, hr, hb, fun t ht ↦ ?_⟩
  change 1 ≤ log n at hl
  have he : exp (10 * log (log n)) = (log n)^10 := by
    simpa using (exp_nat_mul (log (log n)) 10).trans
      (congrArg (fun x : ℝ ↦ x ^ 10) (exp_log (zero_lt_one.trans_le hl)))
  refine central_of_bounds hn' hl hi ((div_le_iff₀ hi).mp hd) hu ?_ ?_
  · rw [← he]
    exact exp_le_exp.mpr ht.1
  have hx := exp_le_exp.mpr ht.2
  rwa [exp_sub, he, exp_log (Nat.cast_pos.mpr hn')] at hx

end
end Asymptotics.GenBetaRidge
end
