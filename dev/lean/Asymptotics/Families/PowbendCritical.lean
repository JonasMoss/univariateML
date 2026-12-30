module

public import Asymptotics.Families.PowbendRates

set_option linter.style.header false

/-!
# Logarithmic rate at the critical exponent

At exponent three the truncated second moment dominates a harmonic
sum. The resulting Hellinger bound yields tightness of the estimated
cutoff multiplied by the square root of n log n.

## Deviations

The exponent is fixed at three. Tightness at this scale does not
identify the limiting distribution.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Heavy

noncomputable section

theorem critical_Z : 0 < Z (3, 0) := Z_pos (Boundary.valid (by norm_num) le_rfl)

theorem slope_moment (k : ℕ) : slope k ≤ 8 * Z (3, 0) * moment 3 (k+1) := by
  refine (slope_le k).trans ?_
  have h := rank_pos k
  have h' := rank_pos (k+1)
  have hh : rank (k+1) ≤ 2 * rank k := by
    rw [rank_step]
    have hr : 1 ≤ rank k := by unfold rank; exact_mod_cast Nat.succ_pos k
    linarith
  have he : p 3 (k+1) = (rank (k+1) ^ 3)⁻¹ / Z (3, 0) := by
    rw [pmass_formula (by norm_num : (1:ℝ)<3), rpow_ofNat, inv_pow]
  rw [moment, he]
  change _ ≤ 8 * Z (3, 0) * ((rank (k+1) ^ 3)⁻¹ / Z (3, 0) * rank k ^ 2)
  have := critical_Z
  field_simp
  linarith [pow_le_pow_left₀ h'.le hh 3]

theorem harmonic (N : ℕ) :
    log (rank N) ≤ 8 * Z (3, 0) * ∑ k ∈ Finset.range (N+1), moment 3 k := by
  have h := Finset.sum_le_sum (s := Finset.range N) (fun k _ ↦ slope_moment k)
  unfold UnivariateML.Powbend.slope at h
  rw [Finset.sum_range_sub (fun k ↦ log (rank k)), ← Finset.mul_sum,
    show rank 0 = 1 by norm_num [rank], log_one, sub_zero] at h
  rw [Finset.sum_range_succ', show moment 3 0 = 0 by simp [moment], add_zero]
  exact h

def criticalCost := 8 * Z (3, 0) * (64 * ((p 3 0)⁻¹ + 1))

theorem critical_pos : 0 < criticalCost := by
  unfold criticalCost
  have hp := p_pos 3 0
  have hz := critical_Z
  positivity

theorem logarithmic {t : ℝ} (ht : 0 < t) :
    t ^ 2 * log (1/t) ≤ criticalCost * (1 - A 3 t) := by
  let N := ⌊1/t⌋₊
  have hn : (N:ℝ) ≤ 1/t := Nat.floor_le (by positivity)
  have hr : 1/t ≤ rank N := by
    rw [rank, Nat.cast_add, Nat.cast_one]
    exact (Nat.lt_floor_add_one _).le
  have he := truncated (by norm_num : (1:ℝ)<3) ht.le (Finset.range (N+1)) (by
    intro k hk
    have hk' : (k:ℝ) ≤ N := by exact_mod_cast Nat.le_of_lt_succ (Finset.mem_range.mp hk)
    linarith [(le_div_iff₀ ht).mp (hk'.trans hn)])
  refine le_trans (mul_le_mul_of_nonneg_left
    ((log_le_log (by positivity) hr).trans (harmonic N)) (sq_nonneg t)) ?_
  unfold criticalCost
  rw [mul_left_comm, mul_assoc (8 * Z (3, 0))]
  exact mul_le_mul_of_nonneg_left he (mul_nonneg (by norm_num) critical_Z.le)

open Boundary

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def criticalScale (n : ℕ) := sqrt ((n:ℝ) * log (n:ℝ))

theorem critical_tail (sample : IIDSample P (law (3, 0))) {R : ℝ} (hR : 0 < R) :
    ∀ᶠ n in atTop, P {ω | R < ‖criticalScale n * estimate 3 (data sample n ω)‖} ≤
      ENNReal.ofReal (exp (-(R ^ 2 / (4 * criticalCost)))) := by
  have hl : Tendsto (fun n : ℕ ↦ log (n:ℝ)) atTop atTop :=
    tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ), hl.eventually (eventually_ge_atTop 1),
    hl.eventually (eventually_ge_atTop (4 * log R))] with n hn hl1 hlR
  have hl0 : 0 < log (n:ℝ) := by linarith
  have hn' : 0 < (n:ℝ) := by positivity
  have hsc : 0 < criticalScale n := by unfold criticalScale; positivity
  let t := R / criticalScale n
  have ht : 0 < t := div_pos hR hsc
  have hb : log (n:ℝ) / 4 ≤ log (1/t) := by
    rw [one_div, show t = R / criticalScale n by rfl, inv_div, log_div hsc.ne' hR.ne',
      criticalScale, log_sqrt (by positivity),
      log_mul hn'.ne' hl0.ne']
    linarith [log_nonneg hl1]
  have hsq : R ^ 2 = (n:ℝ) * t^2 * log (n:ℝ) := by
    unfold t criticalScale
    rw [div_pow, sq_sqrt (by positivity)]
    field_simp
  refine (threshold_scaled sample (by norm_num) hR hsc hn).trans ?_
  refine ENNReal.ofReal_le_ofReal (exp_le_exp.mpr ?_)
  rw [neg_mul, neg_le_neg_iff, div_le_iff₀ (mul_pos (by norm_num) critical_pos), hsq]
  change _ ≤ (n:ℝ) * (1 - A 3 t) * (4 * criticalCost)
  have h := (mul_le_mul_of_nonneg_left hb (sq_nonneg t)).trans (logarithmic ht)
  linarith [mul_le_mul_of_nonneg_left h hn'.le]

theorem critical_rate (sample : IIDSample P (law (3, 0))) :
    BoundedInProbability P
      (fun n ω ↦ criticalScale n * estimate 3 (data sample n ω)) := by
  intro η hη
  have ht : Tendsto (fun R : ℝ ↦ ENNReal.ofReal (exp (-(R^2 / (4 * criticalCost))))) atTop
      (𝓝 0) := by
    have h := (tendsto_pow_atTop (by norm_num : (2:ℕ) ≠ 0) (α := ℝ)).atTop_div_const
      (mul_pos (by norm_num : (0:ℝ) < 4) critical_pos)
    simpa using ENNReal.tendsto_ofReal (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp h))
  obtain ⟨R, hR, h⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Iio_mem_nhds hη))).exists
  exact ⟨R, hR.le, (critical_tail sample hR).mono fun _ hr ↦ lt_of_le_of_lt hr h⟩

end
end Asymptotics.Powbend.Heavy

end
