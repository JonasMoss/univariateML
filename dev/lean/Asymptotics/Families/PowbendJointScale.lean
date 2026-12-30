module

public import Asymptotics.Families.PowbendJointRates

set_option linter.style.header false

/-!
# Joint cutoff rates at a heavy-tailed truth

The polynomial and logarithmic Hellinger bounds remain strong enough
when the exponent is free. They give tightness at n raised to the power
1/(s−1) below three, and at the square root of n log n at three.

## Deviations

The rates are upper bounds in probability. A nondegenerate limit law at
these scales is not proved.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

open Heavy

theorem power_separation (hs : 1 < s) {R : ℝ} (hR : 0 < R) :
    ∀ᶠ n in atTop, 0 < scale s n ∧
      R ^ (s - 1) / cost s ≤ (n : ℝ) * (1 - A s (R / scale s n)) := by
  have hl : Tendsto (fun n ↦ R / scale s n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (scale_limit hs)
  filter_upwards [eventually_gt_atTop (0:ℕ), hl.eventually (Iic_mem_nhds (by norm_num :
    (0:ℝ) < 1/2))] with n hn hr
  have hsc : 0 < scale s n := by unfold scale; positivity
  refine ⟨hsc, ?_⟩
  have h := mul_le_mul_of_nonneg_left (polynomial hs (div_pos hR hsc) hr) (Nat.cast_nonneg n)
  rw [div_rpow hR.le hsc.le, scale_pow hs] at h
  refine le_trans (le_of_eq ?_) h
  rw [← mul_div_assoc, mul_div_cancel₀ _ (by positivity : (n:ℝ) ≠ 0)]

theorem critical_separation {R : ℝ} (hR : 0 < R) :
    ∀ᶠ n in atTop, 0 < criticalScale n ∧
      R ^ 2 / (4 * criticalCost) ≤ (n : ℝ) * (1 - A 3 (R / criticalScale n)) := by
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
      criticalScale, log_sqrt (by positivity), log_mul hn'.ne' hl0.ne']
    linarith [log_nonneg hl1]
  have hsq : R ^ 2 = (n:ℝ) * t^2 * log (n:ℝ) := by
    unfold t criticalScale
    rw [div_pow, sq_sqrt (by positivity)]
    field_simp
  refine ⟨hsc, ?_⟩
  rw [div_le_iff₀ (mul_pos (by norm_num) critical_pos), hsq]
  change _ ≤ (n:ℝ) * (1 - A 3 t) * (4 * criticalCost)
  have h := (mul_le_mul_of_nonneg_left hb (sq_nonneg t)).trans (logarithmic ht)
  linarith [mul_le_mul_of_nonneg_left h hn'.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint_power_rate (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)
    (hs : 1 < s) (hu : s < 3) (hm : MaximizesInProbability sample logMass domain m) :
    BoundedInProbability P (fun n ω ↦ scale s n * (m.estimate n ω).2) := by
  obtain ⟨c⟩ := has_control hs hu.le
  exact c.rate sample m hm (scale s) (fun R ↦ R ^ (s-1) / cost s)
    ((tendsto_rpow_atTop (sub_pos.mpr hs)).atTop_div_const (cost_pos hs))
    (fun _ hR ↦ power_separation hs hR)

theorem joint_critical_rate (sample : IIDSample P (law (3, 0))) (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability sample logMass domain m) :
    BoundedInProbability P (fun n ω ↦ criticalScale n * (m.estimate n ω).2) := by
  obtain ⟨c⟩ := has_control (by norm_num : (1:ℝ) < 3) le_rfl
  exact c.rate sample m hm criticalScale (fun R ↦ R ^ 2 / (4 * criticalCost))
    ((tendsto_pow_atTop (by norm_num : (2:ℕ) ≠ 0) (α := ℝ)).atTop_div_const
      (mul_pos (by norm_num : (0:ℝ) < 4) critical_pos))
    (fun _ hR ↦ critical_separation hR)

/-- Contact vanishes when the true exponent is below two. In fact,
on a nonempty sample no exact maximizing pair can have cutoff zero
and exponent at most two. -/
theorem joint_no_contact (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)
    (hs : 1 < s) (hu : s < 2) (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 ≤ 0}) atTop (𝓝 0) := by
  apply sieve sample m hs hm
  intro _ _
  refine ⟨min (s-1) (2-s), by positivity, fun _ ↦ ∅, by simp, ?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  intro ω hq hw hmax _ _ hw'
  have hz := le_antisymm (show (m.estimate n ω).2 ≤ 0 from hw') hw
  obtain ⟨hl, hr⟩ := lt_min_iff.mp hq
  have h1 : 1 < (m.estimate n ω).1 := by linarith [(abs_lt.mp hl).1]
  have h2 : (m.estimate n ω).1 < 2 := by linarith [(abs_lt.mp hr).2]
  have he : m.estimate n ω = ((m.estimate n ω).1, 0) := Prod.ext rfl hz
  rw [he] at hmax
  exact h2.not_gt (Boundary.contact_requires_finite_mean h1 (data sample n ω) hn
    (fun u h ↦ hmax (Boundary.valid h1 h)))

end
end Asymptotics.Powbend.Singular

end
