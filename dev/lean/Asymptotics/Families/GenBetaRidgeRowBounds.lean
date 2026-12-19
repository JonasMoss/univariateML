module

public import Asymptotics.Families.GenBetaRidgeRowMoment
public import Asymptotics.Families.GenBetaRidgeCovariance
public import Asymptotics.Families.GenBetaRidgeCentral
public import Asymptotics.Families.GenBetaRidgeGaussian

set_option linter.style.header false

/-! # Uniform moment costs for the finite grid comparison

The central power bounds control the covariance error at the low end
and the third moment at the high end. Include the bulk as a separate
index, with target variance one and zero target covariance with the scan.

## Deviations

The bounds are for one observation before division by the square root
of the sample size. No size restriction is imposed on the grid.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

local notation "Q" => expMeasure 1
variable {n : ℕ} {a b : ℝ}

def Valid (n : ℕ) (a : ℝ) : Prop := a = 0 ∨ a ∈ powers n

theorem row_zero : row 0 = fun y ↦ 1 - y := by
  ext y
  simp [row]

theorem row_ne_zero (ha : a ≠ 0) : row a = scoreOne a := by
  ext y
  simp [row, ha]

theorem row_measurable (a : ℝ) : Measurable (row a) := by
  by_cases h : a = 0
  · rw [h, row_zero]
    fun_prop
  · rw [row_ne_zero h]
    exact scoreOne_measurable a

theorem row_memLp (ha : Valid n a) : MemLp (row a) 3 Q := by
  rcases ha with rfl | ha
  · rw [row_zero]
    exact bulkOne_memLp_three
  · rw [row_ne_zero (power_pos ha).ne']
    exact scoreOne_memLp_three (power_pos ha)

theorem row_mean (ha : Valid n a) : (∫ y, row a y ∂Q) = 0 := by
  rcases ha with rfl | ha
  · simpa only [row, ↓reduceIte] using bulkOne_centered
  · simpa only [row, (power_pos ha).ne', ↓reduceIte] using scoreOne_centered (power_pos ha)

theorem power_scales :
    ∀ᶠ n : ℕ in atTop, 1 ≤ (log n)^5 ∧ 1 ≤ sqrt n / (log n)^5 ∧
      ∀ a ∈ powers n, 1 ≤ a ∧ (log n)^5 ≤ sqrt a ∧ sqrt a ≤ sqrt n / (log n)^5 := by
  have ht := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [central_window info_pos, ht.eventually (eventually_ge_atTop 1),
    eventually_gt_atTop (0 : ℕ)] with n hw hl hn
  change 1 ≤ log n at hl
  have hp := one_pos.trans_le hl
  have he : exp (10 * log (log n)) = (log n)^10 := by
    simpa using (exp_nat_mul (log (log n)) 10).trans (congrArg (· ^ 10) (exp_log hp))
  have h₀ : 1 ≤ (log n)^5 := one_le_pow₀ hl
  have hb : ∀ a ∈ powers n, 1 ≤ a ∧ (log n)^5 ≤ sqrt a ∧ sqrt a ≤ sqrt n / (log n)^5 := by
    rintro _ ⟨t, ht', rfl⟩
    have hlow := exp_le_exp.mpr ht'.1
    have hhigh := exp_le_exp.mpr ht'.2
    rw [he] at hlow
    rw [exp_sub, exp_log (Nat.cast_pos.mpr hn), he] at hhigh
    refine ⟨(one_le_pow₀ hl).trans hlow, le_sqrt_of_sq_le ?_, ?_⟩
    · rw [← pow_mul]
      exact hlow
    · rw [le_div_iff₀ (by positivity)]
      apply le_sqrt_of_sq_le
      rw [mul_pow, sq_sqrt (exp_pos _).le, ← pow_mul]
      exact (le_div_iff₀ (by positivity)).mp hhigh
  obtain ⟨a, ha⟩ := hw.1.image exp
  exact ⟨h₀,h₀.trans ((hb a ha).2.1.trans (hb a ha).2.2),hb⟩

private theorem cov_bound :
    ∃ C > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ a b : ℝ, Valid n a → Valid n b →
      |(∫ y, row a y * row b y ∂Q) - targetCov a b| ≤ C / (log n)^5 := by
  obtain ⟨K,hK,hbulk⟩ := scoreOne_bulk
  refine ⟨max K 3, by positivity, ?_⟩
  filter_upwards [power_scales] with n hn a b ha hb
  have hl := one_pos.trans_le hn.1
  have h (x : ℝ) (hx : x ∈ powers n) :
      |∫ y, (1 - y) * scoreOne x y ∂Q| ≤ max K 3 / (log n)^5 := by
    have hh := hn.2.2 x hx
    exact (hbulk _ hh.1).trans
      (div_le_div₀ (by positivity) (le_max_left _ _) hl hh.2.1)
  rcases ha with rfl | ha <;> rcases hb with rfl | hb
  · simp only [row_zero, ← sq, bulkOne_second, targetCov, ↓reduceIte, sub_self, abs_zero]
    positivity
  · simpa only [row_zero, row_ne_zero (power_pos hb).ne', targetCov, (power_pos hb).ne',
      ↓reduceIte, sub_zero] using h b hb
  · simpa only [row_zero, row_ne_zero (power_pos ha).ne', targetCov, (power_pos ha).ne',
      ↓reduceIte, sub_zero, mul_comm] using h a ha
  · have hap := power_pos ha
    have hbp := power_pos hb
    have hg (x : ℝ) (hx : x ∈ powers n) : (log n)^5 ≤ x := by
      have hr := hn.2.2 x hx
      exact hr.2.1.trans (sqrt_le_iff.mpr ⟨zero_le_one.trans hr.1,
        le_self_pow₀ hr.1 (by decide)⟩)
    have hm := le_min (hg a ha) (hg b hb)
    have hu : (log n)^5 ≤ 2 * min a b := by linarith
    simp only [row_ne_zero hap.ne', row_ne_zero hbp.ne', targetCov, hap.ne', hbp.ne',
      ↓reduceIte]
    exact (score_covariance hap hbp).trans (div_le_div₀ (by positivity) (le_max_right _ _) hl hu)

private theorem third_bound :
    ∃ C > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ a : ℝ, Valid n a →
      (∫ y, |row a y| ^ 3 ∂Q) + (∫ y, |y| ^ 3 ∂gaussianReal 0 1) ≤
        C * sqrt n / (log n)^5 := by
  let B := ∫ y, |1 - y| ^ 3 ∂Q
  let G := ∫ y, |y| ^ 3 ∂gaussianReal 0 1
  have hB : 0 ≤ B := integral_nonneg fun _ ↦ by positivity
  have hG : 0 ≤ G := integral_nonneg fun _ ↦ by positivity
  obtain ⟨K,hK,h⟩ := scoreOne_third
  refine ⟨max B K + G, by positivity, ?_⟩
  filter_upwards [power_scales] with n hn a ha
  rw [mul_div_assoc, add_mul]
  refine add_le_add ?_ (le_mul_of_one_le_right hG hn.2.1)
  rcases ha with rfl | ha
  · rw [row_zero]
    exact (le_max_left B K).trans (le_mul_of_one_le_right (by positivity) hn.2.1)
  · rw [row_ne_zero (power_pos ha).ne']
    have hp := hn.2.2 a ha
    exact (h _ hp.1).trans (mul_le_mul (le_max_right _ _) hp.2.2 (sqrt_nonneg _) (by positivity))

theorem row_bounds :
    ∃ K > (0 : ℝ), ∀ᶠ n : ℕ in atTop,
      (∀ a b : ℝ, Valid n a → Valid n b →
        |(∫ y, row a y * row b y ∂Q) - targetCov a b| ≤ K / (log n)^5) ∧
      ∀ a : ℝ, Valid n a →
        (∫ y, |row a y| ^ 3 ∂Q) + (∫ y, |y| ^ 3 ∂gaussianReal 0 1) ≤
          K * sqrt n / (log n)^5 := by
  obtain ⟨C,hC,h₂⟩ := cov_bound
  obtain ⟨D,hD,h₃⟩ := third_bound
  refine ⟨max C D, by positivity, ?_⟩
  filter_upwards [power_scales, h₂, h₃] with n hn hc hd
  have hl := zero_le_one.trans hn.1
  refine ⟨fun a b ha hb ↦ (hc a b ha hb).trans ?_, fun a ha ↦ (hd a ha).trans ?_⟩
  · exact div_le_div_of_nonneg_right (le_max_left _ _) hl
  · exact div_le_div_of_nonneg_right
      (mul_le_mul_of_nonneg_right (le_max_right _ _) (sqrt_nonneg _)) hl

end
end Asymptotics.GenBetaRidge
end
