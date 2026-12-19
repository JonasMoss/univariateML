module

public import Asymptotics.Families.GenBetaRidgeScanMoment
public import Asymptotics.Families.GenBetaRidgeCenteredIncrement
import Mathlib.Probability.Moments.Variance

set_option linter.style.header false

/-! # Fourth moments of log power increments of the scan

The normalized increment has a fourth moment proportional to the lower
power times the fourth power of the log distance. The second moment is
uniform after division by the square of the log distance. Independence
then gives a uniform fourth moment bound for the scan increment.

## Deviations

The log distance is at most one. The powers are ordered and the lower
power is no greater than the sample size.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge

variable {a b : ℝ}

theorem normalized_increment_fourth (ha : 0 < a) (hab : a ≤ b) (h : log b - log a ≤ 1) :
    (∫ y, (√b * kernel (b*y) - √a * kernel (a*y)) ^ 4 ∂expMeasure 1) ≤
      162 * (∫ x in Ioi (0:ℝ), kernel x ^ 4) * a * (log b - log a)^4 := by
  have hi := integrable_pow_of_mem_interior_integrableExpSet
    (kernel_exp_interior (half_pos ha)) 4
  have hs : √a ^ 4 = a^2 := by rw [show 4 = 2 * 2 from rfl, pow_mul, sq_sqrt ha.le]
  calc
    _ ≤ ∫ y, (3 * √a * (log b - log a))^4 * kernel (a/2*y)^4 ∂expMeasure 1 := by
      refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity) (hi.const_mul _) ?_
      filter_upwards [ae_pos_expMeasure 1] with y hy
      have hp := pow_le_pow_left₀ (abs_nonneg _) (normalized_increment ha hab hy h) 4
      rw [Even.pow_abs (by decide : Even (4:ℕ)), mul_pow,
        Even.pow_abs (by decide : Even (4:ℕ))] at hp
      rw [div_mul_eq_mul_div]
      exact hp
    _ ≤ (3 * √a * (log b - log a))^4 * ((∫ x in Ioi (0:ℝ), kernel x ^ 4) / (a/2)) := by
      rw [integral_const_mul]
      exact mul_le_mul_of_nonneg_left (kernel_raw_fourth (half_pos ha)) (by positivity)
    _ = _ := by rw [mul_pow, mul_pow, hs]; field_simp; ring

private theorem scan_as_sum {n : ℕ} (x : Fin n → ℝ) (a : ℝ) :
    scan x a = (∑ i, √a * (kernel (a*x i) + center (1/a))) / √(n * info) := by
  have hi := info_pos
  rw [scan, shapeSum, sqrt_div (by positivity), div_div_eq_mul_div,
    ← Finset.mul_sum, mul_comm _ (√a)]

private theorem scan_sub_as_sum {n : ℕ} (x : Fin n → ℝ) (ha : 0 < a) (hb : 0 < b) :
    let f := fun y ↦ √b * kernel (b*y) - √a * kernel (a*y)
    scan x b - scan x a = (∑ i, (f (x i) - ∫ y, f y ∂expMeasure 1)) / √(n * info) := by
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  have hi {c : ℝ} (hc : 0 < c) : Integrable (fun y ↦ √c * kernel (c*y)) (expMeasure 1) :=
    ((memLp_of_mem_interior_integrableExpSet (kernel_exp_interior hc) 2).integrable
      (by norm_num)).const_mul _
  dsimp
  rw [scan_as_sum x b, scan_as_sum x a, ← sub_div, ← Finset.sum_sub_distrib,
    integral_sub (hi hb) (hi ha), integral_const_mul, integral_const_mul,
    kernel_mean hb, kernel_mean ha]
  congr 1
  exact Finset.sum_congr rfl fun i _ ↦ by ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem scan_increment_fourth (s : IIDSample P (expMeasure 1)) :
    ∃ C : ℝ, 0 < C ∧ ∀ n : ℕ, ∀ a b : ℝ, 0 < a → a ≤ b → a ≤ (n:ℝ) → log b - log a ≤ 1 →
      (∫ ω, (scan (fun i : Fin n ↦ s.obs i ω) b - scan (fun i : Fin n ↦ s.obs i ω) a)^4 ∂P) ≤
        C * (log b - log a)^4 := by
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  let K := ∫ x in Ioi (0:ℝ), kernel x ^ 4
  have hK : 0 ≤ K := integral_nonneg fun _ ↦ by positivity
  have hi := info_pos
  refine ⟨16 * 162 * K / info^2 + 3 * 18^2, by positivity, ?_⟩
  intro n a b ha hab han h
  have hn := ha.trans_le han
  have hb := ha.trans_le hab
  let f := fun y ↦ √b * kernel (b*y) - √a * kernel (a*y)
  let v := fun y ↦ f y - ∫ x, f x ∂expMeasure 1
  have h4 : MemLp f 4 (expMeasure 1) :=
    ((memLp_of_mem_interior_integrableExpSet (kernel_exp_interior hb) 4).const_mul _).sub
      ((memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 4).const_mul _)
  have hv : MemLp v 4 (expMeasure 1) := h4.sub (memLp_const _)
  have hm : Measurable v := by unfold v f kernel; fun_prop
  have hz : (∫ y, v y ∂expMeasure 1) = 0 := by
    unfold v
    rw [integral_sub (h4.integrable (by norm_num)) (integrable_const _), integral_const]
    simp
  have h2 : (∫ y, v y ^ 2 ∂expMeasure 1) ≤ 18 * info * (log b - log a)^2 := by
    rw [show (∫ y, v y ^ 2 ∂expMeasure 1) = Var[f; expMeasure 1] from
      (variance_eq_integral h4.aemeasurable).symm]
    exact (variance_le_expectation_sq h4.aestronglyMeasurable).trans
      (normalized_increment_second ha hab h)
  have h4v : (∫ y, v y ^ 4 ∂expMeasure 1) ≤ 16 * (162 * K * n * (log b - log a)^4) := by
    have hc := Chaining.centered_moment_le (p := 4) (by decide)
      (by simpa using h4 : MemLp f ↑(4 : ℕ) (expMeasure 1))
    norm_num [Chaining.centerMomentConst] at hc
    refine hc.trans (mul_le_mul_of_nonneg_left
      ((normalized_increment_fourth ha hab h).trans ?_) (by norm_num))
    change 162 * K * a * (log b - log a)^4 ≤ _
    gcongr
  have hs : √(n * info)^4 = (n * info)^2 := by
    rw [show 4 = 2 * 2 from rfl, pow_mul, sq_sqrt (by positivity)]
  simp only [scan_sub_as_sum _ ha hb, div_pow, integral_div]
  rw [hs, div_le_iff₀ (by positivity)]
  refine (iid_fourth_le s hm hv hz n).trans ?_
  calc
    _ ≤ n * (16 * (162 * K * n * (log b - log a)^4)) +
        3 * (n:ℝ)^2 * (18 * info * (log b - log a)^2)^2 :=
      add_le_add (mul_le_mul_of_nonneg_left h4v hn.le)
        (mul_le_mul_of_nonneg_left (pow_le_pow_left₀
          (integral_nonneg fun _ ↦ sq_nonneg _) h2 2) (by positivity))
    _ = _ := by field_simp

end Asymptotics.GenBetaRidge
end
