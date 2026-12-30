module

public import Asymptotics.Families.PowbendThreeLaws
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Separation of the critical power-bend scores

The logarithm and the rank have a finite absolute mixed moment under
the zeta law with exponent three. In a characteristic function the
interaction of their two phases thus costs at most a constant times the
product of their frequencies. The two different scalings make the
accumulated interaction vanish.

## Deviations

The argument uses first moments and the mixed moment. The second
moment of rank itself is infinite.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

def logTerm (k : ℕ) := Singular.L k - Singular.M 3 0
def rankTerm (k : ℕ) := rank k - mean 3 0

theorem mixed_int : Integrable (fun k ↦ |logTerm k| * |rankTerm k|) μ := by
  let _ := prob (valid (by norm_num : (1:ℝ) < 3) le_rfl)
  have hi : Integrable (fun k ↦ rank k * Singular.L k) μ := by
    rw [← Measure.sum_smul_dirac μ]
    apply integrable_sum_dirac (fun i ↦ measure_ne_top _ _)
    have he (k : ℕ) : (μ {k}).toReal * ‖rank k * Singular.L k‖ =
        weight (2, 0) k * Singular.L k / Z (3, 0) := by
      change μ.real {k} * _ = _
      rw [Real.norm_of_nonneg (mul_nonneg (rank_pos _).le (Singular.L_nonneg _)),
        ← mul_assoc, first_mass]
      ring
    simp_rw [he]
    exact (Singular.sum_B (by norm_num : (1:ℝ) < 2) le_rfl).div_const _
  have hl : Integrable Singular.L μ :=
    (Singular.log_L2 (by norm_num : (1:ℝ) < 3)).integrable (by norm_num)
  have hf := (((hi.sub (rank_int.mul_const (Singular.M 3 0))).sub
    (hl.mul_const (mean 3 0))).add
    (integrable_const (μ := μ) (Singular.M 3 0 * mean 3 0))).abs
  refine hf.congr (ae_of_all _ fun k ↦ ?_)
  simp only [Pi.add_apply, Pi.sub_apply, logTerm, rankTerm]
  rw [← abs_mul]
  congr 1
  ring

def interaction := (∫ k, |logTerm k| * |rankTerm k| ∂μ) +
  (∫ k, |logTerm k| ∂μ) * (∫ k, |rankTerm k| ∂μ)

def phase (u : ℝ) : ℂ := Complex.exp ((u : ℂ) * Complex.I)

theorem phase_norm (u : ℝ) : ‖phase u‖ = 1 := by
  simp [phase, Complex.norm_exp]

theorem phase_diff (u : ℝ) : ‖phase u - 1‖ ≤ 2 * |u| := by
  have he : ‖(u:ℂ) * Complex.I‖ = |u| := by simp
  rcases le_total |u| 1 with hu|hu
  · exact (Complex.norm_exp_sub_one_le (he.trans_le hu)).trans_eq (by rw [he])
  exact (norm_sub_le _ _).trans (by rw [phase_norm, norm_one]; linarith)

theorem phase_int (f : ℕ → ℝ) : Integrable (fun k ↦ phase (f k)) μ := by
  let _ := prob (valid (by norm_num : (1:ℝ) < 3) le_rfl)
  exact (integrable_const (1:ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (phase_norm _).le)

private theorem phase_mean (a : ℝ) {f : ℕ → ℝ} (hf : Integrable f μ) :
    ‖(∫ k, phase (a * f k) ∂μ) - 1‖ ≤ (2 * |a|) * ∫ k, |f k| ∂μ := by
  let _ := prob (valid (by norm_num : (1:ℝ) < 3) le_rfl)
  have hs : ‖∫ k, phase (a * f k) - 1 ∂μ‖ ≤ ∫ k, (2 * |a|) * |f k| ∂μ := by
    refine norm_integral_le_of_norm_le (hf.abs.const_mul _) (ae_of_all _ fun k ↦ ?_)
    exact (phase_diff _).trans_eq (by rw [abs_mul, mul_assoc])
  rw [integral_sub (phase_int _) (integrable_const _), integral_const, probReal_univ,
    one_smul, integral_const_mul] at hs
  exact hs

theorem phase_separation (a b : ℝ) :
    ‖(∫ k, phase (a * logTerm k + b * rankTerm k) ∂μ) -
      (∫ k, phase (a * logTerm k) ∂μ) * (∫ k, phase (b * rankTerm k) ∂μ)‖ ≤
        (2 * |a|) * (2 * |b|) * interaction := by
  let _ := prob (valid (by norm_num : (1:ℝ) < 3) le_rfl)
  let F k := phase (a * logTerm k)
  let G k := phase (b * rankTerm k)
  let H k := phase (a * logTerm k + b * rankTerm k)
  have hf : Integrable F μ := phase_int _
  have hg : Integrable G μ := phase_int _
  have hh : Integrable H μ := phase_int _
  have hi : ‖∫ k, H k - F k - G k + 1 ∂μ‖ ≤
      ∫ k, (2 * |a|) * (2 * |b|) * (|logTerm k| * |rankTerm k|) ∂μ := by
    refine norm_integral_le_of_norm_le (mixed_int.const_mul _) (ae_of_all _ fun k ↦ ?_)
    have he : H k = F k * G k := by
      simp [H, F, G, phase, add_mul, Complex.exp_add]
    rw [he, show F k * G k - F k - G k + 1 = (F k - 1) * (G k - 1) by ring, norm_mul]
    refine (mul_le_mul (phase_diff _) (phase_diff _) (norm_nonneg _) (by positivity)).trans_eq ?_
    rw [abs_mul, abs_mul]
    ring
  have hs : Integrable (fun k ↦ H k - F k) μ := hh.sub hf
  have ht : Integrable (fun k ↦ H k - F k - G k) μ := hs.sub hg
  rw [integral_add ht (integrable_const _),
    integral_sub hs hg, integral_sub hh hf,
    integral_const, probReal_univ, one_smul, integral_const_mul] at hi
  have hl : Integrable logTerm μ :=
    ((Singular.log_L2 (by norm_num : (1:ℝ) < 3)).integrable (by norm_num)).sub (integrable_const _)
  have hr : Integrable rankTerm μ := rank_int.sub (integrable_const _)
  have hu : ‖((∫ k, F k ∂μ) - 1) * ((∫ k, G k ∂μ) - 1)‖ ≤
      (2 * |a| * ∫ k, |logTerm k| ∂μ) * (2 * |b| * ∫ k, |rankTerm k| ∂μ) := by
    rw [norm_mul]
    exact mul_le_mul (phase_mean a hl) (phase_mean b hr) (norm_nonneg _)
      ((norm_nonneg _).trans (phase_mean a hl))
  change ‖(∫ k, H k ∂μ) - (∫ k, F k ∂μ) * (∫ k, G k ∂μ)‖ ≤ _
  have he (x y z : ℂ) : x-y*z = (x-y-z+1) - (y-1)*(z-1) := by ring
  rw [he]
  exact (norm_sub_le _ _).trans ((add_le_add hi hu).trans_eq (by unfold interaction; ring))

theorem power_separation {a b : ℂ} (ha : ‖a‖ ≤ 1) (hb : ‖b‖ ≤ 1) (n : ℕ) :
    ‖a^n - b^n‖ ≤ n * ‖a-b‖ := by
  induction n with
  | zero => simp
  | succ n ih =>
    rw [pow_succ, pow_succ, show a^n*a - b^n*b = a^n*(a-b) + (a^n-b^n)*b by ring]
    apply (norm_add_le _ _).trans
    rw [norm_mul, norm_mul, norm_pow, Nat.cast_succ, add_mul, one_mul, add_comm]
    exact add_le_add ((mul_le_of_le_one_right (norm_nonneg _) hb).trans ih)
      (mul_le_of_le_one_left (norm_nonneg _) (pow_le_one₀ (norm_nonneg _) ha))

end
end Asymptotics.Powbend.Three
end
