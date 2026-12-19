module

public import Asymptotics.Basic.ReplaceLe
public import Asymptotics.Basic.PositiveTranslated
public import Mathlib.Analysis.Real.Sqrt
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # One-sided smooth comparison on the square-root scale

Matching means and diagonal second moments removes their contributions
to the comparison. The ordered off-diagonal second moments give the
comparison direction, leaving a cubic error of order one over root n.

## Deviations

The sample size is positive. Independence is required between the pairs
of rows. Within each pair arbitrary dependence is allowed.
-/

@[expose] public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace

variable {Ω J : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [Fintype J] {F : (J → ℝ) → ℝ} {M C : ℝ}

theorem PositiveTest.normalized_le {n : ℕ} (hn : 0 < n) (hF : PositiveTest F M C)
    {A B : Fin n → Ω → J → ℝ} (ha : ∀ i, Measurable (A i)) (hb : ∀ i, Measurable (B i))
    (hi : iIndepFun (fun i ω ↦ (A i ω, B i ω)) P)
    (hA : ∀ i j, MemLp (fun ω ↦ A i ω j) 3 P)
    (hB : ∀ i j, MemLp (fun ω ↦ B i ω j) 3 P)
    (h1 : ∀ i j, (∫ ω, A i ω j ∂P) = ∫ ω, B i ω j ∂P)
    {ρ : ℝ}
    (hdiag : ∀ i j, (∫ ω, A i ω j * A i ω j ∂P) = ∫ ω, B i ω j * B i ω j ∂P)
    (h2 : ∀ i j k, (∫ ω, A i ω j * A i ω k ∂P) ≤ ∫ ω, B i ω j * B i ω k ∂P)
    (h3 : ∀ i j, (∫ ω, |A i ω j| ^ 3 ∂P) + (∫ ω, |B i ω j| ^ 3 ∂P) ≤ ρ) :
    (∫ ω, F (fun j ↦ (∑ i, A i ω j) / sqrt n) ∂P) -
      (∫ ω, F (fun j ↦ (∑ i, B i ω j) / sqrt n) ∂P) ≤
      C * (Fintype.card J : ℝ) ^ 3 * (ρ / sqrt n) := by
  have hn' : 0 < (n : ℝ) := by positivity
  let g (z : J → ℝ) := fun j ↦ z j / sqrt n
  have hg : Measurable g := Measurable.of_eval fun j ↦
    (measurable_pi_apply j).div_const _
  have hpair : iIndepFun (fun i ω ↦ (g (A i ω), g (B i ω))) P :=
    hi.comp (fun _ z ↦ (g z.1, g z.2))
      (fun _ ↦ (hg.comp measurable_fst).prodMk (hg.comp measurable_snd))
  have hρ (i : Fin n) (j : J) :
      (∫ ω, |g (A i ω) j| ^ 3 ∂P) + (∫ ω, |g (B i ω) j| ^ 3 ∂P) ≤
        ρ / sqrt n / n := by
    simp only [g, abs_div, abs_of_nonneg (sqrt_nonneg _), div_pow, integral_div, ← add_div]
    rw [pow_succ, sq_sqrt hn'.le, mul_comm (n : ℝ), ← div_div]
    exact div_le_div_of_nonneg_right
      (div_le_div_of_nonneg_right (h3 i j) (sqrt_nonneg _)) hn'.le
  have h := replace_sum_le hF.measurable hF.bounded
    (A := fun i ω ↦ g (A i ω)) (B := fun i ω ↦ g (B i ω))
    (fun i ↦ hg.comp (ha i)) (fun i ↦ hg.comp (hb i)) hpair
    (e := fun _ ↦ C * (Fintype.card J : ℝ) ^ 3 * (ρ / sqrt n / n))
    (fun i ↦ hF.translated_le (X := fun ω ↦ g (A i ω)) (Y := fun ω ↦ g (B i ω))
      (hg.comp (ha i)) (hg.comp (hb i))
      (fun j ↦ by simp only [g, div_eq_mul_inv]; exact (hA i j).mul_const _)
      (fun j ↦ by simp only [g, div_eq_mul_inv]; exact (hB i j).mul_const _)
      (fun j ↦ by simp only [g, integral_div, h1])
      (fun j ↦ by simp only [g, div_mul_div_comm, integral_div, hdiag])
      (fun j k ↦ by
        simp only [g, div_mul_div_comm, integral_div, mul_self_sqrt hn'.le]
        exact div_le_div_of_nonneg_right (h2 i j k) hn'.le)
      (hρ i))
  have es (X : Fin n → Ω → J → ℝ) (ω : Ω) :
      (∑ i, g (X i ω)) = fun j ↦ (∑ i, X i ω j) / sqrt n := by
    ext j
    rw [Finset.sum_apply, Finset.sum_div]
  simp only [es A, es B, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at h
  refine h.trans_eq ?_
  field_simp

end Asymptotics.LindebergReplace
end
