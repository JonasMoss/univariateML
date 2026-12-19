module

public import Asymptotics.Basic.LindebergReplace
public import Mathlib.Analysis.Real.Sqrt
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Smooth comparison for normalized sums with coordinate signs

The second-moment error is preserved by normalization, while the
third-moment budget gains a square-root factor. Each coordinate may
be negated, or duplicated with different signs by the caller.

## Deviations

Independence holds between rows of pairs. The moment budgets are
uniform in the row index, and the number of rows must be positive.
-/

@[expose] public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace

variable {Ω J : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [Fintype J] {F : (J → ℝ) → ℝ} {M C : ℝ}

theorem SmoothTest.normalized {n : ℕ} (hn : 0 < n) (hF : SmoothTest F M C)
    {A B : Fin n → Ω → J → ℝ} (ha : ∀ i, Measurable (A i)) (hb : ∀ i, Measurable (B i))
    (hi : iIndepFun (fun i ω ↦ (A i ω, B i ω)) P)
    (hA : ∀ i j, MemLp (fun ω ↦ A i ω j) 3 P)
    (hB : ∀ i j, MemLp (fun ω ↦ B i ω j) 3 P)
    (h1 : ∀ i j, (∫ ω, A i ω j ∂P) = ∫ ω, B i ω j ∂P)
    {δ ρ : ℝ}
    (h2 : ∀ i j k, |(∫ ω, A i ω j * A i ω k ∂P) -
      ∫ ω, B i ω j * B i ω k ∂P| ≤ δ)
    (h3 : ∀ i j, (∫ ω, |A i ω j| ^ 3 ∂P) + (∫ ω, |B i ω j| ^ 3 ∂P) ≤ ρ)
    (σ : J → ℝ) (hσ : ∀ j, |σ j| = 1) :
    |(∫ ω, F (fun j ↦ σ j * ((∑ i, A i ω j) / sqrt n)) ∂P) -
      ∫ ω, F (fun j ↦ σ j * ((∑ i, B i ω j) / sqrt n)) ∂P| ≤
      M * (Fintype.card J : ℝ) ^ 2 * δ + C * (Fintype.card J : ℝ) ^ 3 * (ρ / sqrt n) := by
  have hn' : 0 < (n : ℝ) := by positivity
  let r (j : J) := σ j / sqrt n
  have hr (j : J) : |r j| = 1 / sqrt n := by
    simp only [r, abs_div, hσ, abs_of_nonneg (sqrt_nonneg _)]
  let g (z : J → ℝ) := fun j ↦ r j * z j
  have hg : Measurable g := Measurable.of_eval fun j ↦
    measurable_const.mul (measurable_pi_apply j)
  have hpair : iIndepFun (fun i ω ↦ (g (A i ω), g (B i ω))) P :=
    hi.comp (fun _ z ↦ (g z.1, g z.2))
      (fun _ ↦ (hg.comp measurable_fst).prodMk (hg.comp measurable_snd))
  have hδ (i : Fin n) (j k : J) :
      |(∫ ω, g (A i ω) j * g (A i ω) k ∂P) -
        ∫ ω, g (B i ω) j * g (B i ω) k ∂P| ≤ δ / n := by
    have e (x : J → ℝ) : g x j * g x k = r j * r k * (x j * x k) := by
      unfold g
      ring
    simp only [e, integral_const_mul, ← mul_sub, abs_mul, hr]
    rw [div_mul_div_comm, one_mul, mul_self_sqrt hn'.le, one_div, inv_mul_eq_div]
    exact div_le_div_of_nonneg_right (h2 i j k) hn'.le
  have hρ (i : Fin n) (j : J) :
      (∫ ω, |g (A i ω) j| ^ 3 ∂P) + (∫ ω, |g (B i ω) j| ^ 3 ∂P) ≤
        ρ / sqrt n / n := by
    simp only [g, abs_mul, hr, mul_pow, integral_const_mul, ← mul_add]
    refine (mul_le_mul_of_nonneg_left (h3 i j)
      (show 0 ≤ (1 / sqrt n) ^ 3 by positivity)).trans_eq ?_
    rw [div_pow, one_pow, pow_succ, sq_sqrt hn'.le]
    field_simp
  have h := hF.replace (A := fun i ω ↦ g (A i ω)) (B := fun i ω ↦ g (B i ω))
    (fun i ↦ hg.comp (ha i)) (fun i ↦ hg.comp (hb i)) hpair
    (fun i j ↦ (hA i j).const_mul _) (fun i j ↦ (hB i j).const_mul _)
    (fun i j ↦ by simp only [g, integral_const_mul, h1])
    (δ := fun _ ↦ δ / n) (ρ := fun _ ↦ ρ / sqrt n / n) hδ hρ
  have es (X : Fin n → Ω → J → ℝ) (ω : Ω) :
      (∑ i, g (X i ω)) = fun j ↦ σ j * ((∑ i, X i ω j) / sqrt n) := by
    ext j
    rw [Finset.sum_apply]
    simp only [g, r, ← Finset.mul_sum]
    ring
  simpa only [es A, es B, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, mul_div_cancel₀ _ hn'.ne'] using h

end Asymptotics.LindebergReplace
end
