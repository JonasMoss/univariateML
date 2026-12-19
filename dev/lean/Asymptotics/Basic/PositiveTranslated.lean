module

public import Asymptotics.Basic.PositiveTest
import all Asymptotics.Basic.LindebergReplace
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # One-sided smooth replacement at a deterministic translation

Nonnegative mixed quadratic coefficients control the direction of
replacement when the off-diagonal second moments are ordered.

## Deviations

All marginal first and second moments are required to match. A finite
third-moment error remains after the comparison.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace

variable {Ω J : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [Fintype J] {F : (J → ℝ) → ℝ} {M C : ℝ}

theorem PositiveTest.translated_le (hF : PositiveTest F M C)
    {X Y : Ω → J → ℝ} (hx : Measurable X) (hy : Measurable Y)
    (hX : ∀ j, MemLp (fun ω ↦ X ω j) 3 P) (hY : ∀ j, MemLp (fun ω ↦ Y ω j) 3 P)
    (h1 : ∀ j, (∫ ω, X ω j ∂P) = ∫ ω, Y ω j ∂P)
    (hdiag : ∀ j, (∫ ω, X ω j * X ω j ∂P) = ∫ ω, Y ω j * Y ω j ∂P)
    (h2 : ∀ j k, (∫ ω, X ω j * X ω k ∂P) ≤ ∫ ω, Y ω j * Y ω k ∂P)
    {ρ : ℝ}
    (h3 : ∀ j, (∫ ω, |X ω j| ^ 3 ∂P) + (∫ ω, |Y ω j| ^ 3 ∂P) ≤ ρ)
    (z : J → ℝ) :
    (∫ ω, F (z + X ω) ∂P) - (∫ ω, F (z + Y ω) ∂P) ≤
      C * (Fintype.card J : ℝ) ^ 3 * ρ := by
  obtain ⟨l,q,_,hp,he⟩ := hF.positive z
  have hu := expansion_integral hF.toSmoothTest hx hX he
  have hv := expansion_integral hF.toSmoothTest hy hY he
  simp only [h1] at hu
  have hs :
      (∑ p : J × J, q p * ∫ ω, X ω p.1 * X ω p.2 ∂P) ≤
      (∑ p : J × J, q p * ∫ ω, Y ω p.1 * Y ω p.2 ∂P) := by
    apply Finset.sum_le_sum
    intro p _
    by_cases h : p.1 = p.2
    · rw [h, hdiag]
    exact mul_le_mul_of_nonneg_left (h2 _ _) (hp p h)
  have ht : (∑ j, ∫ ω, |X ω j| ^ 3 ∂P) + (∑ j, ∫ ω, |Y ω j| ^ 3 ∂P) ≤
      (Fintype.card J : ℝ) * ρ := by
    rw [← Finset.sum_add_distrib]
    simpa using Finset.sum_le_sum (s := Finset.univ) (fun j _ ↦ h3 j)
  have ht' := mul_le_mul_of_nonneg_left ht (mul_nonneg hF.third_nonneg
    (sq_nonneg (Fintype.card J : ℝ)))
  linarith only [(abs_le.mp hu).2, (abs_le.mp hv).1, hs, ht']

end Asymptotics.LindebergReplace
end
