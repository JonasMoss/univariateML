module

public import Mathlib.MeasureTheory.Integral.Bochner.Basic
import Mathlib.MeasureTheory.Integral.Lebesgue.Markov
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Second moment bound for a finite mixture

When all components vanish, the sum of their deviations from one is
minus the number of components. The expected square of this sum is
controlled by the diagonal second moments and a common upper bound on
the mixed moments.

## Deviations

The first and second moment bounds are hypotheses. The components need
neither independence nor nonnegativity.
-/

public section
open MeasureTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem mixture_bound {m : ℕ} (hm : 0 < m) (F : Fin m → Ω → ℝ) {δ B : ℝ}
    (hd : 0 ≤ δ) (_hb : 0 ≤ B) (hf : ∀ i, Integrable (F i) P)
    (h2 : ∀ i j, Integrable (fun w ↦ F i w * F j w) P)
    (hl : ∀ i, 1 - δ ≤ ∫ w, F i w ∂P)
    (hdia : ∀ i, (∫ w, F i w * F i w ∂P) ≤ B)
    (hcross : ∀ i j, i ≠ j → (∫ w, F i w * F j w ∂P) ≤ 1 + δ) :
    P {w | ∀ i, F i w = 0} ≤ ENNReal.ofReal (B / m + 3 * δ) := by
  let G (i j : Fin m) (w : Ω) := F i w * F j w - F i w - F j w + 1
  have hi (i j : Fin m) : Integrable (G i j) P :=
    (((h2 i j).sub (hf i)).sub (hf j)).add (integrable_const 1)
  have he (i j : Fin m) :
      (∫ w, G i j w ∂P) ≤ 3 * δ + if i = j then B else 0 := by
    unfold G
    erw [integral_add (((h2 i j).sub (hf i)).sub (hf j)) (integrable_const 1),
      integral_sub ((h2 i j).sub (hf i)) (hf j), integral_sub (h2 i j) (hf i),
      integral_const, probReal_univ, one_smul]
    split
    · subst j
      linarith only [hdia i, hl i, hd]
    next hij => linarith only [hcross i j hij, hl i, hl j]
  let H (w : Ω) := ∑ i, ∑ j, G i j w
  have hrow (i : Fin m) : Integrable (fun w ↦ ∑ j, G i j w) P :=
    integrable_finsetSum _ fun j _ ↦ hi i j
  have hint : Integrable H P := integrable_finsetSum _ fun i _ ↦ hrow i
  have heq (w : Ω) : H w = (∑ i, (F i w - 1))^2 := by
    rw [sq, Finset.sum_mul]
    apply Finset.sum_congr rfl
    intro i _
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro j _
    unfold G
    ring
  have hnonneg (w : Ω) : 0 ≤ H w := (heq w).symm ▸ sq_nonneg _
  have hmean : (∫ w, H w ∂P) ≤ (m : ℝ) * (m * (3 * δ) + B) := by
    unfold H
    rw [integral_finsetSum _ fun i _ ↦ hrow i]
    calc
      _ ≤ ∑ _ : Fin m, ((m : ℝ) * (3 * δ) + B) := by
        apply Finset.sum_le_sum
        intro i _
        rw [integral_finsetSum _ fun j _ ↦ hi i j]
        refine (Finset.sum_le_sum (fun j _ ↦ he i j)).trans ?_
        simp [Finset.sum_add_distrib]
      _ = _ := by simp [mul_add]
  have hm' : 0 < (m : ℝ) := Nat.cast_pos.mpr hm
  have hs : {w | ∀ i, F i w = 0} ⊆ {w | ENNReal.ofReal ((m : ℝ)^2) ≤ ENNReal.ofReal (H w)} := by
    intro w hw
    change ∀ i, F i w = 0 at hw
    apply ENNReal.ofReal_le_ofReal
    simp [heq, hw]
  refine (measure_mono hs).trans ((meas_ge_le_lintegral_div hint.aemeasurable.ennreal_ofReal
    (by positivity) (by finiteness)).trans ?_)
  rw [← ofReal_integral_eq_lintegral_ofReal hint (ae_of_all _ hnonneg),
    ← ENNReal.ofReal_div_of_pos (by positivity)]
  apply ENNReal.ofReal_le_ofReal
  refine (div_le_div_of_nonneg_right hmean (sq_nonneg _)).trans ?_
  apply le_of_eq
  field_simp
  ring

end Asymptotics.GenBetaRidge
end
