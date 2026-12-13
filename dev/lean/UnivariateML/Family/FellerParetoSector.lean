module

public import UnivariateML.Family.FellerParetoScores
public import UnivariateML.Generic.DigammaExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Complex scalar equation for the two Feller–Pareto shape scores

## Deviations

This identifies the real zero set for the reduced equation with the physical
stationary set once the mean and power scores hold. It takes the transformed
sample and covariance as inputs. Analytic dependence of those inputs on the
two remaining coordinates still needs a chart construction.
-/

@[expose] public section

namespace UnivariateML.FellerParetoSector
open FellerParetoScores FellerParetoComponents GB4FellerPareto Real

noncomputable section

theorem digamma_real {x : ℝ} (hx : 0 < x) :
    Complex.digamma x = (Gamma.digamma x : ℂ) := by
  have hr := hasDerivAt_Gamma_of_pos hx
  have hc := (Complex.differentiableAt_Gamma x (by
    intro m h
    have e := congrArg Complex.re h
    simp only [Complex.ofReal_re, Complex.neg_re, Complex.natCast_re] at e
    linarith [Nat.cast_nonneg (α := ℝ) m])).hasDerivAt.comp_ofReal
  simp only [Complex.Gamma_ofReal] at hc
  rw [Complex.digamma_def, logDeriv_apply, hc.unique hr.ofReal_comp, Complex.Gamma_ofReal]
  change _ = (↑(deriv (fun z ↦ log (Real.Gamma z)) x) : ℂ)
  rw [(hr.log (Gamma_pos_of_pos hx).ne').deriv, Complex.ofReal_div]

/-- The sector function restricts to the reciprocal digamma gap in the scores. -/
theorem U_real {s : ℝ} (hs : 0 < s) :
    DigammaExpansion.U s = (FellerParetoScores.U s : ℂ) := by
  rw [DigammaExpansion.U, FellerParetoScores.U, one_div, ← Complex.ofReal_inv,
    digamma_real (inv_pos.mpr hs), ← Complex.ofReal_log (inv_pos.mpr hs).le, log_inv,
    Complex.ofReal_sub]

variable {n : ℕ}

/-- Ordinary complex squares preserve holomorphy where the summands are
holomorphic. The equivalence with joint zeros below is only on the real slice. -/
def F (X : Fin n → ℂ) (m G : ℂ) : ℂ :=
  let L := -(∑ i, Complex.log (1 + (1 - m) * X i)) / n
  let R := -(∑ i, Complex.log (1 - m * X i)) / n
  let total := DigammaExpansion.U (m * (1 - m) * G)
  (L - (DigammaExpansion.U ((1 - m) * G) - total)) ^ 2 +
    (R - (DigammaExpansion.U (m * G) - total)) ^ 2

private theorem real_slice {X : Fin n → ℝ} {m G : ℝ} (hm : 0 < m) (hw : 0 < 1 - m)
    (hG : 0 < G) (hl : ∀ i, 0 < 1 + (1 - m) * X i) (hr : ∀ i, 0 < 1 - m * X i) :
    F (fun i ↦ X i) m G = 0 ↔
    -avg (fun i ↦ log (1 + (1 - m) * X i)) = U ((1 - m) * G) - U (m * (1 - m) * G) ∧
    -avg (fun i ↦ log (1 - m * X i)) = U (m * G) - U (m * (1 - m) * G) := by
  have he (u v : ℝ) : (u : ℂ) ^ 2 + (v : ℂ) ^ 2 = 0 ↔ u = 0 ∧ v = 0 := by
    rw [← Complex.ofReal_pow, ← Complex.ofReal_pow, ← Complex.ofReal_add,
      Complex.ofReal_eq_zero]
    constructor
    · intro h
      constructor <;> nlinarith [sq_nonneg u, sq_nonneg v]
    · rintro ⟨rfl, rfl⟩; simp
  rw [← sub_eq_zero (a := -avg (fun i ↦ log (1 + (1 - m) * X i))),
    ← sub_eq_zero (a := -avg (fun i ↦ log (1 - m * X i))), ← he]
  simp only [avg, F, Complex.ofReal_sub, Complex.ofReal_neg, Complex.ofReal_div,
    Complex.ofReal_sum, Complex.ofReal_natCast, Complex.ofReal_log (hl _).le,
    Complex.ofReal_log (hr _).le, ← U_real (mul_pos hw hG), ← U_real (mul_pos hm hG),
    ← U_real (mul_pos (mul_pos hm hw) hG)]
  simp only [Complex.ofReal_add, Complex.ofReal_mul, Complex.ofReal_sub,
    Complex.ofReal_one, neg_div]

/-- The mean and power equations leave a single real zero test for the two shapes. -/
theorem stationary_iff_F (hn : 0 < n) {x : Fin n → ℝ} {threshold c a p q : ℝ}
    (hx : ∀ i, threshold < x i) (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    (hmean : avg (fun i ↦ t (logExcess x threshold i) c a) = p / (p + q))
    (hpower : a * (p + q) * cov (logExcess x threshold) c a = 1) :
    let y := logExcess x threshold
    let m := p / (p + q)
    (c, a, p, q) ∈ stationary x threshold ↔
      F (fun i ↦ T (y i) c a m) m (g y c a m) = 0 := by
  intro y m
  have hN := add_pos hp hq
  have hm : 0 < m := div_pos hp hN
  have hw : 0 < 1 - m := sub_pos.mpr ((div_lt_one hN).mpr (by linarith))
  have hG : 0 < g y c a m := by
    have h : 1 / p = (1 - m) * g y c a m := (shape_inverses hn hp hq hpower).1
    exact pos_of_mul_pos_right (h ▸ one_div_pos.mpr hp) hw.le
  have hl (i) : 0 < 1 + (1 - m) * T (y i) c a m := by
    have he : 1 + (1 - m) * T (y i) c a m = t (y i) c a / m := by
      unfold T
      field_simp
      ring
    exact he.symm ▸ div_pos (sigmoid_pos _) hm
  have hr (i) : 0 < 1 - m * T (y i) c a m := by
    have he : 1 - m * T (y i) c a m = (1 - t (y i) c a) / (1 - m) := by
      unfold T
      field_simp
      ring
    exact he.symm ▸ div_pos (sub_pos.mpr (sigmoid_lt_one _)) hw
  rw [stationary_iff hn hx ha hp hq, ← residuals_iff hn hp hq hmean hpower]
  exact (real_slice (X := fun i ↦ T (y i) c a m) hm hw hG hl hr).symm

end
end UnivariateML.FellerParetoSector
