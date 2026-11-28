module

public import Mathlib.Algebra.Polynomial.SumIteratedDerivative
public import Mathlib.Algebra.Polynomial.Eval.SMul
public import Mathlib.Analysis.Calculus.Deriv.Polynomial
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
public import Mathlib.NumberTheory.Real.Irrational
public import Mathlib.Topology.Algebra.Order.Floor

import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Push

set_option linter.style.header false

/-!
# Irrationality of exponential values at negative integers
-/

@[expose] public section

open Set Filter Real Polynomial MeasureTheory
open scoped Topology BigOperators Interval

namespace UnivariateML.D6Exp

private theorem endpoint_dvd {P : ℤ[X]} {s : ℤ} {n : ℕ}
    (hroot : (X - C s) ^ n ∣ P) :
    (n.factorial : ℤ) ∣ (sumIDeriv P).eval s := by
  rw [sumIDeriv_apply]
  change _ ∣ evalRingHom s (∑ j ∈ Finset.range (P.natDegree + 1), derivative^[j] P)
  rw [map_sum]
  apply Finset.dvd_sum
  intro j _
  change (n.factorial : ℤ) ∣ (derivative^[j] P).eval s
  rcases lt_or_ge j n with hj | hj
  · obtain ⟨Q, hQ⟩ := pow_sub_dvd_iterate_derivative_of_pow_dvd j hroot
    rw [hQ, eval_mul, eval_pow, eval_sub, eval_X, eval_C, sub_self,
      zero_pow (Nat.sub_ne_zero_of_lt hj), zero_mul]
    exact dvd_zero _
  · obtain ⟨Q, _, hQ⟩ := exists_iterate_derivative_eq_factorial_smul P j
    rw [hQ, eval_smul, nsmul_eq_mul]
    exact (Int.natCast_dvd_natCast.mpr (Nat.factorial_dvd_factorial hj)).trans (dvd_mul_right _ _)

/-- A positive integral multiple of the exponential rate cannot have a rational
negative exponential. This uses the endpoint divisibility of the polynomial
`(X * (S - X)) ^ n` and the exponentially weighted integral. -/
theorem irrational_exp_neg_nat {S : ℕ} (hS : 0 < S) :
    Irrational (exp (-(S : ℝ))) := by
  rw [Irrational]
  rintro ⟨q, hq⟩
  have hq' : exp (-(S : ℝ)) = (q.num : ℝ) / q.den := by
    exact hq.symm.trans (by exact_mod_cast (Rat.num_div_den q).symm)
  let s : ℝ := S
  have hs : 0 < s := Nat.cast_pos.mpr hS
  let I (n : ℕ) : ℝ := ∫ x in (0 : ℝ)..s, (x * (s-x))^n * exp (-x)
  have hc (n : ℕ) : Continuous (fun x : ℝ ↦ (x * (s-x))^n * exp (-x)) := by fun_prop
  have hI (n : ℕ) : 0 < I n := by
    apply intervalIntegral.integral_pos hs (hc n).continuousOn
    · intro x hx
      exact mul_nonneg (pow_nonneg (mul_nonneg hx.1.le (sub_nonneg.mpr hx.2)) _)
        (exp_pos _).le
    · refine ⟨s/2, ⟨by linarith, by linarith⟩, ?_⟩
      exact mul_pos (pow_pos (mul_pos (by linarith) (by linarith)) _) (exp_pos _)
  have hB (n : ℕ) : I n ≤ s * (s^2)^n := by
    rw [← norm_of_nonneg (hI n).le]
    calc
      ‖I n‖ ≤ (s^2)^n * |s - 0| := by
        apply intervalIntegral.norm_integral_le_of_norm_le_const
        rw [uIoc_of_le hs.le]
        intro x hx
        have hp : 0 ≤ x * (s-x) := mul_nonneg hx.1.le (sub_nonneg.mpr hx.2)
        have hpow : (x * (s-x))^n ≤ (s^2)^n := pow_le_pow_left₀ hp (by
          simpa [pow_two] using mul_le_mul hx.2 (show s-x ≤ s by linarith [hx.1])
            (sub_nonneg.mpr hx.2) hs.le) _
        rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (pow_nonneg hp _) (exp_pos _).le)]
        apply le_trans _ hpow
        exact mul_le_of_le_one_right (pow_nonneg hp _) (exp_le_one_iff.mpr (by linarith [hx.1]))
      _ = _ := by rw [sub_zero, abs_of_pos hs, mul_comm]
  have hsmall : ∀ᶠ n : ℕ in atTop, (q.den : ℝ) * s * ((s^2)^n / n.factorial) < 1 := by
    have h := (FloorSemiring.tendsto_pow_div_factorial_atTop (s^2)).const_mul ((q.den : ℝ)*s)
    rw [mul_zero] at h
    exact h.eventually_lt_const zero_lt_one
  obtain ⟨n, hn⟩ := hsmall.exists
  let P : ℤ[X] := (X * (C (S : ℤ) - X))^n
  let Q : ℤ[X] := sumIDeriv P
  have hd₀ : (n.factorial : ℤ) ∣ Q.eval 0 := by
    apply endpoint_dvd
    simp only [C_0, sub_zero, P, mul_pow]
    exact dvd_mul_right _ _
  have hd₁ : (n.factorial : ℤ) ∣ Q.eval (S : ℤ) := by
    apply endpoint_dvd
    dsimp [P]
    rw [mul_pow]
    refine dvd_mul_of_dvd_right ?_ _
    rw [show C (S : ℤ) - X = -(X - C (S : ℤ)) by ring, neg_pow]
    exact dvd_mul_left _ _
  obtain ⟨u, hu⟩ := hd₀
  obtain ⟨v, hv⟩ := hd₁
  let A : ℝ[X] := Q.map (Int.castRingHom ℝ)
  have heq : A = P.map (Int.castRingHom ℝ) + derivative A := by
    have H := congrArg (Polynomial.map (Int.castRingHom ℝ)) (sumIDeriv_eq_self_add P)
    simpa only [Polynomial.map_add, derivative_map, Q, A] using H
  have hdiff (x : ℝ) : A.eval x - A.derivative.eval x = (x * (s-x))^n := by
    have H := congrArg (Polynomial.eval x) heq
    simp only [eval_add, P, Polynomial.map_pow, Polynomial.map_mul, map_X,
      Polynomial.map_sub, Polynomial.map_C, eval_pow, eval_mul, eval_sub, eval_X,
      eval_C] at H
    change _ = (x * (s-x))^n + _ at H
    exact (sub_eq_iff_eq_add).mpr H
  have hder (x : ℝ) :
      HasDerivAt (fun y ↦ -(A.eval y * exp (-y))) ((x * (s-x))^n * exp (-x)) x := by
    have H := ((A.hasDerivAt x).mul ((hasDerivAt_id x).neg.exp)).neg
    convert H using 1
    · funext y
      rfl
    · change (x * (s-x))^n * exp (-x) =
        -(A.derivative.eval x * exp (-x) + A.eval x * (exp (-x) * -1))
      rw [← hdiff]
      ring
  have hFTC : I n = -(A.eval s * exp (-s)) + A.eval 0 := by
    have H := intervalIntegral.integral_eq_sub_of_hasDerivAt
      (fun x (_ : x ∈ uIcc (0 : ℝ) s) ↦ hder x) ((hc n).intervalIntegrable _ _)
    simpa only [I, neg_zero, exp_zero, mul_one, sub_neg_eq_add] using H
  have hAu : A.eval 0 = (n.factorial : ℝ) * u := by
    change (Q.map (Int.castRingHom ℝ)).eval 0 = _
    rw [← (Int.castRingHom ℝ).map_zero]
    rw [Polynomial.eval_map_apply, hu]
    rw [map_mul, map_natCast]
    rfl
  have hAv : A.eval s = (n.factorial : ℝ) * v := by
    change (Q.map (Int.castRingHom ℝ)).eval ((Int.castRingHom ℝ) (S : ℤ)) = _
    rw [Polynomial.eval_map_apply, hv]
    rw [map_mul, map_natCast]
    rfl
  have hfac : (0 : ℝ) < n.factorial := Nat.cast_pos.mpr (Nat.factorial_pos n)
  have hden : (0 : ℝ) < q.den := Nat.cast_pos.mpr q.pos
  let z : ℤ := (q.den : ℤ)*u - q.num*v
  have hz : (z : ℝ) = (q.den : ℝ) * (I n / n.factorial) := by
    rw [hFTC, hAu, hAv, show exp (-s) = (q.num : ℝ) / q.den from hq']
    push_cast [z]
    field_simp [hden.ne', hfac.ne']
    ring
  have hz₀ : 0 < (z : ℝ) := by
    rw [hz]
    exact mul_pos hden (div_pos (hI n) hfac)
  have hz₁ : (z : ℝ) < 1 := by
    rw [hz]
    calc
      _ ≤ (q.den : ℝ) * (s * (s^2)^n / n.factorial) :=
        mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right (hB n) hfac.le) hden.le
      _ = (q.den : ℝ) * s * ((s^2)^n / n.factorial) := by ring
      _ < _ := hn
  exact (not_lt_of_ge (show (1 : ℝ) ≤ z by exact_mod_cast (show (1 : ℤ) ≤ z by
    have : (0 : ℤ) < z := by exact_mod_cast hz₀
    omega))) hz₁

end UnivariateML.D6Exp

end
