module

public import UnivariateML.Family.Hypergeometric
public import UnivariateML.Family.BinomialSize
public import UnivariateML.Generic.D6Exp

import Mathlib.Tactic.Push
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.LinearCombination

set_option linter.style.header false

/-!
# Hypergeometric comparison with Poisson

The Poisson equality exclusion and the equidispersion coefficient bound
do not bound the uniform growing-design remainder. `HX1Hyper.poisson_cutoff`
does, and `HX1Hyper.all_free_comparison` gives the resulting comparison.
-/

@[expose] public section

open Set UnivariateML.Hypergeometric

namespace UnivariateML.D6HyperPoisson

/-- For positive total count, no feasible finite urn equals the fitted
Poisson likelihood. The compared finite height and Poisson prefactor are rational. -/
theorem no_finite_poisson_tie {n K N k : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hS : 0 < ∑ i, x i) (hx : ∀ i, Compatible K N k (x i)) :
    let μ := BinomialSize.mean x
    likelihood K N k x ≠ ∏ i, μ ^ x i / (x i).factorial * Real.exp (-μ) := by
  intro μ he
  let S : ℕ := ∑ i, x i
  let a : ℚ := ∏ i, ((S : ℚ) / n) ^ x i / (x i).factorial
  let b : ℚ := ∏ i, (K.choose (x i) : ℚ) * (N-K).choose (k-x i) / N.choose k
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hs : (S : ℝ) = ∑ i, (x i : ℝ) := Nat.cast_sum _ _
  have hμ : μ = (S : ℝ) / n := by rw [hs]; rfl
  have ha : (a : ℝ) = ∏ i, μ ^ x i / (x i).factorial := by
    unfold a
    push_cast
    rw [hμ]
  have hb : (b : ℝ) = likelihood K N k x := by
    unfold b likelihood
    push_cast
    exact Finset.prod_congr rfl fun i _ ↦ (mass_choose (hx i)).symm
  have hap : 0 < (a : ℝ) := by
    rw [ha, hμ]
    apply Finset.prod_pos
    intro i _
    exact div_pos (pow_pos (div_pos (Nat.cast_pos.mpr hS) hn') _)
      (Nat.cast_pos.mpr (Nat.factorial_pos _))
  have hE : (Real.exp (-μ)) ^ n = Real.exp (-(S : ℝ)) := by
    rw [← Real.exp_nat_mul, hμ, mul_neg, mul_comm (n : ℝ), div_mul_cancel₀ _ hn'.ne']
  rw [← hb, Finset.prod_mul_distrib, ← ha, Finset.prod_const,
    Finset.card_univ, Fintype.card_fin, hE] at he
  apply D6Exp.irrational_exp_neg_nat hS
  refine ⟨b / a, ?_⟩
  push_cast
  exact (div_eq_iff hap.ne').mpr (by rw [he, mul_comm, hs])

/-- The quadratic coefficient at the fitted rate is strictly negative for
positive mean and positive inverse design widths on equidispersed data.
This bounds the coefficient itself. -/
theorem equidispersion_quadratic_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (he : BinomialSize.variance x = BinomialSize.mean x)
    {u v : ℝ} (hu : 0 ≤ u) (hv : 0 ≤ v) :
    let μ := BinomialSize.mean x
    let f₂ := (∑ i, (x i : ℝ) * ((x i : ℝ) - 1)) / n
    let f₃ := (∑ i, (x i : ℝ) * ((x i : ℝ) - 1) * ((x i : ℝ) - 2)) / n
    μ^2*u*v/2 - μ^3 * ((u^2+v^2)/3+u*v/2) -
      (u^2+v^2)*(f₃/6+f₂/4) - μ*u*v*(f₂/2+μ) + μ^3*(u+v)^2/2 ≤
      -(μ^2*(u+v)^2)/12 := by
  intro μ f₂ f₃
  let s₁ := ∑ i, (x i : ℝ)
  let s₂ := ∑ i, (x i : ℝ)^2
  let s₃ := ∑ i, (x i : ℝ)^3
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hs₁ : s₁ = (n : ℝ) * μ := by
    change s₁ = (n : ℝ) * (s₁ / n)
    rw [mul_comm, div_mul_cancel₀ _ hn'.ne']
  have hs₂ : s₂ = (n : ℝ) * (μ^2 + μ) := by
    change (∑ i, ((x i : ℝ)-μ)^2) / n = μ at he
    have hh := (div_eq_iff hn'.ne').mp he
    have hsum : (∑ i, ((x i : ℝ)-μ)^2) = s₂ - 2*μ*s₁ + n*μ^2 := by
      have hc (i : Fin n) : ((x i : ℝ)-μ)^2 = (x i : ℝ)^2 - 2*μ*x i + μ^2 := by
        ring
      simp only [hc, Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum]
      simp [s₁, s₂, nsmul_eq_mul]
    rw [hsum, hs₁] at hh
    linear_combination hh
  have hf₂ : f₂ = μ^2 := by
    apply (div_eq_iff hn'.ne').mpr
    simp only [mul_sub, mul_one, ← pow_two, Finset.sum_sub_distrib]
    change s₂ - s₁ = _
    rw [hs₂, hs₁]
    ring
  have hsum : (∑ i, (x i : ℝ)*((x i : ℝ)-(μ+1))^2) =
      s₃ - 2*(μ+1)*s₂ + (μ+1)^2*s₁ := by
    have hc (i : Fin n) : (x i : ℝ)*((x i : ℝ)-(μ+1))^2 =
        (x i : ℝ)^3 - 2*(μ+1)*(x i : ℝ)^2 + (μ+1)^2*x i := by ring
    simp only [hc, Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum, s₁, s₂, s₃]
  have hsq : 0 ≤ (∑ i, (x i : ℝ)*((x i : ℝ)-(μ+1))^2) :=
    Finset.sum_nonneg fun i _ ↦ mul_nonneg (Nat.cast_nonneg _) (sq_nonneg _)
  have hf₃ : μ^3-μ^2 ≤ f₃ := by
    apply (le_div_iff₀ hn').mpr
    have hc (i : Fin n) :
        (x i : ℝ) * ((x i : ℝ) - 1) * ((x i : ℝ) - 2) =
        (x i : ℝ)^3 - 3*(x i : ℝ)^2 + 2*x i := by ring
    simp only [hc, Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum]
    change _ ≤ s₃ - 3*s₂ + 2*s₁
    rw [hsum, hs₂, hs₁] at hsq
    rw [hs₂, hs₁]
    linarith only [hsq]
  rw [hf₂]
  have hneg := mul_nonneg (add_nonneg (sq_nonneg u) (sq_nonneg v)) (sub_nonneg.mpr hf₃)
  have huv := mul_nonneg (sq_nonneg μ) (mul_nonneg hu hv)
  linarith only [hneg, huv]

end UnivariateML.D6HyperPoisson

end
