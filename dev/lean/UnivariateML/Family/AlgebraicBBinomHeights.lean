module

public import UnivariateML.Family.BBinomCritical
public import UnivariateML.Family.D7BBinom
public import UnivariateML.Generic.AlgebraicDerivations
public import UnivariateML.Generic.D8ExpInteger

import Mathlib.Tactic

set_option linter.style.header false

/-!
# Algebraic heights at fixed beta-binomial sizes

The unattained heights come from the binomial face, the binary endpoint
face or a point mass. Their algebraicity separates them from the fitted
Poisson height whenever the total count is positive.

## Deviations

None. The fixed size is arbitrary and the sample must be nonempty and feasible.
-/

@[expose] public section

open Set Real

namespace UnivariateML.AlgebraicBBinomHeights

open BetaBinomial

private theorem exp_log_isAlgebraic {t : ℝ} (ht : IsAlgebraic ℚ t) :
    IsAlgebraic ℚ (exp (log t)) := by
  by_cases h : t = 0
  · rw [h, log_zero, exp_zero]
    exact isAlgebraic_one
  rw [exp_log_eq_abs h]
  rcases le_total 0 t with h₁ | h₁
  · rwa [abs_of_nonneg h₁]
  · rw [abs_of_nonpos h₁]
    exact ht.neg

/-- The fitted binomial likelihood is algebraic, also for the recoded endpoint data. -/
theorem binomial_height_isAlgebraic {n : ℕ} (m : ℕ) (x : Fin n → ℕ) :
    IsAlgebraic ℚ (exp (binomialLogLik m x (proportion m x))) := by
  have hp : IsAlgebraic ℚ (proportion m x) := by
    simpa [proportion, mean, countSum] using
      (isAlgebraic_ratCast ℚ (A := ℝ) ((∑ i, (x i : ℚ)) / n / m))
  rw [binomialLogLik, exp_sum]
  refine (IsIntegral.prod _ fun i _ ↦ ?_).isAlgebraic
  rw [exp_add, exp_add, exp_nat_mul, exp_nat_mul]
  exact (((exp_log_isAlgebraic (isAlgebraic_natCast _)).mul
    ((exp_log_isAlgebraic hp).pow _)).mul
      ((exp_log_isAlgebraic (isAlgebraic_one.sub hp)).pow _)).isIntegral

/-- At each feasible size the likelihood height is algebraic, whether
attained at a critical point or approached on an excluded face. -/
theorem held_size_height_isAlgebraic {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    IsAlgebraic ℚ (exp (sSup (L '' domain))) := by
  intro L
  by_cases h : ∃ q ∈ domain, IsMaxOn L domain q
  · obtain ⟨q,hq,hm⟩ := h
    have hg : IsGreatest (L '' domain) (L q) :=
      ⟨⟨q,hq,rfl⟩, by rintro _ ⟨r,hr,rfl⟩; exact hm hr⟩
    rw [hg.csSup_eq]
    exact algebraic_of_derivations_zero (critical_derivation_zero x hx q hq hm)
  have hne : (L '' domain).Nonempty := ⟨_, (1,1), ⟨one_pos,one_pos⟩, rfl⟩
  have hc := mt (D7BBinom.held_size_criterion hn x hx).1.mpr h
  obtain ⟨hbin,hzero,hfull,hend,_⟩ := D7BBinom.held_size_failure hn x hx
  have hm : 0 < m := Nat.pos_of_ne_zero fun he ↦ hc (.inl he)
  by_cases hi : ∃ i, 0 < x i ∧ x i < m
  · have hm₂ : 2 ≤ m := by obtain ⟨i,h₁,h₂⟩ := hi; omega
    have hv : variance x ≤ (m : ℝ) * proportion m x * (1 - proportion m x) :=
      le_of_not_gt fun hgt ↦ hc (.inr (.inr ⟨hm₂,hi,hgt⟩))
    rw [(hbin hi hv).1.1.csSup_eq hne]
    exact binomial_height_isAlgebraic m x
  have he (i : Fin n) : x i = 0 ∨ x i = m := by
    have := hx i
    have := not_exists.mp hi i
    omega
  by_cases hz : ∃ i, x i = 0
  · by_cases hf : ∃ i, x i = m
    · have hm₂ : 2 ≤ m := by
        by_contra! hlt
        have hm₁ : m = 1 := by omega
        exact hc (.inr (.inl ⟨hm₁,hz,hm₁ ▸ hf⟩))
      rw [(hend hm₂ he hz hf).1.1.csSup_eq hne]
      exact binomial_height_isAlgebraic 1 _
    rw [(hzero hm fun i ↦ (he i).resolve_right (not_exists.mp hf i)).1.csSup_eq hne, exp_zero]
    exact isAlgebraic_one
  rw [(hfull hm fun i ↦ (he i).resolve_left (not_exists.mp hz i)).1.csSup_eq hne, exp_zero]
  exact isAlgebraic_one

/-- Exclude a tie of the fixed-size log supremum with the fitted Poisson log height. -/
theorem held_size_ne_poisson {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) (ht : 0 < ∑ i, x i) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    sSup (L '' domain) ≠ BinomialSize.poissonLogLik x := by
  intro L heq
  have ha := held_size_height_isAlgebraic hn x hx
  change IsAlgebraic ℚ (exp (sSup (L '' domain))) at ha
  rw [heq, BinomialSize.poissonLogLik, exp_sum] at ha
  apply D8ExpInteger.fitted_poisson_height_transcendental hn x ht
  convert ha using 1
  apply Finset.prod_congr rfl
  intro i _
  have hμ : 0 < BinomialSize.mean x := by
    unfold BinomialSize.mean
    rw [← Nat.cast_sum]
    exact div_pos (Nat.cast_pos.mpr ht) (Nat.cast_pos.mpr hn)
  rw [exp_sub, exp_sub, exp_nat_mul, exp_log hμ,
    exp_log (Nat.cast_pos.mpr (Nat.factorial_pos _)), exp_neg]
  unfold BinomialSize.mean
  rw [Nat.cast_sum]
  ring

end UnivariateML.AlgebraicBBinomHeights

end
