module

public import UnivariateML.Family.AE3GB2

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Real Set
open UnivariateML.ExpSumSeparation (gb2Kernel)

namespace UnivariateML.BW1Transfers

noncomputable section

variable {n : ℕ}

/-- Upper-shape, power and scale coordinates when the lower shape is one. -/
def lowerUnit (v : ℝ × ℝ × ℝ) : AE3GB2.Parameters := (v.1, v.2.1, 1, v.2.2)

/-- Lower-shape, power and scale coordinates when the upper shape is one. -/
def upperUnit (v : ℝ × ℝ × ℝ) : AE3GB2.Parameters := (1, v.2.1, v.1, v.2.2)

/-- The reciprocal chart inverts scale and preserves both free shapes. -/
def reciprocalScale (v : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ :=
  (v.1, v.2.1, v.2.2⁻¹)

private theorem reciprocalScale_twice (v : ℝ × ℝ × ℝ) :
    reciprocalScale (reciprocalScale v) = v := by
  rcases v with ⟨k,c,s⟩
  simp [reciprocalScale]

private theorem softplus_neg (t : ℝ) :
    log (1 + exp (-t)) = log (1 + exp t) - t := by
  have H : 1 + exp t = exp t * (1 + exp (-t)) := by
    rw [mul_add, mul_one, ← exp_add, add_neg_cancel, exp_zero, add_comm]
  rw [H, log_mul (exp_pos _).ne' (by positivity), log_exp]
  ring

private theorem logBeta_swap (k : ℝ) : Beta.logBeta (1, k) = Beta.logBeta (k, 1) := by
  unfold Beta.logBeta Beta.normalizer
  rw [mul_comm (Gamma 1), add_comm (1 : ℝ)]

/-- Translation by the held minimum preserves the entire weighted likelihood. -/
theorem shifted_likelihood {P : Type*} (m : ℝ) (param : P → AE3GB2.Parameters)
    (w : Fin n → ℕ) (v : P) (x : Fin n → ℝ) :
    AE3GB2.likelihood m param w v (fun i ↦ x i + m) =
      AE3GB2.likelihood 0 param w v x := by
  rcases h : param v with ⟨u,p,l,s⟩
  simp [AE3GB2.likelihood, h, gb2Kernel]

/-- Reciprocal observations in the unit-upper chart have the unit-lower
weighted likelihood plus the reciprocal Jacobian. The identity permits zero
counts and repeated observations. -/
theorem reciprocal_likelihood (w : Fin n → ℕ) (v : ℝ × ℝ × ℝ)
    (x : Fin n → ℝ) :
    AE3GB2.likelihood 0 upperUnit w (reciprocalScale v) (fun i ↦ (x i)⁻¹) =
      AE3GB2.likelihood 0 lowerUnit w v x + ∑ i, (w i : ℝ) * (2 * log (x i)) := by
  rcases v with ⟨k,c,s⟩
  unfold AE3GB2.likelihood
  dsimp [upperUnit, lowerUnit, reciprocalScale]
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have hz : (-c) * (-log s) + c * (-log (x i)) =
      -((-c) * log s + c * log (x i)) := by ring
  rw [← mul_add]
  congr 1
  simp only [gb2Kernel, sub_zero, log_inv, ← exp_add, hz, softplus_neg,
    logBeta_swap k]
  ring

/-- Translating by the held minimum sends every strict-support winner to
a winner, with arbitrary natural counts. -/
theorem shifted_winner {P : Type*} (m : ℝ) (param : P → AE3GB2.Parameters)
    (w : Fin n → ℕ) (x : Fin n → ℝ) (p : P) :
    UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w)
        (fun i ↦ x i + m) p ↔
      UniqueAE.Winner (AE3GB2.domain 0 param) (AE3GB2.likelihood 0 param w) x p := by
  have hd (q : P) : (q, fun i ↦ x i + m) ∈ AE3GB2.domain m param ↔
      (q, x) ∈ AE3GB2.domain 0 param := by
    simp [AE3GB2.domain]
  simp only [UniqueAE.Winner, hd, shifted_likelihood]

private theorem reciprocal_domain (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) :
    (reciprocalScale p, fun i ↦ (x i)⁻¹) ∈ AE3GB2.domain 0 upperUnit ↔
      (p, x) ∈ AE3GB2.domain 0 lowerUnit := by
  simp [AE3GB2.domain, upperUnit, lowerUnit, reciprocalScale, and_left_comm]

/-- A winner in the unit-lower chart is equivalent to a winner in
the reciprocal unit-upper chart. This transports both winners of a tie,
including their distinct first coordinates. -/
theorem reciprocal_winner (w : Fin n → ℕ) (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) :
    UniqueAE.Winner (AE3GB2.domain 0 upperUnit) (AE3GB2.likelihood 0 upperUnit w)
        (fun i ↦ (x i)⁻¹) (reciprocalScale p) ↔
      UniqueAE.Winner (AE3GB2.domain 0 lowerUnit) (AE3GB2.likelihood 0 lowerUnit w) x p := by
  constructor
  · intro hp
    refine ⟨(reciprocal_domain x p).mp hp.1, fun q hq ↦ ?_⟩
    have H := hp.2 (reciprocalScale q) ((reciprocal_domain x q).mpr hq)
    rw [reciprocal_likelihood, reciprocal_likelihood] at H
    exact le_of_add_le_add_right H
  · intro hp
    refine ⟨(reciprocal_domain x p).mpr hp.1, fun q hq ↦ ?_⟩
    obtain ⟨v, rfl⟩ : ∃ v, q = reciprocalScale v :=
      ⟨reciprocalScale q, (reciprocalScale_twice q).symm⟩
    rw [reciprocal_likelihood, reciprocal_likelihood]
    exact add_le_add_left (hp.2 v ((reciprocal_domain x v).mp hq)) _

end

end UnivariateML.BW1Transfers

end
