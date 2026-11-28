module

public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import UnivariateML.Generic.W1Bounds

set_option linter.style.header false

/-! Enclosing the logarithmic Gamma function by convexity and recurrence. -/

@[expose] public section

namespace UnivariateML.MC3GammaBounds

open Set Real

private theorem logGamma_step {x : ℝ} (hx : 0 < x) :
    log (Gamma (x + 1)) = log (Gamma x) + log x := by
  rw [Gamma_add_one hx.ne', log_mul hx.ne' (Gamma_pos_of_pos hx).ne', add_comm]

/-- The convexity bounds for the classical logarithmic Gamma sequence.
The two finite sums use only logarithms of positive arguments, which can
be enclosed over rationals using `W1Bounds.log_mem_Icc` and inversion. -/
theorem logGamma_interval {x : ℝ} (hx : 0 < x) (hx₁ : x ≤ 1) {N : ℕ}
    (hN : 0 < N) (j : ℕ) :
    let L := BohrMollerup.logGammaSeq x N + ∑ k ∈ Finset.range j, log (x + k)
    let E := x * log ((N : ℝ) + 1) - x * log (N : ℝ)
    log (Gamma (x + j)) ∈ Icc L (L + E) := by
  intro L E
  have hlo := BohrMollerup.ge_logGammaSeq convexOn_log_Gamma @logGamma_step hx hN.ne'
  have hhi := BohrMollerup.le_logGammaSeq convexOn_log_Gamma @logGamma_step hx hx₁ N
  have hrec := BohrMollerup.f_add_nat_eq (f := fun x ↦ log (Gamma x)) @logGamma_step hx j
  simp only [Function.comp_apply, Gamma_one, log_one, zero_add] at hlo hhi hrec
  dsimp [L, E]
  exact ⟨by linarith, by linarith⟩

end UnivariateML.MC3GammaBounds
end
