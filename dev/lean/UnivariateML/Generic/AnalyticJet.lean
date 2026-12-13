module

public import Mathlib.Analysis.Calculus.FDeriv.Analytic

set_option linter.style.header false

/-!
# Analytic functions with vanishing derivatives

The power series on each diagonal suffices to prove local constancy.
If some derivative is nonzero, the preceding derivative instead has a
nonzero Fréchet derivative.

## Deviations

Neither implication requires finite dimensionality of the source.
-/

@[expose] public section

namespace UnivariateML.AnalyticJet

open Filter Topology

variable {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- If all derivatives of positive order vanish at a point of analyticity,
the function is constant near that point. -/
theorem flat {f : E → ℝ} {x : E} (hf : AnalyticAt ℝ f x)
    (h : ∀ k : ℕ, 0 < k → iteratedFDeriv ℝ k f x = 0) :
    ∀ᶠ y in 𝓝 x, f y = f x := by
  obtain ⟨p, r, hp⟩ := hf
  filter_upwards [hp.eventually_hasSum_sub] with y hy
  apply hy.unique
  rw [← hp.coeff_zero (fun _ ↦ y - x)]
  apply hasSum_single 0
  intro k hk
  have he := hp.factorial_smul (y - x) k
  rw [h k (Nat.pos_of_ne_zero hk), nsmul_eq_mul] at he
  exact (mul_eq_zero.mp he).resolve_left (Nat.cast_ne_zero.mpr k.factorial_ne_zero)

/-- A nonzero derivative of order k + 1 detects a nonzero derivative of the
order-k multilinear map. -/
theorem step (f : E → ℝ) (x : E) (k : ℕ) (h : iteratedFDeriv ℝ (k + 1) f x ≠ 0) :
    fderiv ℝ (iteratedFDeriv ℝ k f) x ≠ 0 := by
  intro hz
  apply h
  ext m
  rw [iteratedFDeriv_succ_apply_left, hz]
  rfl

end UnivariateML.AnalyticJet
