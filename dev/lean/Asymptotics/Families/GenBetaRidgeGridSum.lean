module

public import Asymptotics.Families.GenBetaRidgeGaussian
public import Asymptotics.Basic.NormalizedGaussian

set_option linter.style.header false

/-! # Exact stability of normalized independent Gaussian sums

The row replacement uses independent copies of the finite grid law.
Their normalized sum has the same joint law, even when the covariance
matrix is singular.

## Deviations

The rows must be independent, centered and identically distributed.
The sample size is positive.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {J : Type*} [Fintype J] {a : J → ℝ}

theorem grid_sum_law_of_indep {n : ℕ} (hn : 0 < n) {X : Fin n → Ω → J → ℝ}
    (hi : iIndepFun X P) (hl : ∀ i, HasLaw (X i) (gridGaussian a) P) :
    HasLaw (fun ω j ↦ (∑ i, X i ω j) / sqrt n) (gridGaussian a) P :=
  normalized_gaussian_pi (grid_mean a) hn hi hl

theorem grid_sum_law (s : IIDSample P (gridGaussian a)) {n : ℕ} (hn : 0 < n) :
    HasLaw (fun ω j ↦ (∑ i : Fin n, s.obs i ω j) / sqrt n) (gridGaussian a) P :=
  grid_sum_law_of_indep hn (X := fun i ↦ s.obs i)
    (s.independent.precomp Fin.val_injective) (fun i ↦ s.law i)

end Asymptotics.GenBetaRidge
end
