module

public import UnivariateML.Family.Poilog
public import Asymptotics.ExpFamily.Poisson
import all Asymptotics.ExpFamily.Poisson

set_option linter.style.header false

/-! # Poisson-lognormal model with sdlog held at zero

The log intensity is the natural Poisson parameter. The log factorial
drops out of sample comparisons, with no change in the information.

## Deviations

These root-n results require sdlog to be held at zero. They are not
the law of the estimator obtained by optimizing over nonnegative sdlog.
-/

@[expose] public section

open Filter Topology Set MeasureTheory ProbabilityTheory UnivariateML.Poilog

namespace Asymptotics.Poilog

local notation "V" => EuclideanSpace ℝ (Fin 1)

open ExpFamily.Poisson

noncomputable def boundaryLog (k : ℕ) (p : V) := Real.log (mass (p 0, 0) k)

theorem law_boundary (p : V) : law (p 0, 0) = model.law p := by
  rw [law_zero_scale, law_eq]
  congr 1
  exact NNReal.eq (Real.coe_toNNReal _ (Real.exp_pos _).le)

theorem boundary_reduction (k : ℕ) (p : V) :
    boundaryLog k p = model.logDensity k p - Real.log (k.factorial : ℝ) := by
  rw [boundaryLog, mass_zero_scale, UnivariateML.MixedPoisson.pmf,
    Real.log_div (by positivity) (by positivity), Real.log_mul (by positivity) (by positivity),
    Real.log_pow, Real.log_exp, Real.log_exp]
  change _ = (inner ℝ (statistic k) p - Real.exp (p 0)) - _
  rw [statistic_inner]
  ring

private theorem minimal (p : V) : model.MinimalAt p := by
  rw [ExpFamily.Model.MinimalAt, information_eq]
  exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ Real.exp_pos _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V}

omit [IsProbabilityMeasure P] in
private theorem max_equiv (sample : IIDSample P (model.law p)) (n : ℕ) (ω : Ω) (z : V) :
    IsMaxOn (sampleLogLikelihood sample boundaryLog n ω) univ z ↔
    IsMaxOn (sampleLogLikelihood sample model.logDensity n ω) model.domain z := by
  have he (u : V) : sampleLogLikelihood sample boundaryLog n ω u =
      sampleLogLikelihood sample model.logDensity n ω u -
        ∑ i ∈ Finset.range n, Real.log ((sample.obs i ω).factorial : ℝ) := by
    unfold sampleLogLikelihood
    simp_rw [boundary_reduction,Finset.sum_sub_distrib]
  change _ ↔ IsMaxOn _ univ _
  simp only [isMaxOn_iff, he, sub_le_sub_iff_right]

theorem boundary_eventual (sample : IIDSample P (law (p 0, 0))) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∃ q : V, IsMaxOn (sampleLogLikelihood sample boundaryLog n ω) univ q := by
  revert sample
  rw [law_boundary]
  intro sample
  filter_upwards [model.ae_eventually_exists_mle (mem_univ p) (minimal p) sample] with ω hω
  filter_upwards [hω] with n hn
  obtain ⟨q,_,hq⟩ := hn
  exact ⟨q,(max_equiv sample n ω q).mpr hq⟩

theorem boundary_limit (sample : IIDSample P (law (p 0, 0))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample boundaryLog univ m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p (Matrix.diagonal (fun _ ↦ Real.exp (p 0))) := by
  revert hmax sample
  rw [law_boundary]
  intro sample hmax
  rw [← information_eq]
  apply model.mle_limit (mem_univ p) (minimal p) sample m
  unfold MaximizesInProbability at hmax ⊢
  simp_rw [max_equiv] at hmax
  exact hmax

end Asymptotics.Poilog
end
