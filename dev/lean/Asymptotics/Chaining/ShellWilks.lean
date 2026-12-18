module

public import Asymptotics.Chaining.Shell

set_option linter.style.header false

public section

open Metric Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ}

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ} {score : X → (EuclideanSpace ℝ (Fin d))} {J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))}

/-- Optimized contrast under a feasible quadratic trial and quadratic growth on the constraint. -/
theorem ShellLocalLikelihood.optimized_error
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → EuclideanSpace ℝ (Fin d)}
    {o : ℕ} (H : ShellLocalLikelihood o ν p ℓ score J) (hd : 0 < d) (hdo : d < o)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (D : Set (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ D m)
    (b : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (hCLT : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    (htrial : ∀ (n : ℕ) w, 0 < n → p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ p.domain →
      p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ D)
    (hgrowth : ∀ k : ℝ, (∀ v, k*‖v‖^2 ≤ ⟪J v,v⟫) →
      ∀ (n : ℕ) w, 0 < n → m.estimate n w ∈ D →
      let a := rootNError m.estimate p.truth n w
      (k/2)*‖a-b n w‖^2 ≤ (⟪J a,a⟫/2 - ⟪normalizedScore sample score n w,a⟫) -
        (⟪J (b n w),b n w⟫/2 - ⟪normalizedScore sample score n w,b n w⟫)) :
    TendstoInMeasure P (fun n w ↦
      sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      (⟪J (b n w),b n w⟫/2 - ⟪normalizedScore sample score n w,b n w⟫)) atTop (fun _ ↦ 0) := by
  obtain ⟨k, hk, hpos⟩ := exists_quadratic_lower_bound
    (J : EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)) H.positive
  exact (LocalLaw.near_mle_limit_on hk
    (H.localExpansion sample (H.peelingBound hd hdo sample)) hcons
    (LocalLaw.nearMaximizes_of_maximizes hmax) (boundedInProbability_of_limit hCLT) htrial
    (hgrowth k hpos)).2

end Asymptotics.Chaining
end
