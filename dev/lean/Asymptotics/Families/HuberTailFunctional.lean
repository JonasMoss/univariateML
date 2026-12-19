module

public import Asymptotics.Families.HuberTailVector
public import Asymptotics.Families.RateupCompactCusp

set_option linter.style.header false

/-! # Functional Gaussian limits for unbounded iid contributions

Combine the signed Lyapunov argument with the same covering and
increment assumptions as the compact cusp theorem. The third moment
condition is pointwise in the index, including singular projections.

## Deviations

The paths are anchored and continuous. Tightness uses second moments
of increments against a power of the distance on a compact index set.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RareProjection
open Chaining Cusp RateupCompactCusp

variable {Ω X T : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    [MetricSpace T] [CompactSpace T] [DecidableEq T]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

theorem functional_limit (sample : IIDSample P ν) (D : ℕ → T → X → ℝ)
    (hm : ∀ n t, Measurable (D n t)) (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (hobs : ∀ n x, Continuous (fun t ↦ D n t x))
    (hmean : ∀ n, Continuous (fun t ↦ ∫ x, D n t x ∂ν))
    (t₀ : T) (hzero : ∀ n x, D n t₀ x = 0)
    {c : ℝ≥0∞} (hc : c < ∞) {d q : ℝ}
    (hcov : HasCoveringExponent (univ : Set T) c d)
    (hd : 0 < d) (hq : d < q) (M : ℝ≥0)
    (hinc : ∀ (n : ℕ) s t, (n : ℝ) * (∫ x, (D n s x - D n t x) ^ 2 ∂ν)
      ≤ (M : ℝ) * dist s t ^ q)
    (C : T → T → ℝ)
    (hsmall : ∀ t, Small ν (fun n x ↦ D n t x - ∫ z, D n t z ∂ν))
    (hlim : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x,
      (D n s x - ∫ z,D n s z ∂ν) * (D n t x - ∫ z,D n t z ∂ν) ∂ν) atTop (𝓝 (C s t))) :
    ∃ Q : ProbabilityMeasure C(T, ℝ),
      TendstoInDistribution (centeredPath sample D hobs hmean) atTop id (fun _ ↦ P)
        (Q : Measure C(T, ℝ)) ∧
      ∀ I : Finset T, (Q : Measure C(T, ℝ)).map (fun f : C(T, ℝ) ↦ I.restrict (f : T → ℝ)) =
        RateupGaussianProcess.gaussianMarginal C I := by
  let F (n : ℕ) (t : T) (x : X) := D n t x - ∫ z,D n t z ∂ν
  have hF2 (n t) : MemLp (F n t) 2 ν := (h2 n t).sub (memLp_const _)
  have hF0 (n t) : (∫ x,F n t x ∂ν) = 0 := by
    unfold F
    rw [integral_sub ((h2 n t).integrable (by norm_num)) (integrable_const _)]
    simp
  have hC := RateupGaussianProcess.kernel_posSemidef_of_moments F hF2 C hlim
  exact centered_functional_limit_of_fdd sample D hm h2 hobs hmean t₀ hzero hc hcov hd hq M
    (fun _ _ ↦ 0) (by simpa only [sub_zero] using hinc) C fun I ↦
      vector_limit sample (fun n (t : I) ↦ F n t) (fun t ↦ hsmall t)
        (fun n t ↦ hF2 n t) (fun n t ↦ hF0 n t) (fun (s t : I) ↦ C s t)
        (hC I) (fun s t ↦ hlim s t)

end Asymptotics.RareProjection
end
