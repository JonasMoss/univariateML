module

public import Asymptotics.Monotone.Crossings
public import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Monotone

open Endpoint

/-- Re-derivation of the regular endpoint MLE limit via generic crossings. -/
theorem powerBeta_regular_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    TendstoInDistribution (fun n ω ↦ regularRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal ((α-2)/α))) := by
  refine limit_of_crossings B.estimate 1 regularRate
    (fun n ↦ (B.measurable_estimate n).aemeasurable) ?_
    (fun n v ↦ gaussianCrossing s regularRate n v) univ dense_univ ?_ ?_
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  · intro v _
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hp : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
      apply ae_all_iff.mpr
      intro i
      apply (s.law i).ae_iff (by fun_prop) |>.mpr
      filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
      exact hx.1
    filter_upwards [hp,hB n hn] with w hw hm
    have hroot := (likelihood_max_iff hn (show 1 < α by linarith) _ hw _).mp hm
    exact (root_tail (T := univ)
      (F := {b | ∀ i : Fin n, s.obs i w < b})
      (fun _ hx _ _ hle i ↦ (hx i).trans_le hle)
      (endpointScore_strictAnti hn (by linarith) _ hw)
      hroot.1 hroot.2 (mem_univ _)).symm
  · intro v _
    exact regular_crossing_limit hα s v

end Asymptotics.Monotone

end
