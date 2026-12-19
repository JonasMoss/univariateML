module

public import Asymptotics.Families.HuberNormalLAN
import all Asymptotics.NonSmooth.Laplace
import all Asymptotics.Families.HuberEndpointConsistency

set_option linter.style.header false

/-! # Local likelihood at the Laplace Huber face

Apply the uniform location and scale expansion to the nonsmooth
Laplace likelihood with its symmetric choice of sign at zero.

## Deviations

Standardized truth and bounded root-n neighborhoods in location
and effective scale.
-/

public section

open Real MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.HuberFaceScore
open NonSmooth NonSmooth.Laplace LeftHuberLaplaceMoments

private theorem laplaceLaw : law = LocScale.law loss center := by
  unfold law HuberEndpointConsistency.chartLaw LocScale.law
  congr 1
  funext x
  rw [truth_density,LocScale.exp_logDensity center_mem]
  simp [center,baseDensity_eq]

theorem laplaceLAN {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P law) {R ε : ℝ} (hR : 0 ≤ R) (he : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ, |m| ≤ R / sqrt n ∧ |σ-1| ≤ R / sqrt n ∧
      ε ≤ |sharpGain loss s n ω m σ -
        quadratic laplaceInfo (normalizedScore s laplaceScore n ω) (localParam n m σ)|})
      atTop (𝓝 0) := by
  apply sharpLAN s laplaceMoments _ _ hR he
  · revert s
    rw [laplaceLaw]
    intro s
    exact (nonSmooth center_mem).toRegular s
  · intro z h
    rw [score_projection center_mem]
    simp [laplaceScore,rotate,center,basis,scaleScore,PiLp.inner_apply,Fin.sum_univ_two]
    ring

end Asymptotics.HuberFaceScore
end
