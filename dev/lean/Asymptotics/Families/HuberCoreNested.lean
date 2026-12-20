module

public import Asymptotics.Families.HuberCoreLikelihood
public import Asymptotics.Families.GB2CubicNested

set_option linter.style.header false

/-! # Coherent likelihood limits across Huber core windows

On every smaller interval the restricted empirical path agrees exactly
with the path built on that interval. Uniqueness of weak limits gives
consistent laws. Reading their nested extension at nonnegative widths
recovers the compact Gaussian laws with cubic drift.

## Deviations

Location and effective scale are fixed at Laplace truth. Coherence and
convergence of the compact restrictions do not assert localization of
the maximizing width.
-/

public section
open Real Filter Topology ProbabilityTheory MeasureTheory
namespace Asymptotics.HuberCore
open LeftHuberLaplaceMoments RateupGlobalWindows
open GB2Cubic (Paths Field cap cap_pos sectionPath)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem half_law_sections (s : IIDSample P law) :
    ∃ H : ProbabilityMeasure Field, (∀ᵐ f ∂(H : Measure Field), Coherent f) ∧
      (∀ j, ∃ Q : ProbabilityMeasure Paths, Marginals (cap j) Q ∧
        (H : Measure Field).map (sectionPath j) =
          (Q : Measure Paths).map (fun g ↦ g + driftPath (cap j))) ∧
      ∀ j, TendstoInDistribution (likelihood (cap_pos j) s) atTop
        (sectionPath j) (fun _ ↦ P) (H : Measure Field) := by
  choose Q hm hl using fun j ↦ likelihood_limit (cap_pos j) s
  obtain ⟨H,hc,hs,hw⟩ := GB2Cubic.nested_sections (fun j ↦ driftPath (cap j)) hl
    fun m n _ ↦ .of_forall fun k ω u t h ↦ by simp only [likelihood,ContinuousMap.coe_mk,D,h]
  exact ⟨H,hc,fun j ↦ ⟨Q j,hm j,hs j⟩,hw⟩

theorem half_law (s : IIDSample P law) :
    ∃ H : ProbabilityMeasure Field, (∀ᵐ f ∂(H : Measure Field), Coherent f) ∧
      ∀ j, TendstoInDistribution (likelihood (cap_pos j) s) atTop
        (sectionPath j) (fun _ ↦ P) (H : Measure Field) := by
  obtain ⟨H,hc,_,hl⟩ := half_law_sections s
  exact ⟨H,hc,hl⟩

end Asymptotics.HuberCore
end
