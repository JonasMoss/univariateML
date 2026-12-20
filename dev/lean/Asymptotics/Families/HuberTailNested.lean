module

public import Asymptotics.Families.HuberTailLikelihood
public import Asymptotics.Families.GB2CubicNested

set_option linter.style.header false

/-! # Coherent likelihood limits across Huber tail windows

On every smaller interval the restricted empirical path eventually agrees
with the path built on that interval. Uniqueness of weak limits gives
consistent laws. Reading their nested extension at nonnegative widths
recovers the compact Gaussian laws with cubic drift.

## Deviations

Location and scale are fixed at standardized normal truth. Coherence and
convergence of the compact restrictions do not assert localization of
the maximizing width.
-/

public section
open Real Filter Topology ProbabilityTheory MeasureTheory
namespace Asymptotics.HuberTail
open RateupGlobalWindows
open GB2Cubic (Paths Field cap cap_pos sectionPath)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable {b : ℕ → ℝ}
local notation "N" => gaussianReal 0 1

theorem half_law_sections (hb : Base b) (s : IIDSample P N) :
    ∃ H : ProbabilityMeasure Field, (∀ᵐ f ∂(H : Measure Field), Coherent f) ∧
      (∀ j, ∃ Q : ProbabilityMeasure Paths, CubicGaussian.Marginals (covariance (cap j)) Q ∧
        (H : Measure Field).map (sectionPath j) =
          (Q : Measure Paths).map (fun g ↦ g + CubicGaussian.penalty (cap j) 12)) ∧
      ∀ j, TendstoInDistribution (likelihood hb (cap_pos j) s) atTop
        (sectionPath j) (fun _ ↦ P) (H : Measure Field) := by
  choose Q hm hl using fun j ↦ likelihood_limit hb (cap_pos j) s
  obtain ⟨H,hc,hs,hw⟩ := GB2Cubic.nested_sections (fun j ↦ CubicGaussian.penalty (cap j) 12) hl
    fun m n _ ↦ by
      filter_upwards [(good_eventually hb (cap n)).choose_spec.2,
        (good_eventually hb (cap m)).choose_spec.2] with k hn hm ω u t h
      simp only [likelihood,ContinuousMap.coe_mk,mass,row,ite_eq_left hn,ite_eq_left hm,h]
  exact ⟨H,hc,fun j ↦ ⟨Q j,hm j,hs j⟩,hw⟩

theorem half_law (hb : Base b) (s : IIDSample P N) :
    ∃ H : ProbabilityMeasure Field, (∀ᵐ f ∂(H : Measure Field), Coherent f) ∧
      ∀ j, TendstoInDistribution (likelihood hb (cap_pos j) s) atTop
        (sectionPath j) (fun _ ↦ P) (H : Measure Field) := by
  obtain ⟨H,hc,_,hl⟩ := half_law_sections hb s
  exact ⟨H,hc,hl⟩

end Asymptotics.HuberTail
end
