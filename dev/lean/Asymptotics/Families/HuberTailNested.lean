module

public import Asymptotics.Families.HuberTailLikelihood
public import Asymptotics.Families.GB2CubicNested
import all Asymptotics.Families.GB2CubicNested
import all Asymptotics.Families.RateupGlobalWindows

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
open Real Filter Topology ProbabilityTheory
open MeasureTheory hiding extend
namespace Asymptotics.HuberTail
open RateupGlobalWindows
open GB2Cubic (Paths Field cap cap_pos sectionPath section_continuous readPoint
  extend extend_continuous read_extend foldPoint width_fold)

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
  let d (j : ℕ) (g : Paths) := g + CubicGaussian.penalty (cap j) 12
  have hd (j) : Continuous (d j) := continuous_id.add continuous_const
  let W (j) : ProbabilityMeasure Paths := (Q j).map (extend ∘ d j)
  have he (m n : ℕ) (hmn : m ≤ n) : (W n : Measure Paths).map
      (shrink (cap m) (cap n) (cap_pos _) (radius_mono hmn)) = W m := by
    let R := shrink (cap m) (cap n) (cap_pos _) (radius_mono hmn)
    have hR : Continuous R := shrink_continuous _ _ _ _
    have h₁ := (hl n).continuous_comp (hR.comp extend_continuous)
    have h₂ := (hl m).continuous_comp extend_continuous
    have heq : ∀ᶠ k in atTop, ∀ ω : Ω, R (extend (likelihood hb (cap_pos n) s k ω)) =
        extend (likelihood hb (cap_pos m) s k ω) := by
      filter_upwards [(good_eventually hb (cap n)).choose_spec.2,
        (good_eventually hb (cap m)).choose_spec.2] with k hn hm ω
      ext t
      let u := rescale (cap m) (cap n) (cap_pos m) (radius_mono hmn) t
      have hu : cap n * (u:ℝ) = cap m * (t:ℝ) := by
        change cap n * (cap m/cap n*(t:ℝ)) = _
        field_simp [(cap_pos n).ne']
      change likelihood hb (cap_pos n) s k ω (foldPoint u) =
        likelihood hb (cap_pos m) s k ω (foldPoint t)
      simp only [likelihood,ContinuousMap.coe_mk,mass,row,ite_eq_left hn,ite_eq_left hm,
        width_fold (cap_pos n),width_fold (cap_pos m),hu]
    have h := congrArg (fun p : ProbabilityMeasure Paths ↦ (p : Measure Paths))
      (tendsto_nhds_unique_of_eventuallyEq h₁.tendsto h₂.tendsto (by
        filter_upwards [heq] with k hk
        exact Subtype.ext (congrArg (fun f : Ω → Paths ↦ P.map f) (funext hk))))
    change ((Q n : Measure Paths).map (extend ∘ d n)).map R =
      (Q m : Measure Paths).map (extend ∘ d m)
    rw [Measure.map_map hR.measurable (extend_continuous.comp (hd n)).measurable]
    exact h
  let H := nestedLaw W he
  have hs (j) : H.map (sectionPath j) = (Q j : Measure Paths).map (d j) := by
    let read (g : Paths) := g.comp readPoint
    have hr : Continuous read := ContinuousMap.continuous_precomp _
    change H.map (read ∘ fun f : Field ↦ f j) = _
    rw [← Measure.map_map hr.measurable (measurable_pi_apply j),nestedLaw_eval W he]
    change ((Q j : Measure Paths).map (extend ∘ d j)).map read = _
    rw [Measure.map_map hr.measurable (extend_continuous.comp (hd j)).measurable]
    exact congrArg (fun a ↦ (Q j : Measure Paths).map a) (funext fun g ↦ read_extend (d j g))
  refine ⟨⟨H,inferInstance⟩,nestedLaw_coherent W he,fun j ↦ ⟨Q j,hm j,hs j⟩,?_⟩
  change ∀ j, TendstoInDistribution (likelihood hb (cap_pos j) s) atTop
    (sectionPath j) (fun _ ↦ P) H
  intro j
  refine ⟨(hl j).forall_aemeasurable,(section_continuous j).measurable.aemeasurable,?_⟩
  have heq : (⟨H.map (sectionPath j),by
      let _ := (section_continuous j).measurable.aemeasurable (μ := H)
      infer_instance⟩ : ProbabilityMeasure Paths) = (Q j).map (d j) := Subtype.ext (hs j)
  rw [heq]
  exact (hl j).tendsto

theorem half_law (hb : Base b) (s : IIDSample P N) :
    ∃ H : ProbabilityMeasure Field, (∀ᵐ f ∂(H : Measure Field), Coherent f) ∧
      ∀ j, TendstoInDistribution (likelihood hb (cap_pos j) s) atTop
        (sectionPath j) (fun _ ↦ P) (H : Measure Field) := by
  obtain ⟨H,hc,_,hl⟩ := half_law_sections hb s
  exact ⟨H,hc,hl⟩

end Asymptotics.HuberTail
end
