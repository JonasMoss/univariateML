module

public import Asymptotics.Families.HuberCoreNested
public import Asymptotics.Families.HuberCoreEscape
public import Asymptotics.Families.GB2CubicHalfLine

set_option linter.style.header false

/-! # The global limiting criterion at Laplace truth

The sample envelope gives a uniform bound on the probability of an
open crossing event under every section law. Coherence and Gaussian
uniqueness then give a single almost surely attained maximum over all
nonnegative widths.

## Deviations

The process is represented by its countably many coherent compact
restrictions. The observations have standardized Laplace law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open GB2Cubic (Field Window Paths cap cap_pos sectionPath section_continuous Solved
  width width_bounds width_surj step_cube step_pos step_nonneg step_limit outcome)

def Sections (s : IIDSample P law) (H : Measure Field) [IsProbabilityMeasure H] :=
  ∀ j, TendstoInDistribution (likelihood (cap_pos j) s) atTop (sectionPath j) (fun _ ↦ P) H

def Limit (H : Measure Field) :=
  (∀ᵐ f ∂H, RateupGlobalWindows.Coherent f) ∧
  (∀ j, ∃ Q : ProbabilityMeasure Paths, Marginals (cap j) Q ∧
    H.map (sectionPath j) = (Q : Measure Paths).map (fun g ↦ g + driftPath (cap j))) ∧
  ∀ᵐ f ∂H, Solved f

private theorem bound (s : IIDSample P law) {H : Measure Field} [IsProbabilityMeasure H]
    (hw : Sections s H) :
    ∃ c > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ B : ℝ, ∀ j,
      H {f | ∃ t : Window, B - c * width (cap j) t ^ 3 < sectionPath j f t} ≤ η := by
  obtain ⟨δ,k,hd,hk,h⟩ := upper s
  refine ⟨k,hk,?_⟩
  intro η hη
  obtain ⟨B,_,hb⟩ := h _ hη
  refine ⟨B,?_⟩
  intro j
  let E := {g : Paths | ∃ t, B - k * width (cap j) t ^ 3 < g t}
  have he : IsOpen E := by
    simp only [E,ofPred_exists]
    exact isOpen_iUnion fun t ↦ isOpen_lt continuous_const (continuous_eval_const t)
  have hl := hw j
  let L := likelihood (cap_pos j) s
  have hu : (H.map (sectionPath j)) E ≤ liminf (fun n ↦ (P.map (L n)) E) atTop :=
    ProbabilityMeasure.le_liminf_measure_open_of_tendsto hl.tendsto he
  rw [Measure.map_apply (section_continuous j).measurable he.measurableSet] at hu
  refine hu.trans (liminf_le_of_frequently_le (Eventually.frequently ?_))
  have ht : Tendsto (fun n ↦ GB2Cubic.step n * cap j) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const (cap j)
  filter_upwards [hb,eventually_gt_atTop 0,ht.eventually (gt_mem_nhds hd)] with n hn hp hd'
  rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) he.measurableSet]
  refine (measure_mono ?_).trans hn.le
  rintro ω ⟨t,ht⟩
  let u := GB2Cubic.step n * width (cap j) t
  have hm : u ∈ Icc 0 δ := ⟨GB2Cubic.scaled_width (cap_pos j) n t,
    (mul_le_mul_of_nonneg_left (width_bounds (cap_pos j) t).2 (step_nonneg n)).trans hd'.le⟩
  refine ⟨0,1,u,by simpa using hd.le,by simpa using hd.le,hm,?_⟩
  have hu' : n * energy 0 1 u = width (cap j) t ^ 3 := by
    simp [energy,u,mul_pow,← mul_assoc,step_cube hp]
  rw [hu']
  have heq : full s n ω 0 1 u = L n ω t := by
    simp [full,sharpGain,L,likelihood,D,u]
  exact heq.symm ▸ ht

theorem half_solution (s : IIDSample P law) :
    ∃ H : ProbabilityMeasure Field, Limit (H : Measure Field) ∧ Sections s H := by
  obtain ⟨H,hc,hs,hl⟩ := half_law_sections s
  refine ⟨H,⟨hc,hs,HuberHalfLine.solved H (by norm_num : (0:ℝ)<1/20)
    hc ?_ (bound s hl)⟩,hl⟩
  intro j
  obtain ⟨Q,hm,he⟩ := hs j
  rw [penalty_eq] at he
  exact ⟨_,Q,conditions (cap_pos j),hm,he⟩

end
end Asymptotics.HuberCore
end
