module

public import Asymptotics.Families.LeftGammaJointRace
public import Asymptotics.Families.SgedSoft
public import Asymptotics.Families.SgedHard

set_option linter.style.header false

/-! # Both decisions have positive probability in the generalized beta race

The limiting width has exactly the scalar SGED decision law. In that
experiment a large second spacing favors a positive width and dense
arrivals favor a sharp edge. The independent bulk score does not change
these probabilities.

## Deviations

This concerns the limiting race. It supplies strict inequalities and
does not evaluate the contact probability numerically.
-/

public section
open MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GenBetaSoft
open LeftGammaJointRace (jointLaw)
open Twopiece4GedPathLaw (Z law headTail headTail_law headTail_measurable)
open Twopiece4GedGlobalPoisson (globalShape globalTuple globalTuple_aemeasurable)

theorem decision_law :
    HasLaw (fun z : Z × ℝ ↦ globalShape z.1) (stdExpSpace.map SgedScalar.choose) jointLaw := by
  have hf : jointLaw.map Prod.fst = law := by simp [jointLaw]
  have hm : AEMeasurable globalShape law := globalTuple_aemeasurable.fst
  have hh : AEMeasurable globalShape (jointLaw.map Prod.fst) := by rwa [hf]
  refine ⟨hh.comp_measurable measurable_fst, ?_⟩
  change jointLaw.map (globalShape ∘ Prod.fst) = _
  rw [← AEMeasurable.map_map_of_aemeasurable hh measurable_fst.aemeasurable, hf]
  let g := fun z ↦ (globalTuple_aemeasurable.mk globalTuple z).1
  have hg : Measurable g := globalTuple_aemeasurable.measurable_mk.fst
  have he : globalShape =ᵐ[law] g :=
    globalTuple_aemeasurable.ae_eq_mk.mono fun _ h ↦ congrArg Prod.fst h
  rw [Measure.map_congr he, ← headTail_law, Measure.map_map hg headTail_measurable]
  rfl

theorem finite_positive : 0 < jointLaw {z : Z × ℝ | globalShape z.1 ≠ 0} := by
  have h := congrArg (fun μ : Measure ℝ ↦ μ {x | x ≠ 0}) decision_law.map_eq
  have hs : MeasurableSet {x : ℝ | x ≠ 0} := (measurableSet_singleton 0).compl
  simp only [Measure.map_apply_of_aemeasurable decision_law.aemeasurable hs,
    Measure.map_apply SgedScalar.choose_measurable hs] at h
  exact h.symm ▸ SgedScalar.soft_positive

theorem hard_positive : 0 < jointLaw {z : Z × ℝ | globalShape z.1 = 0} := by
  have h := SgedScalar.hard_positive
  rw [← decision_law.map_eq, Measure.map_apply_of_aemeasurable decision_law.aemeasurable
    (measurableSet_singleton _)] at h
  exact h

end Asymptotics.GenBetaSoft
end
