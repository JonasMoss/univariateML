module
public import Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

public section
open Set MeasureTheory
open scoped ENNReal
namespace Asymptotics.TukeyFractionalMarkSplit
open Asymptotics.TukeyLambdaRegular

/-- Exact sign/nearest-distance splitting at every measurable set, not
only asymptotically on rare cells. The central observation has zero mass. -/
theorem folded_mark_split {l : ℝ} (hl : 0<l) (h1 : l<1) {T : Set ℝ}
    (hT : MeasurableSet T) :
    let μ := law (subuniformParam l)
    μ (nearestEdge ⁻¹' T ∩ Iio 1) = (1/2:ℝ≥0∞)*μ (nearestEdge ⁻¹' T) ∧
    μ (nearestEdge ⁻¹' T ∩ Ioi 1) = (1/2:ℝ≥0∞)*μ (nearestEdge ⁻¹' T) := by
  dsimp only
  let μ := law (subuniformParam l)
  let A := nearestEdge ⁻¹' T ∩ Iio (1:ℝ)
  let B := nearestEdge ⁻¹' T ∩ Ioi (1:ℝ)
  have hA : MeasurableSet A := (nearestEdge_measurable hT).inter measurableSet_Iio
  have hB : MeasurableSet B := (nearestEdge_measurable hT).inter measurableSet_Ioi
  have hEq : (fun x : ℝ ↦ 2-x) ⁻¹' A = B := by
    ext x
    simp only [A,B,mem_preimage,mem_inter_iff,nearestEdge_reflect,mem_Iio,mem_Ioi]
    constructor <;> intro h <;> exact ⟨h.1,by linarith [h.2]⟩
  have hR := subuniform_reflect_law hl h1
  have hAB : μ B=μ A := by
    rw [←hEq,←Measure.map_apply (by fun_prop : Measurable (fun x : ℝ ↦ 2-x)) hA]
    exact congrArg (fun m : Measure ℝ ↦ m A) hR
  have hnull : μ {1}=0 := by
    unfold μ law
    rw [withDensity_apply _ (measurableSet_singleton _)]
    simp
  have hPar : nearestEdge ⁻¹' T \ {1}=A∪B := by
    ext x
    simp only [A,B,mem_sdiff,mem_singleton_iff,mem_union,mem_inter_iff,mem_Iio,mem_Ioi]
    constructor
    · intro h
      rcases lt_or_gt_of_ne h.2 with hlt | hgt
      · exact Or.inl ⟨h.1,hlt⟩
      · exact Or.inr ⟨h.1,hgt⟩
    · rintro (h|h)
      · exact ⟨h.1,h.2.ne⟩
      · exact ⟨h.1,h.2.ne'⟩
  have hdis : Disjoint A B := by
    apply disjoint_left.mpr
    intro x hx hy
    exact hx.2.not_ge hy.2.le
  have htot : μ (nearestEdge ⁻¹' T)=2*μ A := by
    rw [←measure_sdiff_null hnull,hPar,measure_union hdis hB,hAB,←two_mul]
  change μ A= _ ∧ μ B=_
  rw [htot,hAB,←mul_assoc]
  rw [one_div,ENNReal.inv_mul_cancel (by norm_num) (by norm_num),one_mul]
  exact ⟨rfl,rfl⟩

#print axioms folded_mark_split

end Asymptotics.TukeyFractionalMarkSplit
end
