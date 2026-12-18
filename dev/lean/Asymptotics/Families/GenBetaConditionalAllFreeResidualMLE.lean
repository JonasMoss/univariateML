module

public import Asymptotics.Families.GenBetaConditionalAllFreeResidual
public import Asymptotics.Families.GenBetaConditionalHeldLowerMLE

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.GenBetaConditionalAllFreeResidualMLE
open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance
open GenBetaConditionalHeldLower (meanLL meanH)
open GenBetaConditionalHeldLowerMLE (physical_fit_of)
open GenBetaConditionalAllFreeResidual (bad residual_good)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

def domain (p : V) (e : Fin k ↪ Fin 3) (n : ℕ) : Set F :=
  {v | scaledNuisance p e n v∈positiveDomain ∧ scaledNuisance p e n v 2≤1}

theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0) := by
  obtain ⟨r,hr,hrS,δ,hδ,hgood⟩ := residual_good hp ha s
    (half_pos (Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).positive)
  exact physical_fit_of hp ha e s {q | q∈positiveDomain ∧ q 2≤1} hr hrS (fun _ h ↦ (hrS h).1) hδ
    (fun n ↦ bad p r δ ((Face.matrixInformation (GenBetaPowerLocal.scoreMoments hp).posDef).curvature/2) n)
    (fun n d hd ↦ ⟨fun u hu hr' ↦ le_of_not_gt fun h ↦ hd (Or.inl ⟨_,hu.1,hu.2,hr',h⟩),
      fun q hq ↦ le_of_not_gt fun h ↦ hd (Or.inr ⟨q,hq,h⟩)⟩) hgood

end Asymptotics.GenBetaConditionalAllFreeResidualMLE
