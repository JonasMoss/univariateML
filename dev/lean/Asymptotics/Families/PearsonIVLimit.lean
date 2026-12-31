module

public import Asymptotics.Families.PearsonIVDerivatives
public import Asymptotics.Families.GQuantileWeighted
public import Asymptotics.Families.GQuantileAttainment
public import Asymptotics.Families.LocScaleHeldLimit
public import Asymptotics.Families.LocScaleHeldSelection

set_option linter.style.header false

/-!
# Pointwise Gaussian limits for Pearson IV with both shapes held

The score and Hessian use the reported location and positive scale.
The derivative bounds have degree zero for every proper shape. They give
the information identity and a joint or principal-submatrix Gaussian limit.

## Deviations

These results require known shapes, with m greater than one half.
The selection theorem is a mathematical existence result.
-/

@[expose] public section

open MeasureTheory Set
open Asymptotics.GQuantileWald Asymptotics.GQuantileWeighted

namespace Asymptotics.PearsonIV.LocationScale

noncomputable section

variable {m ν : ℝ} {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [IsProbabilityMeasure P] {d : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin d)

theorem weighted (m ν : ℝ) : Weighted (base m ν) (bound m ν) 0 := by
  intro y
  simpa using bounds m ν y

def info (m ν : ℝ) (p : V) := GQuantileDerivatives.information (base m ν) (law m ν p) p

theorem mle_limit (hm : 1 / 2 < m) (hp : p ∈ D) (sample : IIDSample P (law m ν p))
    (est : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample (L (base m ν)) D est) :
    Consistent P est.estimate p ∧ Efficient P est.estimate p (info m ν p) := by
  let _ := probability hm ν hp
  let _ := (full m ν p).isOpenPosMeasure
  exact GQuantileWeighted.efficient hp (calibrated hm ν hp) (smooth m ν)
    (tail hm ν) (weighted m ν) (by push_cast; linarith) (integrable m ν p) sample est hmax

theorem held_mle_limit (hm : 1 / 2 < m) (hp : p ∈ D)
    (sample : IIDSample P (law m ν p)) (e : Fin d ↪ Fin 2) (est : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample
      (fun x z ↦ L (base m ν) x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' D) est) :
    Consistent P est.estimate (Held.freeTruth e p) ∧
      Efficient P est.estimate (Held.freeTruth e p) ((info m ν p).submatrix e e) := by
  let _ := probability hm ν hp
  let _ := (full m ν p).isOpenPosMeasure
  exact coordinate_limit (fun _ hg h ↦ Measure.eq_of_ae_eq h hg continuous_const)
    hp (calibrated hm ν hp) (smooth m ν) (tail hm ν)
    (dominated hp (tail hm ν) (weighted m ν) (by push_cast; linarith) (integrable m ν p))
    sample e est hmax

theorem exists_mle_limit (hm : 1 / 2 < m) (hp : p ∈ D)
    (sample : IIDSample P (law m ν p)) :
    ∃ est : EstimatorSequence Ω V, MaximizesInProbability sample (L (base m ν)) D est ∧
      Consistent P est.estimate p ∧ Efficient P est.estimate p (info m ν p) := by
  obtain ⟨est,hmax,_⟩ := GQuantileAttainment.exists_consistent hp sample
    (tail hm ν) (calibrated hm ν hp)
  exact ⟨est,hmax,mle_limit hm hp sample est hmax⟩

theorem exists_held_mle_limit (hm : 1 / 2 < m) (hp : p ∈ D)
    (sample : IIDSample P (law m ν p)) (e : Fin d ↪ Fin 2) :
    ∃ est : EstimatorSequence Ω F, MaximizesInProbability sample
      (fun x z ↦ L (base m ν) x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' D) est ∧
      Consistent P est.estimate (Held.freeTruth e p) ∧
      Efficient P est.estimate (Held.freeTruth e p) ((info m ν p).submatrix e e) := by
  obtain ⟨est,hmax,_⟩ := coordinate_selection (tail hm ν) (calibrated hm ν hp) hp sample e
  exact ⟨est,hmax,held_mle_limit hm hp sample e est hmax⟩

end
end Asymptotics.PearsonIV.LocationScale
end
