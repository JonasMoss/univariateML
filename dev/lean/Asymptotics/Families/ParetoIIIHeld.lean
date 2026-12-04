module

public import Asymptotics.Families.ThresholdHeldCommon
public import Asymptotics.Families.LogLogisticHeld
public import UnivariateML.Family.Transfers3

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
open Asymptotics.ThresholdHeld Asymptotics.LogLocScale Asymptotics.Held

namespace Asymptotics.ParetoIII

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

@[expose] noncomputable def law (a : ℝ) (p : V) :=
  (Asymptotics.LogLocScale.LogLogistic.law p).map (shift a)

@[expose] noncomputable def logDensity (a : ℝ) (x : Ioi a) (p : V) :=
  Asymptotics.LogLocScale.LogLogistic.logDensity ((shift a).symm x) p

noncomputable abbrev information := Asymptotics.LogLocScale.LogLogistic.information

theorem logDensity_eq (a : ℝ) (x : Ioi a) {p : V} (hp : p ∈ shapeScaleDomain) :
    logDensity a x p = UnivariateML.LogLogistic.logDensity (p 0) (p 1) ((x : ℝ)-a) := by
  rw [logDensity, Asymptotics.LogLocScale.LogLogistic.logDensity_eq _ hp]
  unfold UnivariateML.LogLogistic.logDensity
  change _ = _
  have ht : 0 < (x : ℝ)-a := sub_pos.mpr x.property
  have hs : 0 < p 1 := hp.2
  change Real.log (p 0) - Real.log ((x : ℝ)-a) +
      p 0 * Real.log (((x : ℝ)-a)/p 1) -
      2 * Real.log (1 + (((x : ℝ)-a)/p 1) ^ p 0) = _
  rw [Real.log_div ht.ne' hs.ne']
  ring

theorem mle_limit (a : ℝ) {p : V} (hp : p ∈ shapeScaleDomain)
    (s : IIDSample P (law a p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity a) shapeScaleDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply transfer (shift a) (c := fun _ ↦ 0) (fun s m hm ↦ Asymptotics.LogLocScale.LogLogistic.mle_limit hp s m hm) s m
  have he : (fun x z ↦ Asymptotics.LogLocScale.LogLogistic.logDensity ((shift a).symm x) z + 0) =
      logDensity a := by
    funext x z
    rw [add_zero, logDensity]
  rw [he]
  exact hm

theorem mle_limit_held (a : ℝ) {p : V} (hp : p ∈ shapeScaleDomain)
    (s : IIDSample P (law a p)) (b : Bool) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ logDensity a x (shapeScaleFreeChart b p z)) shapeScaleFreeDomain m) :
    Consistent P m.estimate (shapeScaleFreeTruth b p) ∧
      Efficient P m.estimate (shapeScaleFreeTruth b p)
        ((information p).submatrix
          (fun _ : Fin 1 ↦ if b then 0 else 1) (fun _ : Fin 1 ↦ if b then 0 else 1)) := by
  apply transfer (shift a) (c := fun _ ↦ 0)
    (fun s m hm ↦ Asymptotics.LogLocScale.LogLogistic.Held.mle_limit hp s b m hm) s m
  have he : (fun x z ↦ Asymptotics.LogLocScale.LogLogistic.logDensity ((shift a).symm x)
        (shapeScaleFreeChart b p z) + 0) =
      (fun x z ↦ logDensity a x (shapeScaleFreeChart b p z)) := by
    funext x z
    rw [add_zero, logDensity]
  rw [he]
  exact hm

end Asymptotics.ParetoIII

end
