module

public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.ExpFamily.Families.Exp

set_option linter.style.header false

/-! # Invexp maximum likelihood at positive scale -/

public section

open Set MeasureTheory ProbabilityTheory

namespace Asymptotics.ExpFamily.Invexp

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "Y" => ℝ

noncomputable def observationEquiv : ℝ ≃ᵐ Y :=
  { toFun := Inv.inv
    invFun := Inv.inv
    left_inv := inv_inv
    right_inv := inv_inv
    measurable_toFun := measurable_inv
    measurable_invFun := measurable_inv }

@[expose] def domain : Set V := Exp.domain

noncomputable def law (r : V) : Measure Y :=
  (expMeasure (r 0)).map observationEquiv

@[expose] noncomputable def logDensity (y : Y) (r : V) : ℝ :=
  Exp.logDensity (y⁻¹) r + (-2 * Real.log y)

@[expose] noncomputable def information (r : V) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal (fun _ ↦ ((r 0)^2)⁻¹)

/-- Reciprocating the observations preserves information in the scale coordinate. -/
theorem information_eq {r : V} (hr : r ∈ domain) :
    Exp.model.information r = information r := Exp.information_eq hr

/-- Scale is the only free parameter. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
  have hK (y : Y) (p : V) (_ : p ∈ domain) :
      Exp.logDensity (observationEquiv.symm y) p =
        logDensity y p - (-2 * Real.log y) := by
    have he : observationEquiv.symm y = y⁻¹ := by
      rfl
    rw [he, logDensity, add_sub_cancel_right]
  have hmaxG := (sample.maximizesInProbability_mapObservations_iff observationEquiv.symm
    (K := Exp.logDensity) (c := fun x ↦ -2 * Real.log x)
    (fun y p hp ↦ by
      simpa [show observationEquiv.symm y = y⁻¹ from rfl, Real.log_inv, sub_eq_add_neg,
        mul_neg, neg_mul, neg_neg] using hK y p hp) m).mpr hmax
  have hν : (law r).map observationEquiv.symm = expMeasure (r 0) := by
    rw [law, Measure.map_map observationEquiv.symm.measurable observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = expMeasure (r 0)) (s : IIDSample P ν)
      (hm : MaximizesInProbability s Exp.logDensity domain m) :
      Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
    subst ν
    exact Exp.mle_limit hr s m hm
  exact hlimit hν _ hmaxG

end Asymptotics.ExpFamily.Invexp

end
