module

public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.ExpFamily.Families.Gamma

set_option linter.style.header false

/-! # Invgamma maximum likelihood in shape and scale coordinates -/

public section

open Set MeasureTheory ProbabilityTheory
open scoped Matrix

namespace Asymptotics.ExpFamily.Invgamma

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Y" => ℝ

noncomputable def observationEquiv : ℝ ≃ᵐ Y :=
  { toFun := Inv.inv
    invFun := Inv.inv
    left_inv := inv_inv
    right_inv := inv_inv
    measurable_toFun := measurable_inv
    measurable_invFun := measurable_inv }

@[expose] def domain : Set V := {r | 0 < r 0 ∧ 0 < r 1}

noncomputable def law (r : V) : Measure Y :=
  (gammaMeasure (r 0) (r 1)).map observationEquiv

@[expose] noncomputable def logDensity (y : Y) (r : V) : ℝ :=
  Asymptotics.Gamma.logDensity (y⁻¹) r + (-2 * Real.log y)

@[expose] noncomputable def information (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![deriv UnivariateML.Gamma.digamma (r 0), -(r 1)⁻¹;
     -(r 1)⁻¹, r 0 / (r 1)^2]

/-- The observation map leaves the gamma covariance information unchanged. -/
theorem information_eq {r : V} (hr : r ∈ domain) :
    Gamma.model.information r = information r := Gamma.information_eq hr

/-- Both shape and scale are free. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ domain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
  have hK (y : Y) (p : V) (_ : p ∈ domain) :
      Asymptotics.Gamma.logDensity (observationEquiv.symm y) p =
        logDensity y p - (-2 * Real.log y) := by
    have he : observationEquiv.symm y = y⁻¹ := by
      rfl
    rw [he, logDensity, add_sub_cancel_right]
  have hmaxG := (sample.maximizesInProbability_mapObservations_iff observationEquiv.symm
    (K := Asymptotics.Gamma.logDensity) (c := fun x ↦ -2 * Real.log x)
    (fun y p hp ↦ by
      simpa [show observationEquiv.symm y = y⁻¹ from rfl, Real.log_inv, sub_eq_add_neg,
        mul_neg, neg_mul, neg_neg] using hK y p hp) m).mpr hmax
  have hν : (law r).map observationEquiv.symm = gammaMeasure (r 0) (r 1) := by
    rw [law, Measure.map_map observationEquiv.symm.measurable observationEquiv.measurable]
    simp
  have hlimit {ν : Measure ℝ} (h : ν = gammaMeasure (r 0) (r 1)) (s : IIDSample P ν)
      (hm : MaximizesInProbability s Asymptotics.Gamma.logDensity domain m) :
      Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) := by
    subst ν
    exact Gamma.mle_limit hr s m hm
  exact hlimit hν _ hmaxG

end Asymptotics.ExpFamily.Invgamma

end
