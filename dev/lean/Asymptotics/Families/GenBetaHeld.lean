module

public import Asymptotics.Families.ThresholdHeldCommon
public import Asymptotics.Families.BetaHeldTransferCommon
public import UnivariateML.Family.Endpoint2GeneralizedBeta

import Mathlib.Analysis.SpecialFunctions.Pow.Real
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
open Asymptotics.ThresholdHeld Asymptotics.ExpFamily.Held

namespace Asymptotics.GenBeta

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

/-- A bijective extension of the power map off the positive support.
The nonpositive half-line is immaterial to the beta law. -/
@[expose] noncomputable def power (b c : ℝ) (hb : 0 < b) (hc : 0 < c) : ℝ ≃ᵐ ℝ where
  toFun x := if 0 < x then b*x^(c⁻¹) else x
  invFun x := if 0 < x then (x/b)^c else x
  left_inv x := by
    dsimp only
    by_cases hx : 0 < x
    · rw [if_pos hx, if_pos (by positivity : 0 < b*x^(c⁻¹))]
      rw [mul_div_cancel_left₀ _ hb.ne', ← Real.rpow_mul hx.le,
        inv_mul_cancel₀ hc.ne', Real.rpow_one]
    · simp [hx]
  right_inv x := by
    dsimp only
    by_cases hx : 0 < x
    · rw [if_pos hx, if_pos (by positivity : 0 < (x/b)^c)]
      rw [← Real.rpow_mul (div_nonneg hx.le hb.le), mul_inv_cancel₀ hc.ne',
        Real.rpow_one]
      field_simp
    · simp [hx]
  measurable_toFun := Measurable.ite measurableSet_Ioi (by fun_prop) measurable_id
  measurable_invFun := Measurable.ite measurableSet_Ioi (by fun_prop) measurable_id

@[expose] noncomputable def law (b c : ℝ) (hb : 0 < b) (hc : 0 < c) (p : V) :=
  (betaMeasure (p 0) (p 1)).map (power b c hb hc)

@[expose] noncomputable def jacobian (b c x : ℝ) :=
  Real.log c - Real.log x + Real.log ((x/b)^c)

@[expose] noncomputable def logDensity (b c : ℝ) (hb : 0 < b) (hc : 0 < c) (x : ℝ) (p : V) :=
  Beta.logDensity ((power b c hb hc).symm x) p + jacobian b c x

theorem logDensity_eq (b c x : ℝ) (hb : 0 < b) (hc : 0 < c) (hx : 0 < x) (p : V) :
    logDensity b c hb hc x p =
      UnivariateML.Endpoint2GeneralizedBeta.logLik (fun _ : Fin 1 ↦ x) b (p 0) (p 1) c := by
  unfold logDensity
  have he : (power b c hb hc).symm x = (x/b)^c := by
    change (if 0 < x then (x/b)^c else x) = _
    rw [if_pos hx]
  rw [he]
  simp [Beta.logDensity, Beta.pairLogDensity, jacobian,
    UnivariateML.Endpoint2GeneralizedBeta.logLik, UnivariateML.Endpoint2GeneralizedBeta.unitData]
  ring

/-- Both beta shapes free, support bound and power held. -/
theorem mle_limit (b c : ℝ) (hb : 0 < b) (hc : 0 < c) {p : V}
    (ha : 0 < p 0) (hq : 0 < p 1)
    (s : IIDSample P (law b c hb hc p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity b c hb hc) (Beta.parameter p ha hq).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (Beta.information p) :=
  transfer (power b c hb hc) (jacobian b c)
    (fun s m hm ↦ (Beta.mle_limit ha hq s m hm).2) s m hm

theorem mle_limit_first (b c : ℝ) (hb : 0 < b) (hc : 0 < c) (h : ℝ) {q : U}
    (hh : 0 < h) (hq : 0 < q 0)
    (s : IIDSample P (((firstSlice ExpFamily.Beta.model h).law q).map (power b c hb hc)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x u ↦ logDensity b c hb hc x (WithLp.toLp 2 ![u 0,h]))
      (firstSlice ExpFamily.Beta.model h).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Beta.information (WithLp.toLp 2 ![q 0,h])).submatrix
        (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0)) := by
  rw [← Beta.HeldTransfer.first_information h hh hq]
  exact transfer (power b c hb hc) (jacobian b c)
    (fun s m hm ↦ beta_first_mle_limit h hh hq s m hm) s m hm

theorem mle_limit_second (b c : ℝ) (hb : 0 < b) (hc : 0 < c) (h : ℝ) {q : U}
    (hh : 0 < h) (hq : 0 < q 0)
    (s : IIDSample P (((secondSlice ExpFamily.Beta.model h).law q).map (power b c hb hc)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x u ↦ logDensity b c hb hc x (WithLp.toLp 2 ![h,u 0]))
      (secondSlice ExpFamily.Beta.model h).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((Beta.information (WithLp.toLp 2 ![h,q 0])).submatrix
        (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  rw [← Beta.HeldTransfer.second_information h hh hq]
  exact transfer (power b c hb hc) (jacobian b c)
    (fun s m hm ↦ beta_second_mle_limit h hh hq s m hm) s m hm

end Asymptotics.GenBeta

end
