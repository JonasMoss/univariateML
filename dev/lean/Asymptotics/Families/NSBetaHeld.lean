module

public import Asymptotics.Families.ThresholdHeldCommon
public import Asymptotics.Families.BetaHeldTransferCommon
public import UnivariateML.Family.Transfers3

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory
open Asymptotics.ThresholdHeld

namespace Asymptotics.NSBeta

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

@[expose] noncomputable def affine (a b : ℝ) (hab : a < b) : ℝ ≃ᵐ ℝ where
  toFun x := a+(b-a)*x
  invFun x := (x-a)/(b-a)
  left_inv x := by field_simp [ne_of_gt (sub_pos.mpr hab)]; ring
  right_inv x := by field_simp [ne_of_gt (sub_pos.mpr hab)]; ring
  measurable_toFun := measurable_const.add (measurable_id.const_mul _)
  measurable_invFun := (measurable_id.sub_const _).div_const _

@[expose] noncomputable def law (a b : ℝ) (hab : a < b) (p : V) :=
  (betaMeasure (p 0) (p 1)).map (affine a b hab)

@[expose] noncomputable def logDensity (a b x : ℝ) (p : V) :=
  Beta.logDensity ((x-a)/(b-a)) p - Real.log (b-a)

/-- Equality to the existence library's physical likelihood (one observation). -/
theorem logDensity_eq (a b x : ℝ) (hab : a < b) (p : V) :
    logDensity a b x p =
      UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ x) a b (p 0,p 1) := by
  have h : (b-x)/(b-a) = 1-(x-a)/(b-a) := by
    field_simp [ne_of_gt (sub_pos.mpr hab)]
    ring
  simp [logDensity, Beta.logDensity, Beta.pairLogDensity,
    UnivariateML.NonstandardBeta.logLik, h]

noncomputable abbrev information := Beta.information

theorem mle_limit (a b : ℝ) (hab : a < b) {p : V} (ha : 0 < p 0) (hb : 0 < p 1)
    (s : IIDSample P (law a b hab p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity a b) (Beta.parameter p ha hb).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  apply transfer (affine a b hab) (c := fun _ ↦ -Real.log (b-a))
    (fun s m hm ↦ (Beta.mle_limit ha hb s m hm).2) s m
  have he : (fun x z ↦ Beta.logDensity ((affine a b hab).symm x) z + -Real.log (b-a)) =
      logDensity a b := by
    funext x z
    rfl
  rw [he]
  exact hm

open Asymptotics.ExpFamily.Held

/-- The shape1-free slice, the other shape and both endpoints fixed. -/
theorem mle_limit_first (a b : ℝ) (hab : a < b) (c : ℝ) {q : U} (hc : 0 < c)
    (hq : 0 < q 0)
    (s : IIDSample P (((firstSlice ExpFamily.Beta.model c).law q).map (affine a b hab)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x u ↦ logDensity a b x (WithLp.toLp 2 ![u 0,c]))
      (firstSlice ExpFamily.Beta.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((information (WithLp.toLp 2 ![q 0,c])).submatrix
        (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0)) := by
  rw [← Beta.HeldTransfer.first_information c hc hq]
  apply transfer (affine a b hab) (c := fun _ ↦ -Real.log (b-a))
    (fun s m hm ↦ beta_first_mle_limit c hc hq s m hm) s m
  have he : (fun x (u : U) ↦ Beta.logDensity ((affine a b hab).symm x)
      (WithLp.toLp 2 ![u 0,c]) + -Real.log (b-a)) =
      (fun x u ↦ logDensity a b x (WithLp.toLp 2 ![u 0,c])) := by
    funext x z
    rfl
  rw [he]
  exact hm

/-- The shape2-free slice, the other shape and both endpoints fixed. -/
theorem mle_limit_second (a b : ℝ) (hab : a < b) (c : ℝ) {q : U} (hc : 0 < c)
    (hq : 0 < q 0)
    (s : IIDSample P (((secondSlice ExpFamily.Beta.model c).law q).map (affine a b hab)))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x u ↦ logDensity a b x (WithLp.toLp 2 ![c,u 0]))
      (secondSlice ExpFamily.Beta.model c).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q
      ((information (WithLp.toLp 2 ![c,q 0])).submatrix
        (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  rw [← Beta.HeldTransfer.second_information c hc hq]
  apply transfer (affine a b hab) (c := fun _ ↦ -Real.log (b-a))
    (fun s m hm ↦ beta_second_mle_limit c hc hq s m hm) s m
  have he : (fun x (u : U) ↦ Beta.logDensity ((affine a b hab).symm x)
      (WithLp.toLp 2 ![c,u 0]) + -Real.log (b-a)) =
      (fun x u ↦ logDensity a b x (WithLp.toLp 2 ![c,u 0])) := by
    funext x z
    rfl
  rw [he]
  exact hm

end Asymptotics.NSBeta

end
