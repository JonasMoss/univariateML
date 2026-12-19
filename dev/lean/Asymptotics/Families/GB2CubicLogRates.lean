module

public import Asymptotics.Families.GB2CubicJointLaw
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # The mixed-rate law in log rate coordinates

Taking logs of both rate ratios leaves the joint first-order
limit unchanged. A divided difference acts on the regular vector
and keeps the width and gain in the same report.

## Deviations

The logarithm is totalized as in Mathlib. Both ratios are positive
on every globally maximizing chart trial.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
noncomputable section

private theorem logSlope_meas : Measurable (dslope log 1) := by
  classical
  have he : dslope log 1 = fun x ↦ if x = 1 then 1 else (x - 1)⁻¹ * log x := by
    ext x
    by_cases h : x = 1
    · simp [h,dslope_same,Real.deriv_log]
    · simp [h,dslope_of_ne log h,slope_def_module]
  rw [he]
  exact Measurable.ite (measurableSet_eq_fun measurable_id measurable_const)
    measurable_const (by fun_prop)

private abbrev LogInput := (Triple × ℝ × ℝ) × ℝ

private def logMap (x : LogInput) :=
  let a := x.1.1
  (a 0,a 1 * dslope log 1 (1 + x.2 * a 1),a 2 * dslope log 1 (1 + x.2 * a 2),x.1.2)

private theorem logMap_meas : Measurable logMap := by
  have hm := logSlope_meas
  unfold logMap
  fun_prop

private theorem logMap_cont (x : Triple × ℝ × ℝ) : ContinuousAt logMap (x,0) := by
  have hs : ContinuousAt (dslope log 1) 1 :=
    continuousAt_dslope_same.mpr (Real.differentiableAt_log one_ne_zero)
  have hc (i : Fin 3) :
      ContinuousAt (fun y : LogInput ↦ dslope log 1 (1 + y.2 * y.1.1 i)) (x,0) := by
    have h : ContinuousAt (dslope log 1) (1 + 0 * x.1 i) := by rw [zero_mul,add_zero]; exact hs
    exact ContinuousAt.comp (f := fun y : LogInput ↦ 1 + y.2 * y.1.1 i) h (by fun_prop)
  exact ContinuousAt.prodMk (by fun_prop) (ContinuousAt.prodMk
    (ContinuousAt.mul (by fun_prop) (hc 1)) (ContinuousAt.prodMk
    (ContinuousAt.mul (by fun_prop) (hc 2)) (by fun_prop)))

private theorem logMap_scalar (r x : ℝ) :
    r * (x - 1) * dslope log 1 (1 + r⁻¹ * (r * (x - 1))) = r * log x := by
  by_cases hr : r = 0
  · simp [hr]
  have h : (x - 1) * dslope log 1 x = log x := by simpa using sub_smul_dslope log 1 x
  rw [inv_mul_cancel_left₀ hr,show 1 + (x - 1) = x by ring,mul_assoc,h]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

def logFitted (s : IIDSample P (law A B)) (z : ℕ → Ω → Triple × ℝ) (n : ℕ) (ω : Ω) :=
  let q := (z n ω).1
  (sqrt (n : ℝ) * q 0,sqrt (n : ℝ) * log (q 1),sqrt (n : ℝ) * log (q 2),(fitted s z n ω).2)

def logLimit (A B : ℝ) (y : Field × Triple) :=
  let a := fittedLimit A B y
  (a.1 0,a.1 1,a.1 2,a.2)

theorem log_law {s : IIDSample P (law A B)} {z : ℕ → Ω → Triple × ℝ}
    (h : TendstoInDistribution (fitted s z) atTop (fittedLimit A B)
      (fun _ ↦ P) (H.prod (normal A B))) :
    TendstoInDistribution (logFitted s z) atTop (logLimit A B) (fun _ ↦ P)
      (H.prod (normal A B)) := by
  have ht : TendstoInMeasure P (fun n : ℕ ↦ fun _ ↦ (sqrt (n : ℝ))⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop))
  have hj := h.prodMk_of_tendstoInMeasure_const _ _ _ ht (fun _ ↦ aemeasurable_const)
  apply (hj.comp_of_ae_continuousAt_eval logMap_meas (ae_of_all _ fun y ↦
    logMap_cont (fittedLimit A B y))).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ by
      simp [Function.comp,logMap,logFitted,fitted,shift,center,logMap_scalar]
  · exact ae_of_all _ fun y ↦ by
      simp [Function.comp,logMap,logLimit,dslope_same,Real.deriv_log]

end
end Asymptotics.GB2Cubic
end
