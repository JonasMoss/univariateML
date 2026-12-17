module

public import Asymptotics.Inference.Wilks
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.FaceHessianCommon
public import Mathlib.MeasureTheory.Measure.WithDensity
import Mathlib.Tactic

set_option linter.style.header false

/-! # Adding a one-sided Gaussian gain to a Wilks statistic

Splitting the first coordinate off a standard Gaussian vector gives
the chi-square convolution directly. A one-sided independent gain
therefore mixes two adjacent degrees of freedom with equal weights.

## Deviations

These are identities of laws. Independence of the two gains in the
NIG limit experiment is established separately.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.NIGNormalFit

theorem chiSquare_conv_succ (d : ℕ) :
    chiSquareLaw d ∗ chiSquareLaw 1 = chiSquareLaw (d + 1) := by
  let G := gaussianReal 0 1
  let μ := Measure.pi (fun _ : Fin d ↦ G)
  let ν := Measure.pi (fun _ : Fin (d+1) ↦ G)
  let e := MeasurableEquiv.piFinSuccAbove (fun _ : Fin (d+1) ↦ ℝ) 0
  have he : ν.map e = G.prod μ := (measurePreserving_piFinSuccAbove
    (fun _ : Fin (d+1) ↦ G) 0).map_eq
  rw [Measure.conv_comm,chiSquareLaw_one,chiSquareLaw,chiSquareLaw,
    ← map_pi_eq_stdGaussian,← map_pi_eq_stdGaussian,
    Measure.map_map (by fun_prop) (by fun_prop),Measure.map_map (by fun_prop) (by fun_prop)]
  rw [Measure.conv,Measure.map_prod_map _ _ (by fun_prop) (by fun_prop),
    ← he,Measure.map_map (by fun_prop) e.measurable,Measure.map_map (by fun_prop) (by fun_prop)]
  apply congrArg (fun f : (Fin (d+1) → ℝ) → ℝ ↦ ν.map f)
  funext x
  simp [Function.comp_def,PiLp.norm_sq_eq_of_L2,Fin.sum_univ_succ,e,
    MeasurableEquiv.piFinSuccAbove,Real.norm_eq_abs,sq_abs,Fin.tail]

theorem chiSquare_conv_one : chiSquareLaw 1 ∗ chiSquareLaw 1 = chiSquareLaw 2 :=
  chiSquare_conv_succ 1

theorem chiBar_conv_succ (d : ℕ) :
    chiSquareLaw d ∗ FaceHessianCommon.chiBarLaw =
      (1/2 : ℝ≥0∞) • chiSquareLaw d + (1/2 : ℝ≥0∞) • chiSquareLaw (d + 1) := by
  rw [FaceHessianCommon.chiBarLaw,← chiSquareLaw_one,Measure.conv_add,
    Measure.conv_smul_right,Measure.conv_smul_right,Measure.conv_dirac_zero,chiSquare_conv_succ]

theorem chiBar_conv_one :
    chiSquareLaw 1 ∗ FaceHessianCommon.chiBarLaw =
      (1/2 : ℝ≥0∞) • chiSquareLaw 1 + (1/2 : ℝ≥0∞) • chiSquareLaw 2 :=
  chiBar_conv_succ 1

end Asymptotics.NIGNormalFit
