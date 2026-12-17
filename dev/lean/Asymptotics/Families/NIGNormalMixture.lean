module

public import Asymptotics.Families.NIGNormalConvolution
public import Asymptotics.Families.NIGNormalDecisionLaw
import all Asymptotics.Families.FaceHessianCommon
import Mathlib.Tactic

set_option linter.style.header false

/-! # Gaussian-face likelihood ratio mixtures for NIG

The one-sided efficient score contributes a half atom at zero and a
half chi-square with one degree of freedom. With all parameters free,
the independent cubic score contributes one more degree of freedom
in both branches.

## Deviations

The statistic compares the optimized NIG likelihood with a refitted
Gaussian obeying the same constraints, on twice the log scale.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision
open FaceHessianCommon (chiBarLaw)

noncomputable def lrLaw : Mask → Measure ℝ
  | .free => (1 / 2 : ℝ≥0∞) • chiSquareLaw 1 + (1 / 2 : ℝ≥0∞) • chiSquareLaw 2
  | _ => chiBarLaw

private theorem inward_square (m : Mask) :
    HasLaw (fun z ↦ (max (inward m z) 0)^2 / info m) chiBarLaw law := by
  have hp := info_pos m
  have h := Face.gaussian_standardized_coordinate information_posDef.posSemidef
    (v := direction m) (by rw [← bil_eq,direction_info]; exact hp)
  rw [← bil_eq,direction_info] at h
  have hg : HasLaw (fun x : ℝ ↦ (max 0 x)^2) chiBarLaw (gaussianReal 0 1) :=
    ⟨by fun_prop,Face.gaussian_positive_square⟩
  refine (hg.comp h).congr (ae_of_all _ fun z ↦ ?_)
  have he := max_div_div_right (sqrt_nonneg (info m)) 0 (inward m z)
  rw [zero_div,max_comm 0 (inward m z)] at he
  change _ = (max 0 (inward m z / √(info m)))^2
  rw [he,div_pow,sq_sqrt hp.le]

private theorem cubic_square :
    HasLaw (fun z : V ↦ 2 * z 2 ^ 2 / 3) (chiSquareLaw 1) law := by
  let e : V := EuclideanSpace.single 2 1
  have hb : bil e e = 3 / 2 := by norm_num [bil,e]
  have h := Face.gaussian_standardized_coordinate information_posDef.posSemidef
    (v := e) (by rw [← bil_eq,hb]; norm_num)
  rw [← bil_eq,hb] at h
  have hg : HasLaw (fun x : ℝ ↦ x^2) (chiSquareLaw 1) (gaussianReal 0 1) :=
    ⟨by fun_prop,chiSquareLaw_one.symm⟩
  refine (hg.comp h).congr (ae_of_all _ fun z ↦ ?_)
  simp only [Function.comp_apply,e,EuclideanSpace.inner_single_left,starRingEnd_apply,
    star_trivial,one_mul,div_pow,sq_sqrt (by norm_num : (0 : ℝ) ≤ 3 / 2)]
  ring

private theorem free_law :
    HasLaw (fun z ↦ (result .free z).2.1) (chiSquareLaw 1 ∗ chiBarLaw) law := by
  let f := fun z : V ↦ 2 * z 2 ^ 2 / 3
  let g := fun z ↦ (max (inward .free z) 0)^2 / info .free
  have hi : IndepFun f g law :=
    independent.comp (φ := fun x : ℝ ↦ 2 * x^2 / 3)
      (ψ := fun x : ℝ ↦ (max x 0)^2 / info .free) (by fun_prop) (by fun_prop)
  have hf : HasLaw f (chiSquareLaw 1) law := cubic_square
  have hg : HasLaw g chiBarLaw law := inward_square .free
  have h : HasLaw (f + g) (chiSquareLaw 1 ∗ chiBarLaw) law := by
    refine ⟨hf.aemeasurable.add hg.aemeasurable,?_⟩
    rw [hi.map_add_eq_map_conv_map₀ hf.aemeasurable hg.aemeasurable,hf.map_eq,hg.map_eq]
  refine h.congr (ae_of_all _ fun z ↦ ?_)
  simp only [result,gain,Pi.add_apply,f,g,add_comm]

theorem lr_law (m : Mask) : HasLaw (fun z ↦ (result m z).2.1) (lrLaw m) law := by
  cases m with
  | free => simpa only [lrLaw,chiBar_conv_one] using free_law
  | location k => simp only [lrLaw,result,gain,add_zero]; exact inward_square _
  | both k => simp only [lrLaw,result,gain,add_zero]; exact inward_square _

instance (m : Mask) : IsProbabilityMeasure (lrLaw m) := by
  rw [← (lr_law m).map_eq]
  exact (Measure.isProbabilityMeasure_map_iff (lr_law m).aemeasurable).mpr inferInstance

end Asymptotics.NIGNormalFit
