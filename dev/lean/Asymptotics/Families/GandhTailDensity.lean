module

public import Asymptotics.Families.GandhTailModel
import Mathlib.MeasureTheory.Function.JacobianOneDim

/-!
# Density and likelihood ratios for a Tukey tail fit

The Gaussian change of variables applies on the image of the quantile.
An extension by zero gives the integral identity on the entire line.

## Deviations

The candidate may put mass outside the support of the truth.
The expected likelihood ratio is only bounded above by one.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

def density (g : ℝ) (p : Param) (x : ℝ) := (sqrt (2*π))⁻¹ * pdf g x p

theorem change (g : ℝ) (hp : p ∈ D) (u : ℝ → ℝ) (hu : Measurable u) :
    (∫ x, u x ∂μ g p) = ∫ x, density g p x * u x := by
  have he := integral_image_eq_integral_abs_deriv_smul MeasurableSet.univ
    (fun z _ ↦ (derivQ g p z).hasDerivWithinAt) (mono hp g).injective.injOn
    (fun x ↦ density g p x * u x)
  rw [image_univ,setIntegral_univ,setIntegral_eq_integral_of_forall_compl_eq_zero
    (by intro x hx; simp [density,pdf,hx])] at he
  change (∫ x, u x ∂(gaussianReal 0 1).map (Q g p)) = _
  rw [he,integral_map (Q_cont p g).measurable.aemeasurable hu.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num)]
  apply integral_congr_ae
  refine ae_of_all _ fun z ↦ ?_
  have hj := (Gandh.regular g).positive hp.1 hp.2 z
  simp only [density,abs_of_pos hj,pdf_eq hp,score,exp_sub,exp_log hj,
    smul_eq_mul,gaussianPDFReal_def,NNReal.coe_one,mul_one,sub_zero]
  field_simp

theorem normal (g : ℝ) (hp : p ∈ D) : (∫ x, density g p x) = 1 := by
  have := prob hp g
  simpa using (change g hp (fun _ ↦ 1) measurable_const).symm

theorem integrable_density (g : ℝ) (hp : p ∈ D) : Integrable (density g p) := by
  by_contra hn
  exact zero_ne_one ((integral_undef hn).symm.trans (normal g hp))

theorem density_nn (g : ℝ) (p : Param) (x : ℝ) : 0 ≤ density g p x :=
  mul_nonneg (by positivity) (nn _ _ _)

theorem integrable_of_weighted (hp : p ∈ D) {u : ℝ → ℝ} (hu : Measurable u)
    (hn : ∀ x, 0 ≤ u x) (hi : Integrable (fun x ↦ density g p x * u x)) :
    Integrable u (μ g p) := by
  let _ := prob hp g
  have hpos : 0 < ∫ x, u x + 1 ∂μ g p := by
    rw [change g hp _ (hu.add_const _)]
    simp only [mul_add,mul_one]
    rw [integral_add hi (integrable_density g hp),normal g hp]
    exact add_pos_of_nonneg_of_pos
      (integral_nonneg (fun x ↦ mul_nonneg (density_nn _ _ _) (hn x))) zero_lt_one
  have hri : Integrable (fun x ↦ u x + 1) (μ g p) := by
    by_contra hne
    exact hpos.ne' (integral_undef hne)
  exact (hri.sub (integrable_const (1:ℝ))).congr (ae_of_all _ fun x ↦ add_sub_cancel_right _ _)

def ratio (g : ℝ) (p : Param) (x : ℝ) (q : Param) :=
  if 0 < pdf g x p then pdf g x q / pdf g x p else 1

theorem measurable_ratio (g : ℝ) (hp : p ∈ D) (hq : q ∈ D) :
    Measurable (fun x ↦ ratio g p x q) :=
  Measurable.ite (measurableSet_lt measurable_const (cont_x hp g).measurable)
    ((cont_x hq g).measurable.div (cont_x hp g).measurable) measurable_const

theorem ratio_nn (g : ℝ) (p : Param) (x : ℝ) (q : Param) : 0 ≤ ratio g p x q := by
  unfold ratio
  split
  · exact div_nonneg (nn _ _ _) (nn _ _ _)
  · exact zero_le_one

theorem mass (g : ℝ) (hp : p ∈ D) (hq : q ∈ D) :
    Integrable (fun x ↦ ratio g p x q) (μ g p) ∧
      (∫ x, ratio g p x q ∂μ g p) ≤ 1 := by
  let r := fun x ↦ ratio g p x q
  have hr := measurable_ratio g hp hq
  have hh (x : ℝ) : density g p x * r x ≤ density g q x := by
    by_cases h : 0 < pdf g x p
    · unfold density r ratio
      rw [ite_eq_left h,mul_assoc,mul_div_cancel₀ _ h.ne']
    · have he : pdf g x p = 0 := le_antisymm (le_of_not_gt h) (nn _ _ _)
      rw [density,he,mul_zero,zero_mul]
      exact density_nn _ _ _
  have hi : Integrable (fun x ↦ density g p x * r x) := by
    have hc : Continuous (density g p) := continuous_const.mul (cont_x hp g)
    refine (integrable_density g hq).mono' (hc.measurable.mul hr).aestronglyMeasurable ?_
    refine ae_of_all _ fun x ↦ ?_
    rw [Real.norm_of_nonneg (mul_nonneg (density_nn g p x) (ratio_nn _ _ _ _))]
    exact hh x
  refine ⟨integrable_of_weighted hp hr (fun _ ↦ ratio_nn _ _ _ _) hi,?_⟩
  rw [change g hp _ hr]
  exact (integral_mono hi (integrable_density g hq) hh).trans_eq (normal g hq)

end
end Asymptotics.GandhTail
end
