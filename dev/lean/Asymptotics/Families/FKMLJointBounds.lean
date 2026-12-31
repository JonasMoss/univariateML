module

import Mathlib.Analysis.Calculus.Deriv.Prod
public import Asymptotics.Families.FKMLJointJacobian
public import Asymptotics.Families.FKMLJointSensitivity
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform bounds for the FKML score Jacobian

The probability and shape directions have different natural scales.

## Deviations
The probability direction is weighted by the product of its distances
from the endpoints of the unit interval.
-/

public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLJoint
variable {a b p : ℝ}

private theorem reflected (hp : p ∈ Ioo (0 : ℝ) 1) : 1-p ∈ Ioo (0 : ℝ) 1 :=
  ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩

private theorem reflectL (p : ℝ) : L (1-p) = L p := by
  unfold L
  rw [sub_sub_cancel]
  ring

theorem direct_bound (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1)
    {v : Pair} (hv : ‖v‖ ≤ 1) : ‖D a b p (v,0)‖ ≤ 2000 * L p ^ 2 := by
  have h (c d : ℝ) : HasDerivAt (fun x : ℝ ↦ c+x*d) d 0 := by
    simpa using (((hasDerivAt_id' (0 : ℝ)).mul_const d).const_add c)
  rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hv
  have h1 := h a v.1
  have h2 := h b v.2
  have hl := component_shape_bound (by simpa using ha) (by simpa using hb) hp
    h1.differentiableAt h2.differentiableAt
      (by rw [h1.deriv]; exact hv.1) (by rw [h2.deriv]; exact hv.2)
  have hr := component_shape_bound (by simpa using hb) (by simpa using ha) (reflected hp)
    h2.differentiableAt h1.differentiableAt
      (by rw [h2.deriv]; exact hv.2) (by rw [h1.deriv]; exact hv.1)
  rw [(direct_deriv ha hb hp v).unique (HasDerivAt.prodMk hl.1.hasDerivAt hr.1.hasDerivAt),
    Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs]
  have hc : 1000 * L p ^ 2 ≤ 2000 * L p ^ 2 := by gcongr; norm_num
  refine ⟨hl.2.trans hc,hr.2.trans ?_⟩
  conv at hc => lhs; rw [← reflectL p]
  exact hc

theorem quantile_bound (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ‖D a b p (0,1)‖ * p * (1-p) ≤ 1000 * L p := by
  have hl := (component_quantile_diff ha hb hp).hasDerivAt
  have hr := (component_quantile_diff hb ha (reflected hp)).hasDerivAt.comp p
    ((hasDerivAt_id' p).const_sub 1)
  rw [(prob_score_deriv ha hb hp).unique (HasDerivAt.prodMk hl hr),Prod.norm_def,
    Real.norm_eq_abs,Real.norm_eq_abs,abs_mul,abs_neg,abs_one,mul_one,
    max_mul_of_nonneg _ _ hp.1.le,max_mul_of_nonneg _ _ (sub_nonneg.mpr hp.2.le)]
  refine max_le (component_quantile_bound ha hb hp) ?_
  rw [mul_right_comm,← reflectL p]
  simpa only [sub_sub_cancel,L] using component_quantile_bound hb ha (reflected hp)

end Asymptotics.FKMLJoint
