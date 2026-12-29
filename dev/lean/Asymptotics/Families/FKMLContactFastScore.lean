module

public import Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-endpoint score in log probability coordinates at FKML contact

Issue #142. The closed formula remains valid at an observation tied
with the endpoint, where the reflected probability equals one.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

variable {p b x : ℝ}

def J (b x : ℝ) :=
  -1/(b*(1+b)) - x/(1+exp ((1-b)*x)) +
    ((1-exp ((1-b)*x))/(b+1) - x)*(1-b)/(b*(1+exp ((1-b)*x))^2)

theorem component_eq (b : ℝ) (hp : p ∈ Ioc (0:ℝ) 1) :
    FKMLJoint.component b 1 p = J b (log p) := by
  have h := hp.1
  have he : exp ((1-b)*log p) = p / p^b := by
    rw [mul_comm,← rpow_def_of_pos h,rpow_sub h,rpow_one]
  unfold FKMLJoint.component FKMLJoint.numerator FKMLFractionalDensity.score J
  rw [he,sub_self,rpow_zero,rpow_one,rpow_sub h,rpow_one,rpow_sub h,rpow_two]
  have hb : 0 < p^b := by positivity
  simp only [zero_mul,sub_zero,add_comm 1 b]
  field_simp
  ring

end Asymptotics.FKMLContact.Fast
