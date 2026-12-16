module

public import Asymptotics.Families.EdgeFreeBoth
public import Asymptotics.Families.BroadFreeFamilies

set_option linter.style.header false

/-! # The joint likelihood at both half families with shape free

The true shape determines the crossing loss and the two-dimensional
information matrix. On a fixed window the two components of the score
are log scale and shape, in that order. The positive-width path and the
hard path use the same independent Gaussian vector.

## Deviations

These are local experiments in oriented units at each finite positive
shape. At a fitting bound one must choose feasible trial coordinates.
Global consistency, the gap at vanishing positive widths and selection
of shape bounds are separate questions.
-/

public section

open MeasureTheory Set Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {T U : Type*} [MetricSpace T] [MetricSpace U] [CompactSpace T] [CompactSpace U]
  {D A : T → ℝ} {v R : ℝ}

theorem power_log_cont : ContinuousOn (fun u ↦ log (powerScale u)) (Ioi 0) :=
  fun _ hu ↦ (power_log_smooth hu).continuousAt.continuousWithinAt

theorem student_log_cont : ContinuousOn (fun u ↦ log (studentScale u)) (Ioi 0) :=
  fun _ hu ↦ (student_log_smooth hu).continuousAt.continuousWithinAt

theorem power_free_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v)))
    (hR : 0 < R) (η : C(T, JointParam)) (κ : C(U, JointParam))
    (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ powerScale v * R) :
    let μ := halfLaw (power (powerScale v) v) (powerScale v)
    let f := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    FreeLimit (power_family hv) s power_log_cont power_smooth.cont
      (scoreCovariance μ f) R η κ hD hA ha :=
  (power_family hv).free_both s power_log_cont power_smooth.cont
    (continuous_rpow_const hv.le).measurable (power_joint_expansion hv s)
    (power_joint_moments hv) hR η κ hD hA ha hcap

theorem student_free_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v)))
    (hR : 0 < R) (η : C(T, JointParam)) (κ : C(U, JointParam))
    (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ studentScale v * R) :
    let μ := halfLaw (student (studentScale v) v) (studentScale v)
    let f := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    FreeLimit (student_family hv) s student_log_cont student_smooth.cont
      (scoreCovariance μ f) R η κ hD hA ha :=
  (student_family hv).free_both s student_log_cont student_smooth.cont
    (by unfold stuPhi; fun_prop) (student_joint_expansion hv s)
    (student_joint_moments hv) hR η κ hD hA ha hcap

end Asymptotics.ThinEdge
