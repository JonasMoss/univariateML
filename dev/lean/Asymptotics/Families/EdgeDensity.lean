module

public import Asymptotics.Families.EdgePowerMass
public import Asymptotics.Families.EdgeStudentMass
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Half-line sampling laws for thin edges

The exponential of the negative edge loss has unit mass in the edge
coordinate. Rescaling gives the sample density on the positive half-line.
For the power and Student losses, the matching scale cancels inside the loss.

## Deviations

The support restriction is part of the reference measure. The function
`halfDensity` by itself is only interpreted on the positive half-line.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

noncomputable def halfDensity (L : ℝ → ℝ) (c x : ℝ) := c * exp (-L (c * x))

noncomputable def halfLaw (L : ℝ → ℝ) (c : ℝ) :=
  (volume.restrict (Ioi (0 : ℝ))).withDensity (fun x ↦ ENNReal.ofReal (halfDensity L c x))

theorem half_integral {L : ℝ → ℝ} {c : ℝ} (hc : 0 < c)
    (hmass : (∫ x in Ioi (0 : ℝ), exp (-L x)) = 1) :
    (∫ x in Ioi (0 : ℝ), halfDensity L c x) = 1 := by
  unfold halfDensity
  rw [integral_const_mul, ← smul_eq_mul, integral_comp_mul_left_Ioi' (fun x ↦ exp (-L x)) 0 hc,
    mul_zero, hmass]

theorem half_probability {L : ℝ → ℝ} {c : ℝ} (hc : 0 < c) (_hL : Continuous L)
    (hmass : (∫ x in Ioi (0 : ℝ), exp (-L x)) = 1) :
    IsProbabilityMeasure (halfLaw L c) := by
  have h := half_integral hc hmass
  have hi := Integrable.of_integral_ne_zero (h.trans_ne one_ne_zero)
  constructor
  rw [halfLaw, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦
      (mul_pos hc (exp_pos (-L (c * x)))).le), h, ENNReal.ofReal_one]

noncomputable def power (c u x : ℝ) := (x / c)^u

noncomputable def student (c u x : ℝ) := (u + 1) / 2 * log (1 + (x / c)^2 / u)

theorem power_joint {c : ℝ} (_hc : 0 < c) :
    ContinuousOn (Function.uncurry (power c)) (Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ)) :=
  (continuous_snd.div_const c).continuousOn.rpow continuous_fst.continuousOn
    (fun _ h ↦ Or.inr h.1)

theorem student_joint {c : ℝ} (hc : 0 < c) :
    ContinuousOn (Function.uncurry (student c)) (Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ)) := by
  intro z hz
  have hv : 0 < z.1 := hz.1
  apply ContinuousAt.continuousWithinAt
  unfold Function.uncurry student
  fun_prop (disch := positivity)

theorem power_cont {c v : ℝ} (_hc : 0 < c) (hv : 0 < v) : Continuous (power c v) :=
  (continuous_id.div_const c).rpow_const fun _ ↦ Or.inr hv.le

theorem student_cont {c v : ℝ} (_hc : 0 < c) (hv : 0 < v) : Continuous (student c v) := by
  unfold student
  fun_prop (disch := intros; positivity)

theorem power_density {c : ℝ} (hc : 0 < c) (v x : ℝ) :
    halfDensity (power c v) c x = c * exp (-(x^v)) := by
  rw [halfDensity, power, mul_div_cancel_left₀ _ hc.ne']

theorem student_density {c : ℝ} (hc : 0 < c) (v x : ℝ) :
    halfDensity (student c v) c x = c * exp (-((v + 1) / 2 * log (1 + x^2 / v))) := by
  rw [halfDensity, student, mul_div_cancel_left₀ _ hc.ne']

theorem power_probability {v : ℝ} (hv : 0 < v) :
    IsProbabilityMeasure (halfLaw (power (powerScale v) v) (powerScale v)) :=
  half_probability (powerScale_pos hv) (power_cont (powerScale_pos hv) hv) (power_mass hv)

theorem student_probability {v : ℝ} (hv : 0 < v) :
    IsProbabilityMeasure (halfLaw (student (studentScale v) v) (studentScale v)) :=
  half_probability (studentScale_pos hv) (student_cont (studentScale_pos hv) hv) (student_mass hv)

end Asymptotics.ThinEdge
