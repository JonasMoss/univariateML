module

public import Asymptotics.Families.EdgeDensity
public import Asymptotics.Families.EdgeMoving

set_option linter.style.header false

/-! # Loss families in the units of the true edge

The scale c is held at its true value in the residual, even as the
trial shape changes. Only the reference shape needs unit exponential
mass. Continuity on the negative half-line is used for a convenient
extension of the sampling density.

## Deviations

The two instances are the unreflected half laws in unit broad scale.
The fitted shape may be more restricted than the positive half-line.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

structure Family (L : ℝ → ℝ → ℝ) (c v : ℝ) : Prop where
  peak : 0 < c
  shape : 0 < v
  cont : Continuous (L v)
  joint : ContinuousOn (Function.uncurry L) (Ioi 0 ×ˢ Ici 0)
  mono : ∀ u, 0 < u → MonotoneOn (L u) (Ici 0)
  zero : ∀ u, 0 < u → L u 0 = 0
  growth : Tendsto (L v) atTop atTop
  mass : (∫ x in Ioi (0 : ℝ), Real.exp (-L v x)) = 1

variable {L : ℝ → ℝ → ℝ} {c v : ℝ}

theorem power_family (hv : 0 < v) :
    Family (power (powerScale v)) (powerScale v) v := by
  have hc := powerScale_pos hv
  exact ⟨hc, hv, power_cont hc hv, power_joint hc, fun _ hu ↦ power_mono hu hc,
    fun _ hu ↦ power_zero hu hc, power_top hv hc, power_mass hv⟩

theorem student_family (hv : 0 < v) :
    Family (student (studentScale v)) (studentScale v) v := by
  have hc := studentScale_pos hv
  exact ⟨hc, hv, student_cont hc hv, student_joint hc, fun _ hu ↦ student_mono hu hc,
    fun _ hu ↦ student_zero hu hc, student_top hv hc, student_mass hv⟩

theorem Family.probability (h : Family L c v) : IsProbabilityMeasure (halfLaw (L v) c) :=
  half_probability h.peak h.cont h.mass

theorem Family.density_cont (h : Family L c v) : Continuous (halfDensity (L v) c) :=
  continuous_const.mul (Real.continuous_exp.comp
    (h.cont.comp (continuous_const.mul continuous_id)).neg)

theorem Family.density_pos (h : Family L c v) (x : ℝ) : 0 ≤ halfDensity (L v) c x :=
  (mul_pos h.peak (Real.exp_pos _)).le

theorem Family.density_zero (h : Family L c v) : halfDensity (L v) c 0 = c := by
  simp [halfDensity, h.zero _ h.shape]

theorem Family.density_le (h : Family L c v) (x : ℝ) (hx : 0 < x) :
    halfDensity (L v) c x ≤ c := by
  have hn := (h.zero _ h.shape).ge.trans
    (h.mono _ h.shape le_rfl (mul_pos h.peak hx).le (mul_pos h.peak hx).le)
  exact mul_le_of_le_one_right h.peak.le (Real.exp_le_one_iff.mpr (neg_nonpos.mpr hn))

end Asymptotics.ThinEdge
