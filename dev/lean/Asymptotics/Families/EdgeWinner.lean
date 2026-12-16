module

public import Asymptotics.Families.EdgeClock
public import Asymptotics.Families.EdgePowerMass
public import Asymptotics.Families.EdgeStudentMass

set_option linter.style.header false

/-! # Almost sure attainment and uniqueness of the half-face Poisson maximum

The normalized power and Student losses satisfy the same integrated
bound. On the rate-one exponential spacing space the path hypotheses
and confinement follow from the model. This proves existence and
uniqueness for each fixed positive shape.

## Deviations

This is the limiting optimization, with the best hard trial represented
by none. It gives no convergence statement for sample likelihoods or
the distinct first-order objective of the held-moment Laplace exception.
-/

public section
open Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

variable {L d : ℝ → ℝ}

/-- Any arrival law with unit asymptotic rate and the window hypotheses. -/
theorem ae_winner {Ω : Type*} [MeasurableSpace Ω] {p : Measure Ω} {Y : Ω → ℕ → ℝ}
    (h : IdentifyingLoss L d) (hm : MonotoneOn L (Ici 0)) (h0 : L 0 = 0)
    (ht : Tendsto L atTop atTop) (hmass : (∫ x in Ioi (0 : ℝ), Real.exp (-L x)) = 1)
    (hy : Arrivals p Y) (hr : ∀ᵐ ω ∂p, UnitRate (Y ω)) :
    ∀ᵐ ω ∂p, ∃! i, i ∈ winners L (Y ω) := by
  filter_upwards [ae_resolved h ht h0 hy, hr] with ω hw hrate
  obtain ⟨i, hi⟩ := hw.2 (confinement h.continuous hm h0 ht hmass hrate)
  exact ⟨i, hi, fun _ hj ↦ hw.1 hj hi⟩

theorem poisson_winner (h : IdentifyingLoss L d) (hm : MonotoneOn L (Ici 0)) (h0 : L 0 = 0)
    (ht : Tendsto L atTop atTop) (hmass : (∫ x in Ioi (0 : ℝ), Real.exp (-L x)) = 1) :
    ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners L (clock w) :=
  ae_winner h hm h0 ht hmass clock_arrivals clock_rate

theorem power_winner {ν : ℝ} (hv : 0 < ν) :
    ∀ᵐ w ∂spacingLaw, ∃! i,
      i ∈ winners (fun x ↦ (x / powerScale ν) ^ ν) (clock w) :=
  poisson_winner (power_loss hv (powerScale_pos hv)) (power_mono hv (powerScale_pos hv))
    (power_zero hv (powerScale_pos hv)) (power_top hv (powerScale_pos hv)) (power_mass hv)

theorem student_winner {ν : ℝ} (hv : 0 < ν) :
    ∀ᵐ w ∂spacingLaw, ∃! i,
      i ∈ winners (fun x ↦ (ν + 1) / 2 * Real.log (1 + (x / studentScale ν)^2 / ν))
        (clock w) :=
  poisson_winner (student_loss hv (studentScale_pos hv)) (student_mono hv (studentScale_pos hv))
    (student_zero hv (studentScale_pos hv)) (student_top hv (studentScale_pos hv)) (student_mass hv)

end Asymptotics.ThinEdge
