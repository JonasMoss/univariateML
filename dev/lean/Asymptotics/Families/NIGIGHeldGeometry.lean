module

public import Asymptotics.Families.NIGIGComparison
public import Asymptotics.Families.NIGNoiseDecision
import Mathlib.Tactic

/-!
# The held-location chart at positive-rate IG truth

Deleting location embeds the remaining coordinates isometrically.
The likelihood quadratic restricts to the principal information block,
with the noise coordinate now at index two.

## Deviations

The chart uses centered, positively oriented distances from the
fixed location.
-/

set_option linter.style.header false

@[expose] public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments

abbrev E := EuclideanSpace ℝ (Fin 3)

noncomputable def lift : E →L[ℝ] V := Held.includeCoordinates heldIndex

noncomputable def lower (v : V) : E := WithLp.toLp 2 ![v 0, v 1, v 3]

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def Z (s : IIDSample P (law h t)) := normalizedScore s (heldScore h t)

noncomputable def signal (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  NIGNoiseDecision.inward (heldInformation h t) 2 (Z s n ω)

noncomputable def project (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :=
  NIGNoiseDecision.fit (heldInformation h t) 2 (Z s n ω)

theorem lift_apply (u : E) : lift u = WithLp.toLp 2 ![u 0, u 1, 0, u 2] := by
  ext i
  fin_cases i
  · exact Held.includeCoordinates_free heldIndex u 0
  · exact Held.includeCoordinates_free heldIndex u 1
  · apply Held.includeCoordinates_held heldIndex u
    rintro ⟨j,hj⟩
    fin_cases j <;> simp [heldIndex] at hj
  · exact Held.includeCoordinates_free heldIndex u 2

theorem lift_lower {v : V} (hv : v 2 = 0) : lift (lower v) = v := by
  rw [lift_apply]
  ext i
  fin_cases i <;> first | rfl | exact hv.symm

theorem lower_lift (u : E) : lower (lift u) = u := by
  rw [lift_apply]
  ext i
  fin_cases i <;> rfl

theorem lift_norm (u : E) : ‖lift u‖ = ‖u‖ :=
  (Held.inclusionIsometry heldIndex).norm_map u

theorem lift_noise (u : E) : lift u 3 = u 2 := Held.includeCoordinates_free heldIndex u 2

theorem lift_zero (u : E) : lift u 2 = 0 := by rw [lift_apply]; rfl

theorem lower_eq_adjoint (v : V) : lower v = lift.adjoint v := by
  ext i
  rw [lift,Held.includeCoordinates_adjoint_apply]
  fin_cases i <;> rfl

theorem lower_continuous : Continuous lower := by
  rw [funext lower_eq_adjoint]
  exact lift.adjoint.continuous

theorem Z_eq (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :
    Z s n ω = lift.adjoint (normalizedScore s (score h t) n ω) := by
  unfold Z normalizedScore
  rw [map_smul, map_sum]
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [← lower_eq_adjoint]
  rfl

theorem loss_lift (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (u : E) :
    NIGIGExpansion.loss s n ω (lift u) =
      Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (heldInformation h t)) (Z s n ω) u := by
  have he : heldInformation h t = Held.information lift (information h t) :=
    (Held.includeCoordinates_information heldIndex _).symm
  rw [NIGIGExpansion.loss, Face.criterion, Face.criterion, he, Held.information_quadratic,
    Z_eq, ContinuousLinearMap.adjoint_inner_left]

end Asymptotics.NIGIGHeld
