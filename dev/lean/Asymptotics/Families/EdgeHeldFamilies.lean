module

public import Asymptotics.Families.EdgeLikelihood
public import Asymptotics.Families.EdgeSelection
public import Asymptotics.Families.BroadFamilies

set_option linter.style.header false

/-! # Held-shape likelihood limits and exact width exclusion

Both conclusions use the same unit-scale observations and the same
local coordinates. The Gaussian component has the log-scale information
calculated under each half law. The comparison to hard contact has no
lower bound on the positive width.

## Deviations

The field limit is on compact positive-width trial sets. The hard
comparison assumes a free join and scale, with no moment constraints
preventing the comparison. Neither result supplies global localization.
-/

@[expose] public section

open MeasureTheory Filter ProbabilityTheory Real
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {v : ℝ}

theorem power_selection (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    HardSelection s (power (powerScale v) v) (powPhi v) (powerScale v) :=
  (power_family hv).selection s (power_loss hv (powerScale_pos hv)).pos (powPhi_strict hv)
    (fun _ hρ ↦ power_join_envelope hv hρ)

theorem student_selection (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    HardSelection s (student (studentScale v) v) (stuPhi v) (studentScale v) :=
  (student_family hv).selection s (student_loss hv (studentScale_pos hv)).pos (stuPhi_strict hv)
    (fun _ hρ ↦ student_join_envelope hv hρ)

variable {T : Type*} [MetricSpace T] [CompactSpace T] {D A : T → ℝ} {R : ℝ}
local notation "E" => EuclideanSpace ℝ (Fin 1)

def HeldLimit {L : ℝ → ℝ → ℝ} {c : ℝ} {φ : ℝ → ℝ} (h : Family L c v)
    (s : IIDSample P (halfLaw (L v) c)) (hφ : Continuous φ) (I : ℝ)
    (hR : 0 < R) (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) : Prop :=
  let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
  let _ := compound_probability (c := c) hR
    (crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)).measurable
  TendstoInDistribution (heldPath s h hφ η hD hA ha) atTop
    (field (scalarInfo I) η hD hA) (fun _ ↦ P)
    ((compound c R g).prod (multivariateGaussian 0 (scalarInfo I)))

theorem power_held_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v)))
    (hR : 0 < R) (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ powerScale v * R) :
    HeldLimit (φ := powPhi v) (power_family hv) s (continuous_rpow_const hv.le)
      v hR η hD hA ha :=
  (power_family hv).held_limit s _ (power_broad hv s) (power_moments hv) hR η hD hA ha hcap

theorem student_held_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v)))
    (hR : 0 < R) (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ studentScale v * R) :
    HeldLimit (φ := stuPhi v) (student_family hv) s
      (by unfold stuPhi; fun_prop (disch := intros; positivity))
      (2 * v / (v + 3)) hR η hD hA ha :=
  (student_family hv).held_limit s _ (student_broad hv s) (student_moments hv) hR η hD hA ha hcap

end Asymptotics.ThinEdge
