module

public import Asymptotics.Families.GEVLocationSmooth
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Endpoint.GEVScore
import all Asymptotics.Threshold.Exponential

set_option linter.style.header false

/-!
# Efficient exponent score at the GEV lower bound

The directional curvatures for the two holds determine the mixed
information entry. Eliminating the distance scale gives the Schur
complement and the intercept in the fitted scale expansion.

## Deviations

All scores keep the endpoint fixed and use the true exponent one.
The effect of moving the endpoint is handled separately.
-/

@[expose] public section

open Real MeasureTheory ProbabilityTheory Matrix

namespace Asymptotics.Endpoint.GEV.UnitFull

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a : ℝ}

noncomputable def cross (a : ℝ) :=
  ∫ d, (d/a) * log (d/a) ∂distanceLaw a 1

noncomputable def info (a : ℝ) := UnitLocation.info a - (cross a)^2

noncomputable def step (s : IIDSample P (distanceLaw a 1)) (n : ℕ) (w : Ω) :=
  normalizedScore s (unitStep a) n w 1

noncomputable def base (s : IIDSample P (distanceLaw a 1)) (n : ℕ) (w : Ω) :=
  normalizedScore s (unitStep a) n w 0 - a * cross a * step s n w

theorem information_scale (ha : 0 < a) : information a 1 0 0 = 1 / a^2 := by
  obtain ⟨hm,hE,hV⟩ := Threshold.exponential_moments (inv_pos.mpr ha)
  rw [variance_eq_integral hm.aemeasurable] at hV
  simp only [id_eq, hE, inv_inv, inv_pow] at hV
  unfold information
  rw [unit_distance ha]
  have he (d : ℝ) : nuisanceScore a 1 d 0 * nuisanceScore a 1 d 0 =
      (d - a)^2 / a^4 := by
    simp [nuisanceScore]
    field_simp
  simp only [he, integral_div]
  rw [hV]
  field_simp

theorem information_shape (a : ℝ) : information a 1 1 1 = UnitLocation.info a := by
  simp [UnitLocation.info, heldChordInformation, heldChordTangent, mulVec, dotProduct,
    Fin.sum_univ_two]

theorem information_symm (a : ℝ) : information a 1 1 0 = information a 1 0 1 := by
  simp [information, mul_comm]

theorem cross_eq (ha : 0 < a) :
    cross a = (1 + UnitLocation.info a - UnitScale.info a) / 2 := by
  let := distanceLaw_probability (α := 1) ha
  have h1 := UnitLocation.curvature_integral ha
  have h2 := UnitScale.curvature_integral ha
  have hl := Integrable.of_integral_ne_zero (h1.trans_ne (UnitLocation.info_pos ha).ne')
  have hs := Integrable.of_integral_ne_zero (h2.trans_ne (UnitScale.info_pos ha).ne')
  have h (d : ℝ) : d/a * log (d/a) =
      (1 + UnitLocation.curvature a d 1 - UnitScale.curvature a d 1) / 2 := by
    simp [UnitLocation.curvature, UnitScale.curvature]
    ring
  unfold cross
  simp only [h]
  have hi : Integrable (fun d ↦ 1 + UnitLocation.curvature a d 1) (distanceLaw a 1) :=
    (integrable_const (1 : ℝ)).add hl
  rw [integral_div, integral_sub hi hs,
    integral_add (integrable_const _) hl, integral_const, h1, h2]
  simp [UnitLocation.info, UnitScale.info]

theorem information_cross (ha : 0 < a) : information a 1 0 1 = -cross a / a := by
  have h : UnitScale.info a =
      a^2 * information a 1 0 0 + 2*a*information a 1 0 1 + information a 1 1 1 := by
    simp [UnitScale.info, heldChordInformation, heldChordTangent, mulVec, dotProduct,
      Fin.sum_univ_two, information_symm]
    ring
  rw [information_scale ha, information_shape] at h
  rw [cross_eq ha, h]
  field_simp
  ring

theorem info_pos (ha : 0 < a) : 0 < info a := by
  have h := heldChordInformation_pos_one_le ha le_rfl (a * cross a)
  simp [heldChordInformation, heldChordTangent, mulVec, dotProduct, Fin.sum_univ_two,
    information_scale ha, information_shape, information_symm, information_cross ha] at h
  unfold info
  field_simp at h
  linarith

private theorem row_eq (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (n : ℕ) (w : Ω) (i : Fin 2) :
    information a 1 i 0 * normalizedScore s (unitStep a) n w 0 +
      information a 1 i 1 * step s n w = normalizedScore s (nuisanceScore a 1) n w i := by
  let A := toEuclideanCLM (𝕜 := ℝ) (information a 1)
  have h : A (normalizedScore s (unitStep a) n w) = normalizedScore s (nuisanceScore a 1) n w := by
    have hu := (nuisance_score_moments_one_le ha le_rfl).posDef.isUnit
    have he : normalizedScore s (unitStep a) n w =
        toEuclideanCLM (𝕜 := ℝ) (information a 1)⁻¹
          (normalizedScore s (nuisanceScore a 1) n w) := by
      simp only [normalizedScore, unitStep, map_smul, map_sum]
    unfold A
    rw [he, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hu), map_one]
    rfl
  rw [← h]
  unfold A
  rw [show (toEuclideanCLM (𝕜 := ℝ) (information a 1) (normalizedScore s (unitStep a) n w)) i =
    _ from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [step, mulVec, dotProduct, Fin.sum_univ_two]

theorem base_eq (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (n : ℕ) (w : Ω) :
    base s n w = a^2 * normalizedScore s (nuisanceScore a 1) n w 0 := by
  rw [← row_eq ha, information_scale ha, information_cross ha]
  unfold base
  field_simp
  ring

theorem step_eq (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (n : ℕ) (w : Ω) :
    info a * step s n w = normalizedScore s (nuisanceScore a 1) n w 1 +
      cross a * (base s n w / a) := by
  rw [← row_eq ha, information_shape, information_symm, information_cross ha]
  unfold base info
  field_simp
  ring

end Asymptotics.Endpoint.GEV.UnitFull

end
