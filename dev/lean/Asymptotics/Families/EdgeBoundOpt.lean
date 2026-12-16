module

public import Asymptotics.Families.EdgeInteriorWindow
public import Asymptotics.Local.OneBound

set_option linter.style.header false

/-! # Optimization with the shape at its lower bound

The constrained quadratic optimizer is the information projection of
the inverse-information score onto the halfspace of nonnegative shape
increments. A one-sided comparison distinguishes strict contact from
the exceptional zero-gradient case.

## Deviations

The comparison uses the limiting quadratic on the tangent halfspace.
Transferring it to the finite sample needs control of feasible increments.
-/

@[expose] public section

open RealInnerProductSpace Set
namespace Asymptotics.ThinEdge

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "M" => Matrix (Fin 2) (Fin 2) ℝ

noncomputable def shapeAxis : JointParam := EuclideanSpace.single 1 1

@[simp] theorem shapeAxis_apply_one : shapeAxis 1 = 1 := by simp [shapeAxis]

noncomputable def boundOpt (J : M) (z : JointParam) :=
  Face.project shapeAxis (op J⁻¹ shapeAxis) (freeOpt J z)

noncomputable def jointQuad (J : M) (z r : JointParam) :=
  ⟪z, r⟫ - ⟪op J r, r⟫ / 2

theorem continuous_boundOpt (J : M) : Continuous (boundOpt J) :=
  (Face.continuous_project _ _).comp (op J⁻¹).continuous

@[simp] theorem shapeAxis_inner (z : JointParam) : ⟪shapeAxis, z⟫ = z 1 := by
  simp [shapeAxis, PiLp.inner_apply]

@[simp] theorem shapeAxis_ne_zero : shapeAxis ≠ 0 := by
  intro he
  have h := shapeAxis_apply_one
  rw [he] at h
  exact zero_ne_one h

variable {J : M} {z r : JointParam}

theorem boundOpt_depth (hJ : J.PosDef) (z : JointParam) :
    boundOpt J z 1 = max 0 (freeOpt J z 1) := by
  have h := Face.project_depth (inverse_information_pos hJ shapeAxis_ne_zero) (freeOpt J z)
  simpa only [boundOpt, shapeAxis_inner] using h

theorem boundOpt_feasible (hJ : J.PosDef) (z : JointParam) : 0 ≤ boundOpt J z 1 := by
  rw [boundOpt_depth hJ]
  exact le_max_left _ _

theorem boundOpt_zero (hJ : J.PosDef) (z : JointParam) :
    boundOpt J z 1 = 0 ↔ freeOpt J z 1 ≤ 0 := by
  rw [boundOpt_depth hJ, max_eq_left_iff]

private noncomputable def correction (J : M) (z : JointParam) :=
  max 0 (-freeOpt J z 1) / ⟪shapeAxis, op J⁻¹ shapeAxis⟫

private theorem boundOpt_gap (hJ : J.PosDef) (z r : JointParam) :
    jointQuad J z (boundOpt J z) - jointQuad J z r =
    ⟪op J (r - boundOpt J z), r - boundOpt J z⟫ / 2 +
    correction J z * (r - boundOpt J z) 1 := by
  have hinv (x : JointParam) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
    rfl
  have hscore : op J (boundOpt J z) - z = correction J z • shapeAxis := by
    rw [boundOpt, Face.project, shapeAxis_inner, map_add, map_smul, freeOpt, hinv, hinv,
      add_comm, add_sub_cancel_right]
    rfl
  have hg := Face.criterion_sub (Face.matrixInformation hJ) z r (boundOpt J z)
  rw [hscore, real_inner_smul_left, shapeAxis_inner] at hg
  unfold Face.criterion at hg
  unfold jointQuad
  linarith only [hg]

theorem boundOpt_gain (hJ : J.PosDef) (z : JointParam) :
    jointQuad J z (boundOpt J z) = ⟪op J (boundOpt J z), boundOpt J z⟫ / 2 := by
  have hc : correction J z * boundOpt J z 1 = 0 := by
    rcases le_total (freeOpt J z 1) 0 with he | he
    · rw [(boundOpt_zero hJ z).mpr he, mul_zero]
    simp [correction, max_eq_left (neg_nonpos.mpr he)]
  have hh := boundOpt_gap hJ z 0
  rw [zero_sub, map_neg, inner_neg_left, inner_neg_right, neg_neg, PiLp.neg_apply,
    mul_neg, hc, neg_zero, add_zero] at hh
  simpa only [show jointQuad J z 0 = 0 by simp [jointQuad], sub_zero] using hh

theorem boundOpt_components (hJ : J.PosDef) (hr : 0 ≤ r 1) {a b : ℝ} (hab : a ≤ b)
    (hrev : b + jointQuad J z (boundOpt J z) ≤ a + jointQuad J z r) :
    b ≤ a ∧ r = boundOpt J z := by
  have hc : 0 ≤ correction J z * (r - boundOpt J z) 1 := by
    rcases le_total (freeOpt J z 1) 0 with he | he
    · have hn := div_nonneg (le_max_left 0 (-freeOpt J z 1))
        (inverse_information_pos hJ shapeAxis_ne_zero).le
      refine mul_nonneg hn ?_
      rw [PiLp.sub_apply, (boundOpt_zero hJ z).mpr he, sub_zero]
      exact hr
    simp [correction, max_eq_left (neg_nonpos.mpr he)]
  have he : r = boundOpt J z := by
    by_contra hn
    have hp := (mul_pos (Face.matrixInformation hJ).positive
      (sq_pos_of_pos (norm_pos_iff.mpr (sub_ne_zero.mpr hn)))).trans_le
        ((Face.matrixInformation hJ).lower _)
    linarith only [boundOpt_gap hJ z r, hrev, hab, hc, hp]
  rw [he] at hrev
  exact ⟨le_of_add_le_add_right hrev, he⟩

/-- A loss bounded by a multiple of the squared step along the inward
shape axis rules out a strictly negative unconstrained shape. -/
theorem boundOpt_interior (hJ : J.PosDef) {C : ℝ}
    (h : ∀ u ∈ Icc (0 : ℝ) 1, jointQuad J z (boundOpt J z) - C * u ^ 2 ≤
      jointQuad J z (boundOpt J z + u • shapeAxis)) :
    0 ≤ freeOpt J z 1 := by
  by_contra! hn
  have hc : 0 < correction J z :=
    div_pos ((neg_pos.mpr hn).trans_le (le_max_right ..))
      (inverse_information_pos hJ shapeAxis_ne_zero)
  let q := C - ⟪op J shapeAxis, shapeAxis⟫ / 2
  let t := min 1 (correction J z / (|q| + 1))
  have ht : 0 < t := lt_min one_pos (div_pos hc (by positivity))
  have hle : t * (|q| + 1) ≤ correction J z :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hlt : t * q < correction J z := by
    linarith only [hle, ht, mul_le_mul_of_nonneg_left (le_abs_self q) ht.le]
  have hg := boundOpt_gap hJ z (boundOpt J z + t • shapeAxis)
  rw [add_sub_cancel_left, map_smul, real_inner_smul_left, real_inner_smul_right,
    PiLp.smul_apply, shapeAxis_apply_one, smul_eq_mul, mul_one] at hg
  have hstrict := mul_lt_mul_of_pos_left hlt ht
  unfold q at hstrict
  linarith only [hstrict, hg, h t ⟨ht.le, min_le_left _ _⟩]

end Asymptotics.ThinEdge
