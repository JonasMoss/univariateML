module

public import Asymptotics.Held.Affine
public import Asymptotics.Reparam.Delta

import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics.Held

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 1 ↦ ℝ)

/-- The one-coordinate Euclidean representation of a scalar. -/
@[expose] def scalar (x : ℝ) : U := WithLp.toLp 2 (fun _ ↦ x)

@[expose] noncomputable def line (v : V) : U →L[ℝ] V := (pr 0).smulRight v

theorem line_apply (v : V) (x : U) : line v x = x 0 • v := rfl

theorem scalar_coord (x : U) : scalar (x 0) = x := by
  ext i
  fin_cases i
  rfl

theorem measurable_scalar : Measurable scalar :=
  (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ measurable_id)

theorem line_injective {v : V} (hv : v ≠ 0) : Function.Injective (line v) := by
  intro x y h
  have hz : (x 0 - y 0) • v = 0 := by rw [sub_smul, ← line_apply, ← line_apply, h, sub_self]
  have he := (smul_eq_zero.mp hz).resolve_right hv
  rw [← scalar_coord x, ← scalar_coord y, sub_eq_zero.mp he]

/-- Coordinate inclusion, with the other coordinate held. -/
@[expose] noncomputable def coordinate (i : Fin 2) : U →L[ℝ] V :=
  line (EuclideanSpace.single i 1)

theorem coordinate_isometry (i : Fin 2) : Isometry (coordinate i) := by
  apply AddMonoidHomClass.isometry_of_norm
  intro x
  rw [coordinate, line_apply, norm_smul, PiLp.norm_single,
    norm_one, mul_one]
  apply (sq_eq_sq₀ (norm_nonneg _) (norm_nonneg _)).mp
  rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_one, Real.norm_eq_abs, sq_abs]

theorem line_information (v : V) (J : Matrix (Fin 2) (Fin 2) ℝ) :
    information (line v) J 0 0 = v.ofLp ⬝ᵥ (J *ᵥ v.ofLp) := by
  have h := information_quadratic (line v) J (scalar 1)
  rw [real_inner_comm (scalar 1) (op (information (line v) J) (scalar 1)),
    real_inner_comm ((line v) (scalar 1)) (op J ((line v) (scalar 1))),
    inner_toEuclideanCLM, inner_toEuclideanCLM] at h
  simpa [line_apply, scalar, Matrix.mulVec, dotProduct, Fin.sum_univ_one] using h

/-- Expected second derivative along a curve with velocity v and acceleration a.
The chain rule contributes a score term, which vanishes after integration. -/
theorem mean_curve_second {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} {s : X → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}
    {H : X → EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)}
    (hs : ScoreMoments ν s J) (hi : Integrable H ν) (hm : (∫ x, H x ∂ν) = -op J)
    (v a : EuclideanSpace ℝ (Fin d)) {h : X → ℝ}
    (chain : ∀ x, h x = ⟪v,H x v⟫ + ⟪s x,a⟫) :
    (∫ x, h x ∂ν) = -(v.ofLp ⬝ᵥ (J *ᵥ v.ofLp)) := by
  let ev := (innerSL ℝ v).comp (ContinuousLinearMap.apply ℝ (EuclideanSpace ℝ (Fin d)) v)
  rw [show h = fun x ↦ ev (H x) + ⟪s x,a⟫ from funext chain,
    integral_add (ev.integrable_comp hi) ((hs.square_integrable a).integrable (by norm_num)),
    hs.centered, add_zero, ev.integral_comp_comm hi, hm, map_neg]
  exact congrArg Neg.neg (inner_toEuclideanCLM J v v)

theorem coordinate_information (i : Fin 2) (J : Matrix (Fin 2) (Fin 2) ℝ) :
    information (coordinate i) J = J.submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i) := by
  ext a b
  fin_cases a
  fin_cases b
  change information (line (EuclideanSpace.single i 1)) J 0 0 = J i i
  rw [line_information, PiLp.ofLp_single, Matrix.mulVec_single_one, single_dotProduct,
    one_mul, Matrix.col_apply]



end Asymptotics.Held
end
