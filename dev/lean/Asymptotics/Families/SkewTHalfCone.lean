module

public import Asymptotics.Families.SkewTHalfMoments
public import Asymptotics.Families.HalfTMinSelect
public import Asymptotics.Families.HalfTMinFiniteProjection
import Mathlib.LinearAlgebra.Matrix.PosDef

set_option linter.style.header false

/-! # The nuisance projection for skew-t half laws

At inverse degrees of freedom zero and one the shape displacement
points into the corresponding half-line. The scale displacement is
free. Eliminating scale leaves a scalar projection, with opposite
sign restrictions at the two endpoints.

## Deviations

These deterministic results concern the quadratic limit criterion.
They do not require convergence of the actual fitted parameters.
-/

@[expose] public section
open Real Set
namespace Asymptotics.SkewTHalfCone

open HalfTMin (projectedPair projected continuous_projected efficient slope
  efficient_info_pos standardInfo)
open SkewTHalfMoments (info scoreMoments)

local notation "E" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ

noncomputable def proj (t : ℝ) (z : E) : ℝ × ℝ :=
  if t = 0 then projectedPair (z 0) (z 1 - z 0)
  else projected false (decide (t = 1)) (info 1 t) z

theorem continuous_proj (t : ℝ) : Continuous (proj t) := by
  unfold proj
  by_cases ht : t = 0
  · simp only [ht, ite_true, projectedPair]
    have he (j : Fin 2) : Continuous (fun z : E ↦ z j) := PiLp.continuous_apply 2 _ j
    have ha := (continuous_const (y := (0 : ℝ))).max
      (((he 1).sub (he 0)).const_mul (2 : ℝ) |>.div_const (3 : ℝ))
    exact ((he 0).div_const _ |>.sub ha).prodMk ha
  · simp only [ite_eq_right ht]
    exact continuous_projected _ _ _

variable {t : ℝ}

theorem cone_mem (ht : t ∈ Icc (0 : ℝ) 1) (z : E) :
    (t = 0 → 0 ≤ (proj t z).2) ∧ (t = 1 → (proj t z).2 ≤ 0) := by
  constructor
  · rintro rfl
    simp [proj, projectedPair]
  · rintro rfl
    have hd := efficient_info_pos false (scoreMoments one_pos ht).posDef
    simp only [proj, one_ne_zero, ite_false, decide_true, projected, ite_true]
    exact div_nonpos_of_nonpos_of_nonneg (min_le_left _ _) hd.le

private theorem finite_variational {I : Mat} (hI : I.PosDef) (active : Bool) (z : E)
    (u v : ℝ) (hv : active = true → v ≤ 0) :
    let a := projected false active I z
    0 ≤ (z 0 - (I 0 0 * a.1 + I 0 1 * a.2)) * (a.1-u) +
      (z 1 - (I 1 0 * a.1 + I 1 1 * a.2)) * (a.2-v) := by
  let a := projected false active I z
  let w := efficient false I z
  let d := I 1 1 - slope false I * I 0 1
  have ha : 0 < I 0 0 := hI.diag_pos
  have hd : 0 < d := efficient_info_pos false hI
  have hu : a.1 = (z 0 - I 0 1 * a.2) / I 0 0 := rfl
  have he : a.2 = (if active then min 0 w else w) / d := rfl
  have h₀ : z 0 - (I 0 0 * a.1 + I 0 1 * a.2) = 0 := by
    rw [hu, mul_div_cancel₀ _ ha.ne']
    ring
  have h₁ : z 1 - (I 1 0 * a.1 + I 1 1 * a.2) = w - d * a.2 := by
    rw [hu]
    simp only [w, efficient, d, HalfTMin.slope, Bool.false_eq_true, ite_false]
    field_simp
    ring
  dsimp only
  rw [h₀, zero_mul, zero_add, h₁, he, mul_div_cancel₀ _ hd.ne']
  cases active
  · simp
  · simp only [ite_true]
    rcases le_total 0 w with h | h
    · rw [min_eq_left h, sub_zero, zero_div, zero_sub]
      exact mul_nonneg h (neg_nonneg.mpr (hv rfl))
    · simp [min_eq_right h]

/-- First-order optimality of the projected quadratic maximizer. -/
theorem variational (ht : t ∈ Icc (0 : ℝ) 1) (z : E) (u v : ℝ)
    (h0 : t = 0 → 0 ≤ v) (h1 : t = 1 → v ≤ 0) :
    let a := proj t z
    let I := info 1 t
    0 ≤ (z 0 - (I 0 0 * a.1 + I 0 1 * a.2)) * (a.1-u) +
      (z 1 - (I 1 0 * a.1 + I 1 1 * a.2)) * (a.2-v) := by
  by_cases h : t = 0
  · subst t
    simp only [proj, ite_true, projectedPair, info, standardInfo]
    change 0 ≤ (z 0 - (2 * (z 0 / 2 - max 0 (2 * (z 1 - z 0) / 3)) +
      2 * max 0 (2 * (z 1 - z 0) / 3))) * (z 0 / 2 - max 0 (2 * (z 1 - z 0) / 3) - u) +
      (z 1 - (2 * (z 0 / 2 - max 0 (2 * (z 1 - z 0) / 3)) +
        7 / 2 * max 0 (2 * (z 1 - z 0) / 3))) * (max 0 (2 * (z 1 - z 0) / 3) - v)
    rcases le_total (2 * (z 1 - z 0) / 3) 0 with h | h
    · rw [max_eq_left h]
      nlinarith only [mul_nonneg (show 0 ≤ z 0 - z 1 by linarith) (h0 rfl)]
    · rw [max_eq_right h]
      exact le_of_eq (by ring)
  · simp only [proj, ite_eq_right h]
    exact finite_variational (scoreMoments one_pos ht).posDef _ z u v
      (fun hh ↦ h1 (of_decide_eq_true hh))

/-- For a positive definite two-by-two matrix, its determinant divided
by its trace is a lower bound on the smaller eigenvalue. -/
theorem matrix_curvature {I : Mat} (hI : I.PosDef) :
    ∃ c > (0 : ℝ), ∀ x y : ℝ,
      c * (x^2 + y^2) ≤ (I 0 0 * x + I 0 1 * y)*x + (I 1 0 * x + I 1 1 * y)*y := by
  have htr : 0 < I 0 0 + I 1 1 := add_pos hI.diag_pos hI.diag_pos
  have hs : I 1 0 = I 0 1 := by
    simpa [Matrix.conjTranspose_apply] using congrArg (fun M : Mat ↦ M 0 1) hI.isHermitian.eq
  refine ⟨I.det / (I 0 0 + I 1 1), div_pos hI.det_pos htr, fun x y ↦ ?_⟩
  rw [div_mul_eq_mul_div, div_le_iff₀ htr, Matrix.det_fin_two, hs]
  nlinarith only [sq_nonneg (I 0 0 * x + I 0 1 * y), sq_nonneg (I 0 1 * x + I 1 1 * y)]

theorem curvature (ht : t ∈ Icc (0 : ℝ) 1) :
    let I := info 1 t
    ∃ c > (0 : ℝ), ∀ x y : ℝ,
      c * (x^2 + y^2) ≤ (I 0 0 * x + I 0 1 * y)*x + (I 1 0 * x + I 1 1 * y)*y :=
  matrix_curvature (scoreMoments one_pos ht).posDef

#print axioms continuous_proj
#print axioms cone_mem
#print axioms variational
#print axioms curvature

end Asymptotics.SkewTHalfCone
end
