module

public import Asymptotics.Families.NIGBoundaryNormalInformation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Quadratic NIG decisions at normal truth

The three tangent cones use standardized mean, relative variance,
signed skew and nonnegative shape, in that order. Orthogonalizing
the last column against the unrestricted directions gives the score
that decides between a finite fit and a face. The best normal fit has
both shape coordinates zero, even when the whole face includes IG.

## Deviations

This solves the limiting quadratic problem. It does not approximate
the original likelihood. The relative variance coordinate equals
twice the log SD coordinate to first order.
-/

@[expose] public section
open Set RealInnerProductSpace
namespace Asymptotics.NIGNormalDecision
open NIGBoundaryNormalInformation

inductive Mask where
  | free
  | location (k : ℝ)
  | both (k : ℝ)

def tangent : Mask → V → Prop
  | .free, _ => True
  | .location k, x => x 2 = k * x 3
  | .both k, x => x 2 = k * x 3 ∧ x 0 = k * x 1 - k^3 * x 3

def cone (m : Mask) : Set V := {x | tangent m x ∧ 0 ≤ x 3}

def normal (m : Mask) : Set V := {x | tangent m x ∧ x 2 = 0 ∧ x 3 = 0}

noncomputable def bil (x y : V) :=
  x 0 * y 0 + x 1 * y 1 / 2 + 3 * x 2 * y 2 / 2 + 3 * x 3 * y 3 / 8

noncomputable def objective (z x : V) := ⟪z,x⟫ - bil x x / 2

noncomputable def direction : Mask → V
  | .free => WithLp.toLp 2 ![0,0,0,1]
  | .location k => WithLp.toLp 2 ![0,0,k,1]
  | .both k => WithLp.toLp 2 ![-k^3 / (1+2*k^2),2*k^4 / (1+2*k^2),k,1]

noncomputable def info : Mask → ℝ
  | .free => 3 / 8
  | .location k => 3*k^2 / 2 + 3 / 8
  | .both k => 3*k^2 / 2 + 3 / 8 + k^6 / (1+2*k^2)

noncomputable def inward (m : Mask) (z : V) := ⟪direction m,z⟫

noncomputable def height (m : Mask) (z : V) := max (inward m z) 0 / info m

noncomputable def nuisance : Mask → V → V
  | .free, z => WithLp.toLp 2 ![z 0,2*z 1,2*z 2/3,0]
  | .location _, z => WithLp.toLp 2 ![z 0,2*z 1,0,0]
  | .both k, z =>
      let u := 2*(k*z 0 + z 1) / (1+2*k^2)
      WithLp.toLp 2 ![k*u,u,0,0]

noncomputable def fit (m : Mask) (z : V) := nuisance m z + height m z • direction m

noncomputable def bestNormal (m : Mask) (z : V) : V :=
  match m with
  | .free => nuisance (.location 0) z
  | _ => nuisance m z

theorem info_pos (m : Mask) : 0 < info m := by
  cases m <;> unfold info <;> positivity

theorem bil_eq (x y : V) :
    bil x y = ⟪x,Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4) information y⟫ := by
  rw [Matrix.inner_toEuclideanCLM]
  simp [bil,information,Matrix.mulVec,dotProduct,Fin.sum_univ_four]
  ring

theorem bil_pos {x : V} (hx : x ≠ 0) : 0 < bil x x := by
  rw [bil_eq,Matrix.inner_toEuclideanCLM]
  simpa only [star_trivial] using information_posDef.dotProduct_mulVec_pos
    (show x.ofLp ≠ 0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))

theorem direction_info (m : Mask) : bil (direction m) (direction m) = info m := by
  cases m with
  | free => norm_num [bil,direction,info]
  | location => simp [bil,direction,info]; ring
  | both k =>
    have hd : 0 < 1+2*k^2 := by positivity
    simp [bil,direction,info]
    field_simp
    ring

theorem fit_height (m : Mask) (z : V) : fit m z 3 = height m z := by
  cases m <;> simp [fit,nuisance,direction]

theorem finite_iff (m : Mask) (z : V) : 0 < fit m z 3 ↔ 0 < inward m z := by
  rw [fit_height,height,lt_div_iff₀ (info_pos m),zero_mul]
  simp

theorem fit_mem (m : Mask) (z : V) : fit m z ∈ cone m := by
  refine ⟨?_, by rw [fit_height]; exact div_nonneg (le_max_right _ _) (info_pos m).le⟩
  cases m with
  | free => trivial
  | location => simp [tangent,fit,nuisance,direction,mul_comm]
  | both k =>
    have hd : 0 < 1+2*k^2 := by positivity
    simp [tangent,fit,nuisance,direction,mul_comm (height _ _) k]
    field_simp
    ring

private theorem residual {m : Mask} (z x : V) (hx : tangent m x) (u : ℝ) :
    ⟪z,x⟫ - bil (nuisance m z + u • direction m) x = (inward m z - info m*u)*x 3 := by
  cases m with
  | free => simp [bil,nuisance,direction,info,inward,PiLp.inner_apply,Fin.sum_univ_four]; ring
  | location k =>
    simp only [tangent] at hx
    simp [bil,nuisance,direction,info,inward,PiLp.inner_apply,Fin.sum_univ_four,hx]
    ring
  | both k =>
    have hd : 0 < 1+2*k^2 := by positivity
    simp only [tangent] at hx
    simp [bil,nuisance,direction,info,inward,PiLp.inner_apply,Fin.sum_univ_four,hx.1,hx.2]
    field_simp
    ring

theorem residual_fit (m : Mask) (z : V) {x : V} (hx : tangent m x) :
    ⟪z,x⟫ - bil (fit m z) x = min (inward m z) 0 * x 3 := by
  rw [fit,residual z _ hx,height,mul_div_cancel₀ _ (info_pos m).ne']
  rcases le_total (inward m z) 0 with h | h
  · rw [max_eq_right h,min_eq_left h,sub_zero]
  · rw [max_eq_left h,min_eq_right h,sub_self]

theorem fit_gain (m : Mask) (z : V) : 2 * objective z (fit m z) = bil (fit m z) (fit m z) := by
  have h := residual_fit m z (fit_mem m z).1
  rw [fit_height,height] at h
  unfold objective
  rcases le_total (inward m z) 0 with he | he
  · rw [max_eq_right he,zero_div,mul_zero] at h
    linarith
  · rw [min_eq_right he,zero_mul] at h
    linarith

theorem separation (m : Mask) (z : V) {x : V} (hx : x ∈ cone m) :
    objective z x + bil (x-fit m z) (x-fit m z) / 2 ≤ objective z (fit m z) := by
  have hr : ⟪z,x⟫ - bil (fit m z) x ≤ 0 := (residual_fit m z hx.1).trans_le
    (mul_nonpos_of_nonpos_of_nonneg (min_le_right _ _) hx.2)
  have he : bil (x-fit m z) (x-fit m z) = bil x x - 2 * bil (fit m z) x +
      bil (fit m z) (fit m z) := by
    simp [bil]
    ring
  rw [he,objective]
  linarith only [hr,fit_gain m z]

theorem unique (m : Mask) (z : V) {x : V} :
    x ∈ cone m ∧ IsMaxOn (objective z) (cone m) x ↔ x = fit m z := by
  constructor
  · rintro ⟨hx,hm⟩
    by_contra h
    have hle : objective z (fit m z) ≤ objective z x := hm (fit_mem m z)
    linarith only [hle,separation m z hx,bil_pos (sub_ne_zero.mpr h)]
  · rintro rfl
    refine ⟨fit_mem m z,fun y hy ↦ ?_⟩
    rcases eq_or_ne y (fit m z) with h | h
    · exact (congrArg (objective z) h).le
    · change objective z y ≤ objective z (fit m z)
      linarith only [separation m z hy,bil_pos (sub_ne_zero.mpr h)]

theorem normal_mem (m : Mask) (z : V) : bestNormal m z ∈ normal m := by
  cases m <;> simp [normal,tangent,bestNormal,nuisance]

theorem normal_residual (m : Mask) (z : V) {x : V} (hx : x ∈ normal m) :
    ⟪z,x⟫ = bil (bestNormal m z) x := by
  have hr (k : Mask) (h : tangent k x) := residual z x h 0
  cases m with
  | free =>
    have h : tangent (.location 0) x := by simp [tangent,hx.2.1]
    simpa [bestNormal,hx.2.2,sub_eq_zero] using hr _ h
  | location k | both k =>
    simpa [bestNormal,hx.2.2,sub_eq_zero] using hr _ hx.1

theorem normal_gain (m : Mask) (z : V) :
    2 * objective z (bestNormal m z) = bil (bestNormal m z) (bestNormal m z) := by
  rw [objective,normal_residual m z (normal_mem m z)]
  ring

theorem normal_unique (m : Mask) (z : V) {x : V} :
    x ∈ normal m ∧ IsMaxOn (objective z) (normal m) x ↔ x = bestNormal m z := by
  have hgap (y : V) (hy : y ∈ normal m) (hne : y ≠ bestNormal m z) :
      objective z y < objective z (bestNormal m z) := by
    have h := bil_pos (sub_ne_zero.mpr hne)
    have he : bil (y-bestNormal m z) (y-bestNormal m z) = bil y y -
        2 * bil (bestNormal m z) y + bil (bestNormal m z) (bestNormal m z) := by
      simp [bil]
      ring
    rw [he] at h
    rw [objective,normal_residual m z hy]
    linarith only [h,normal_gain m z]
  constructor
  · rintro ⟨hx,hm⟩
    by_contra h
    exact (hgap x hx h).not_ge (hm (normal_mem m z))
  · rintro rfl
    refine ⟨normal_mem m z,fun y hy ↦ ?_⟩
    rcases eq_or_ne y (bestNormal m z) with h | h
    · exact (congrArg (objective z) h).le
    · exact (hgap y hy h).le

theorem gain (m : Mask) (z : V) :
    2 * (objective z (fit m z) - objective z (bestNormal m z)) =
      (max (inward m z) 0)^2 / info m + (match m with
      | .free => 2 * (z 2)^2 / 3
      | _ => 0) := by
  have ht : tangent m (direction m) := by
    cases m with
    | free => trivial
    | location => simp [tangent,direction]
    | both k =>
      have hd : 0 < 1+2*k^2 := by positivity
      simp [tangent,direction]
      field_simp
      ring
  have ho : bil (nuisance m z) (direction m) = 0 := by
    have h := residual z _ ht 0
    rw [real_inner_comm] at h
    have h3 : direction m 3 = 1 := by cases m <;> simp [direction]
    simpa only [zero_smul,add_zero,mul_zero,sub_zero,h3,mul_one,inward,
      sub_eq_self] using h
  have he : bil (fit m z) (fit m z) = bil (nuisance m z) (nuisance m z) +
      2 * height m z * bil (nuisance m z) (direction m) +
      (height m z)^2 * bil (direction m) (direction m) := by
    simp [bil,fit]
    ring
  have hsq : (height m z)^2 * info m = (max (inward m z) 0)^2 / info m := by
    have := info_pos m
    unfold height
    field_simp
  rw [mul_sub,fit_gain,normal_gain,he,ho,mul_zero,add_zero,direction_info,hsq]
  cases m with
  | free => simp [bil,nuisance,bestNormal]; ring
  | location | both => simp [bestNormal]

end Asymptotics.NIGNormalDecision
