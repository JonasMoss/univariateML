module

public import Asymptotics.Families.FKMLJointMLE
public import Asymptotics.Families.FKMLJointJacobian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML shape lines and projection in the information metric

The constrained quadratic optimum is the projection of the unrestricted
optimum onto the admissible direction. A zero direction fixes both shapes.

## Deviations
This is a deterministic calculation in the two shape coordinates.
-/

@[expose] public section
noncomputable section
open Set RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLProfile

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {t r : ℝ} {d p : Pair}

def shapeLine (t r : ℝ) (d : Pair) := {p : Pair | ∃ a : ℝ, p - (t,r) = a • d}

theorem line_closed (t r : ℝ) (d : Pair) : IsClosed (shapeLine t r d) := by
  have he : shapeLine t r d = (fun p : Pair ↦ p - (t,r)) ⁻¹'
      (Submodule.span ℝ {d} : Set Pair) := by
    ext p
    simp only [shapeLine,mem_ofPred_eq,mem_preimage,SetLike.mem_coe,Submodule.mem_span_singleton]
    exact exists_congr fun _ ↦ eq_comm
  rw [he]
  exact (Submodule.span ℝ {d}).isClosed_of_finiteDimensional.preimage (by fun_prop)

theorem line_mem (t r : ℝ) (d : Pair) : (t,r) ∈ shapeLine t r d :=
  ⟨0,by simp⟩

theorem line_shift (hp : p ∈ shapeLine t r d) (y : ℝ) : p + y • d ∈ shapeLine t r d := by
  obtain ⟨a,ha⟩ := hp
  exact ⟨a+y, by rw [add_smul,← ha]; abel⟩

theorem line_zero (t r : ℝ) : shapeLine t r 0 = {(t,r)} := by
  ext p
  simp [shapeLine,sub_eq_zero]

theorem line_fst (t r : ℝ) : shapeLine t r (1,0) = {p | p.2 = r} := by
  ext p
  simp [shapeLine,Prod.ext_iff,sub_eq_zero]

theorem line_snd (t r : ℝ) : shapeLine t r (0,1) = {p | p.1 = t} := by
  ext p
  simp [shapeLine,Prod.ext_iff,sub_eq_zero]

def projectScore (t r : ℝ) (d : Pair) : V →L[ℝ] V where
  toFun z := (⟪z,vec d⟫ / ⟪op (info t r) (vec d),vec d⟫) • vec d
  map_add' x y := by rw [inner_add_left,add_div,add_smul]
  map_smul' a x := by simp [real_inner_smul_left,mul_div_assoc,mul_smul]
  cont := by fun_prop

theorem project_apply (t r : ℝ) (d : Pair) (z : V) :
    projectScore t r d z = (⟪z,vec d⟫ / ⟪op (info t r) (vec d),vec d⟫) • vec d := rfl

theorem project_zero {z : V} (h : ⟪z, vec d⟫ = 0) : projectScore t r d z = 0 := by
  rw [project_apply,h,zero_div,zero_smul]

theorem info_pos (ht : t ∈ Frac) (hr : r ∈ Frac) {x : V} (hx : x ≠ 0) :
    0 < ⟪op (info t r) x,x⟫ := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  simpa using (moments ht hr).posDef.dotProduct_mulVec_pos
    (show WithLp.ofLp x ≠ 0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))

theorem project_fix (ht : t ∈ Frac) (hr : r ∈ Frac) {d : Pair} {p : Chart}
    (hp : p.2 ∈ shapeLine t r d) (n : ℕ) :
    projectScore t r d (op (info t r) (shapeShift t r n p)) = shapeShift t r n p := by
  obtain ⟨a,ha⟩ := hp
  have hv : vec (a • d) = a • vec d := by ext j; fin_cases j <;> rfl
  rw [shapeShift,ha,hv,map_smul,map_smul,map_smul,map_smul]
  by_cases hd : vec d = 0
  · simp [hd]
  rw [project_apply,div_self (info_pos ht hr hd).ne',one_smul]

theorem project_orthogonal (ht : t ∈ Frac) (hr : r ∈ Frac) (d : Pair) (z : V) :
    ⟪z - op (info t r) (projectScore t r d z),vec d⟫ = 0 := by
  by_cases hd : vec d = 0
  · simp [hd]
  rw [inner_sub_left,project_apply,map_smul,real_inner_smul_left,
    div_mul_cancel₀ _ (info_pos ht hr hd).ne',sub_self]

theorem quadratic_loss (ht : t ∈ Frac) (hr : r ∈ Frac) (d : Pair) (x : V) :
    quadratic t r x - quadratic t r (projectScore t r d (op (info t r) x)) =
      quadratic t r (x - projectScore t r d (op (info t r) x)) := by
  let y := projectScore t r d (op (info t r) x)
  have h : ⟪op (info t r) (x-y),y⟫ = 0 := by
    rw [map_sub]
    have he : ⟪op (info t r) x - op (info t r) y,vec d⟫ = 0 :=
      project_orthogonal ht hr d _
    unfold y
    rw [project_apply,real_inner_smul_right]
    exact mul_eq_zero_of_right _ he
  change quadratic t r x - quadratic t r y = quadratic t r (x-y)
  have hs := (information_inner_comm (moments ht hr).posDef.isHermitian x y).trans
    (real_inner_comm _ _)
  rw [map_sub,inner_sub_left] at h
  unfold quadratic
  rw [map_sub,inner_sub_left,inner_sub_right,inner_sub_right]
  linarith

theorem quadratic_loss_score (ht : t ∈ Frac) (hr : r ∈ Frac) (d : Pair) (z : V) :
    quadratic t r (op (info t r)⁻¹ z) - quadratic t r (projectScore t r d z) =
      quadratic t r (op (info t r)⁻¹ z - projectScore t r d z) := by
  have hi : op (info t r) (op (info t r)⁻¹ z) = z := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (moments ht hr).posDef.isUnit),
      map_one]
    rfl
  simpa only [hi] using quadratic_loss ht hr d (op (info t r)⁻¹ z)

theorem project_fixed (t r : ℝ) (z : V) : projectScore t r 0 z = 0 := by
  have hz : vec 0 = 0 := by ext j; fin_cases j <;> rfl
  exact project_zero (by rw [hz,inner_zero_right])

end Asymptotics.FKMLProfile
