module

public import Asymptotics.Families.FKMLProfileProjection
public import Asymptotics.Families.FKMLProfileLinear
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scalar contrast for a one-dimensional FKML shape restriction

The information-weighted residual is normal to the permitted line.
Its quadratic loss is half the square of a standardized scalar contrast.

## Deviations
The direction must be nonzero. Fixing both shapes has codimension two.
-/

@[expose] public section
noncomputable section
open RealInnerProductSpace Asymptotics.FKMLJoint
namespace Asymptotics.FKMLProfile

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)
variable {t r : ℝ} {d : Pair}

def normalVec (d : Pair) : V := vec (-d.2,d.1)

theorem normal_orthogonal (d : Pair) : ⟪normalVec d,vec d⟫ = 0 := by
  simp [normalVec,vec,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,mul_comm]

theorem normal_ne (hd : d ≠ 0) : normalVec d ≠ 0 := by
  intro h
  apply hd
  apply Prod.ext
  · exact congrArg (fun x : V ↦ x 1) h
  · exact neg_eq_zero.mp (show -d.2 = 0 from congrArg (fun x : V ↦ x 0) h)

theorem contrast_pos (ht : t ∈ Frac) (hr : r ∈ Frac) (hd : d ≠ 0) :
    0 < ⟪normalVec d,op (info t r)⁻¹ (normalVec d)⟫ := by
  have hn : op (info t r)⁻¹ (normalVec d) ≠ 0 := by
    intro h
    apply normal_ne hd
    rw [← info_inverse ht hr (normalVec d),h,map_zero]
  simpa only [info_inverse ht hr] using info_pos ht hr hn

private theorem normal_span (hd : d ≠ 0) {z : V} (hz : ⟪z, vec d⟫ = 0) :
    ∃ a : ℝ, z = a • normalVec d := by
  have h : d.1 * z 0 + d.2 * z 1 = 0 := by
    simpa [vec,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,mul_comm] using hz
  by_cases h1 : d.1 = 0
  · have h2 : d.2 ≠ 0 := fun h2 ↦ hd (Prod.ext h1 h2)
    have hz1 : z 1 = 0 := by simpa [h1,h2] using h
    refine ⟨z 0 / (-d.2),?_⟩
    ext j
    fin_cases j
    · exact (div_mul_cancel₀ _ (neg_ne_zero.mpr h2)).symm
    · change z 1 = _ * d.1
      rw [hz1,h1,mul_zero]
  refine ⟨z 1 / d.1,?_⟩
  ext j
  fin_cases j
  · change z 0 = z 1 / d.1 * (-d.2)
    field_simp
    linarith
  · exact (div_mul_cancel₀ _ h1).symm

theorem contrast_sq (ht : t ∈ Frac) (hr : r ∈ Frac) (hd : d ≠ 0) (x : V) :
    2 * quadratic t r (x - projectScore t r d (op (info t r) x)) =
      (⟪normalVec d,x⟫ / Real.sqrt ⟪normalVec d,op (info t r)⁻¹ (normalVec d)⟫)^2 := by
  let y := x - projectScore t r d (op (info t r) x)
  have hy : ⟪op (info t r) y,vec d⟫ = 0 := by
    unfold y
    rw [map_sub]
    exact project_orthogonal ht hr d _
  obtain ⟨a,ha⟩ := normal_span hd hy
  have he : y = a • op (info t r)⁻¹ (normalVec d) := by
    rw [← inverse_info ht hr y,ha,map_smul]
  have hn : ⟪normalVec d,x⟫ = ⟪normalVec d,y⟫ := by
    unfold y
    rw [inner_sub_right,project_apply,real_inner_smul_right,normal_orthogonal,mul_zero,sub_zero]
  have hp := contrast_pos ht hr hd
  change 2 * (⟪op (info t r) y,y⟫ / 2) = _
  rw [hn,ha,he,real_inner_smul_left,real_inner_smul_right,div_pow,Real.sq_sqrt hp.le]
  field_simp

end Asymptotics.FKMLProfile
