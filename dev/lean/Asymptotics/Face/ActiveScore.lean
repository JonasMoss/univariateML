module

public import Asymptotics.Face.Exponential
public import Asymptotics.Face.Halfspace
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Efficient scores for exact decisions on a face

For a given set of binding constraints the remaining tangent directions
form a linear space. Projecting the tested direction off this space
gives a nondegenerate scalar Gaussian even when several bounds bind.

## Deviations
The nonvanishing result is for a positive definite Gaussian limit.
Finite-sample selection requires a separate directional comparison.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] {J : E →L[ℝ] E}

/-- Remove the nuisance component in the information inner product. -/
theorem efficient_direction (H : Information J) {W : Submodule ℝ E} {d : E} (hd : d ∉ W) :
    ∃ e : E, e ≠ 0 ∧ d - e ∈ W ∧ ∀ x ∈ W, ⟪J x, e⟫ = 0 := by
  obtain ⟨y,hy,hmin⟩ := exists_minimum W.isClosed_of_finiteDimensional W.zero_mem H (J d)
  refine ⟨d-y,sub_ne_zero.mpr (by rintro rfl; contradiction),by simpa using hy,?_⟩
  intro x hx
  have h₁ := variational W.convex H hy (W.add_mem hy hx) hmin
  have h₂ := variational W.convex H hy (W.add_mem hy (W.neg_mem hx)) hmin
  rw [add_sub_cancel_left,inner_sub_left] at h₁
  rw [add_sub_cancel_left,inner_neg_right,inner_sub_left] at h₂
  rw [inner_sub_right,H.symmetric x d,H.symmetric x y]
  linarith

omit [FiniteDimensional ℝ E] in
/-- With one inequality the efficient score is nonpositive exactly when
the constraint binds. Here `r` is the inward coordinate at the optimum. -/
theorem efficient_sign (H : Information J) {W : Submodule ℝ E} {d e x z : E}
    (he : e ≠ 0) (hw : d - e ∈ W) (ho : ∀ y ∈ W, ⟪J y,e⟫ = 0)
    {r : ℝ} (hr : 0 ≤ r) (hx : x - r • d ∈ W) (hstat : ∀ y ∈ W, ⟪z-J x,y⟫ = 0)
    (hle : ⟪z-J x,d⟫ ≤ 0) (hslack : 0 < r → ⟪z-J x,d⟫ = 0) :
    r = 0 ↔ ⟪z,e⟫ ≤ 0 := by
  have ha := ho _ (W.add_mem hx (W.smul_mem r hw))
  rw [smul_sub,sub_add_sub_cancel,map_sub,map_smul,inner_sub_left,real_inner_smul_left] at ha
  have hb := hstat _ hw
  rw [inner_sub_right,inner_sub_left z (J x) e] at hb
  constructor
  · intro h
    subst r
    linarith
  intro h
  by_contra hn
  have hpos := lt_of_le_of_ne hr (Ne.symm hn)
  have hcurv := (mul_pos H.positive (sq_pos_of_pos (norm_pos_iff.mpr he))).trans_le (H.lower e)
  linarith [hslack hpos,mul_pos hpos hcurv]

variable {n : ℕ} {M : Matrix (Fin n) (Fin n) ℝ}
local notation "V" => EuclideanSpace ℝ (Fin n)
local notation "A" => Matrix.toEuclideanCLM (𝕜 := ℝ) M

theorem gaussian_direction (h : M.PosDef) {e : V} (he : e ≠ 0) :
    (∀ᵐ z ∂multivariateGaussian 0 M, ⟪z,e⟫ ≠ 0) ∧
    multivariateGaussian 0 M {z | ⟪z,e⟫ ≤ 0} = 1/2 := by
  have hp : 0 < WithLp.ofLp e ⬝ᵥ M *ᵥ WithLp.ofLp e := by
    simpa using h.dotProduct_mulVec_pos
      (show WithLp.ofLp e ≠ 0 from fun h ↦ he (WithLp.ofLp_injective 2 h))
  have hp' := (Real.toNNReal_pos.mpr hp).ne'
  let := nullSingletonClass_gaussianReal (μ:=0) hp'
  have heq := multivariateGaussian_map_inner h.posSemidef e
  have hm : Measurable (fun z : V ↦ ⟪z,e⟫) := by fun_prop
  constructor
  · rw [ae_iff]
    simp only [not_ne_iff]
    change multivariateGaussian 0 M ((fun z : V ↦ ⟪z,e⟫) ⁻¹' {0}) = 0
    rw [← Measure.map_apply hm (measurableSet_singleton _),heq]
    exact measure_singleton _
  change multivariateGaussian 0 M ((fun z : V ↦ ⟪z,e⟫) ⁻¹' Iic 0) = _
  rw [← Measure.map_apply hm measurableSet_Iic,heq]
  exact gaussian_half_nonpositive _ hp'

/-- A direction outside the linear space of an active set cannot have
zero multiplier at a stationary point on that space, almost surely. -/
theorem strict_multiplier (h : M.PosDef) {W : Submodule ℝ V} {d : V} (hd : d ∉ W) :
    ∀ᵐ z ∂multivariateGaussian 0 M, ∀ x ∈ W,
      (∀ y ∈ W, ⟪z-A x,y⟫ = 0) → ⟪z-A x,d⟫ ≠ 0 := by
  obtain ⟨e,he,hw,ho⟩ := efficient_direction (matrixInformation h) hd
  filter_upwards [(gaussian_direction h he).1] with z hz x hx hstat heq
  have H := hstat _ hw
  rw [inner_sub_right,heq,inner_sub_left,ho x hx] at H
  exact hz (by linarith)

end Asymptotics.Face
