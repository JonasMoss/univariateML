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
  obtain ⟨y, hy, hmin⟩ := exists_minimum W.isClosed_of_finiteDimensional W.zero_mem H (J d)
  refine ⟨d - y, sub_ne_zero.mpr (by rintro rfl; contradiction), by simpa using hy,?_⟩
  intro x hx
  have h₁ := variational W.convex H hy (W.add_mem hy hx) hmin
  have h₂ := variational W.convex H hy (W.add_mem hy (W.neg_mem hx)) hmin
  rw [add_sub_cancel_left, inner_sub_left] at h₁
  rw [add_sub_cancel_left, inner_neg_right, inner_sub_left] at h₂
  rw [inner_sub_right,H.symmetric x d,H.symmetric x y]
  linarith

omit [FiniteDimensional ℝ E] in
/-- With one inequality the efficient score is nonpositive exactly when
the constraint binds. Here `r` is the inward coordinate at the optimum. -/
theorem efficient_sign (H : Information J) {W : Submodule ℝ E} {d e x z : E}
    (he : e ≠ 0) (hw : d - e ∈ W) (ho : ∀ y ∈ W, ⟪J y, e⟫ = 0)
    {r : ℝ} (hr : 0 ≤ r) (hx : x - r • d ∈ W) (hstat : ∀ y ∈ W, ⟪z - J x, y⟫ = 0)
    (hle : ⟪z - J x, d⟫ ≤ 0) (hslack : 0 < r → ⟪z - J x, d⟫ = 0) :
    r = 0 ↔ ⟪z, e⟫ ≤ 0 := by
  have ha := ho _ (W.add_mem hx (W.smul_mem r hw))
  rw [smul_sub, sub_add_sub_cancel, map_sub, map_smul, inner_sub_left, real_inner_smul_left] at ha
  have hb := hstat _ hw
  rw [inner_sub_right, inner_sub_left z (J x) e] at hb
  constructor
  · intro h
    subst r
    linarith
  intro h
  by_contra hn
  have hpos := lt_of_le_of_ne hr (Ne.symm hn)
  have hcurv := (mul_pos H.positive (sq_pos_of_pos (norm_pos_iff.mpr he))).trans_le (H.lower e)
  linarith [hslack hpos, mul_pos hpos hcurv]

variable {n : ℕ} {M : Matrix (Fin n) (Fin n) ℝ}
local notation "V" => EuclideanSpace ℝ (Fin n)
local notation "A" => Matrix.toEuclideanCLM (𝕜 := ℝ) M

theorem gaussian_direction (h : M.PosDef) {e : V} (he : e ≠ 0) :
    (∀ᵐ z ∂multivariateGaussian 0 M, ⟪z, e⟫ ≠ 0) ∧
    multivariateGaussian 0 M {z | ⟪z, e⟫ ≤ 0} = 1/2 := by
  have hp : 0 < WithLp.ofLp e ⬝ᵥ M *ᵥ WithLp.ofLp e := by
    simpa using h.dotProduct_mulVec_pos
      (show WithLp.ofLp e ≠ 0 from fun h ↦ he (WithLp.ofLp_injective 2 h))
  have hp' := (Real.toNNReal_pos.mpr hp).ne'
  let := nullSingletonClass_gaussianReal (μ:=0) hp'
  have heq := multivariateGaussian_map_inner h.posSemidef e
  have hm : Measurable (fun z : V ↦ ⟪z, e⟫) := by fun_prop
  constructor
  · rw [ae_iff]
    simp only [not_ne_iff]
    change multivariateGaussian 0 M ((fun z : V ↦ ⟪z, e⟫) ⁻¹' {0}) = 0
    rw [← Measure.map_apply hm (measurableSet_singleton _), heq]
    exact measure_singleton _
  change multivariateGaussian 0 M ((fun z : V ↦ ⟪z, e⟫) ⁻¹' Iic 0) = _
  rw [← Measure.map_apply hm measurableSet_Iic, heq]
  exact gaussian_half_nonpositive _ hp'

/-- A direction outside the linear space of an active set cannot have
zero multiplier at a stationary point on that space, almost surely. -/
theorem strict_multiplier (h : M.PosDef) {W : Submodule ℝ V} {d : V} (hd : d ∉ W) :
    ∀ᵐ z ∂multivariateGaussian 0 M, ∀ x ∈ W,
      (∀ y ∈ W, ⟪z - A x, y⟫ = 0) → ⟪z - A x, d⟫ ≠ 0 := by
  obtain ⟨e, he, hw, ho⟩ := efficient_direction (matrixInformation h) hd
  filter_upwards [(gaussian_direction h he).1] with z hz x hx hstat heq
  have H := hstat _ hw
  rw [inner_sub_right, heq, inner_sub_left, ho x hx] at H
  exact hz (by linarith)


/-- The second inequality can be vacuous, by taking `other = 0`. -/
structure TestedFace (E : Type*) [NormedAddCommGroup E] [InnerProductSpace ℝ E] where
  space : Submodule ℝ E
  coord : E →L[ℝ] ℝ
  other : E →L[ℝ] ℝ
  dir : E
  tangent : dir ∈ space
  unit : coord dir = 1
  fixed : other dir = 0

namespace TestedFace

section
omit [FiniteDimensional ℝ E]

variable (F : TestedFace E) {x z : E}

def feasible : Set E := {x | x ∈ F.space ∧ 0 ≤ F.coord x ∧ 0 ≤ F.other x}

def nuisance : Submodule ℝ E := F.space ⊓ LinearMap.ker F.coord.toLinearMap

def corner : Submodule ℝ E := F.nuisance ⊓ LinearMap.ker F.other.toLinearMap

def slope (J : E →L[ℝ] E) (z x : E) := ⟪z - J x, F.dir⟫

def signed (J : E →L[ℝ] E) (z x : E) := F.coord x + F.slope J z x

theorem dir_out : F.dir ∉ F.nuisance := by
  intro h
  exact one_ne_zero (F.unit.symm.trans h.2)

theorem inward (hx : x ∈ F.feasible) {a : ℝ} (ha : 0 ≤ F.coord x + a) :
    x + a • F.dir ∈ F.feasible := by
  refine ⟨F.space.add_mem hx.1 (F.space.smul_mem _ F.tangent), ?_, ?_⟩
  · simpa [F.unit] using ha
  · simpa [F.fixed] using hx.2.2

def Optimal (J : E →L[ℝ] E) (z x : E) :=
  x ∈ F.feasible ∧ ∀ y ∈ F.feasible, ⟪z - J x, y - x⟫ ≤ 0

variable {F}

theorem Optimal.signs (h : F.Optimal J z x) :
    F.slope J z x ≤ 0 ∧ (0 < F.coord x → F.slope J z x = 0) := by
  have h₁ := h.2 _ (F.inward h.1 (a := 1) (by linarith [h.1.2.1]))
  rw [one_smul, add_sub_cancel_left] at h₁
  refine ⟨h₁, fun hp ↦ le_antisymm h₁ ?_⟩
  have h₂ := h.2 _ (F.inward h.1 (a := -F.coord x) (by simp))
  rw [add_sub_cancel_left, real_inner_smul_right, neg_mul, neg_nonpos] at h₂
  exact nonneg_of_mul_nonneg_right h₂ hp

theorem Optimal.binding (h : F.Optimal J z x) :
    F.coord x = 0 ↔ F.signed J z x ≤ 0 := by
  rcases h.1.2.1.eq_or_lt with he | hp
  · simp [signed, ← he, h.signs.1]
  simp [signed, h.signs.2 hp, hp.ne', hp.not_ge]

theorem Optimal.stationary (h : F.Optimal J z x) {y : E} (hy : y ∈ F.nuisance)
    (hother : F.other x = 0 → F.other y = 0) : ⟪z - J x, y⟫ = 0 := by
  have move (v : E) (hv : v ∈ F.nuisance) (hf : F.other x = 0 → F.other v = 0) :
      ⟪z - J x, v⟫ ≤ 0 := by
    have hw : ∃ a : ℝ, 0 < a ∧ 0 ≤ F.other x + a * F.other v := by
      rcases h.1.2.2.eq_or_lt with he | hp
      · exact ⟨1, one_pos, by rw [hf he.symm, ← he]; simp⟩
      have hc : ContinuousAt (fun a : ℝ ↦ F.other x + a * F.other v) 0 := by fun_prop
      obtain ⟨a, ha, hh⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ)) (a := 0)).and
        (hc.continuousWithinAt.eventually (le_mem_nhds (by simpa using hp)))).exists
      exact ⟨a, ha, hh⟩
    obtain ⟨a, ha, hh⟩ := hw
    have ht : x + a • v ∈ F.feasible := by
      have he : F.coord v = 0 := hv.2
      refine ⟨F.space.add_mem h.1.1 (F.space.smul_mem a hv.1), ?_, ?_⟩
      · simpa [he] using h.1.2.1
      · simpa using hh
    have hm := h.2 _ ht
    rw [add_sub_cancel_left, real_inner_smul_right] at hm
    exact nonpos_of_mul_nonpos_right hm ha
  have hn := move (-y) (F.nuisance.neg_mem hy) (by intro he; simp [hother he])
  rw [inner_neg_right, neg_nonpos] at hn
  exact le_antisymm (move y hy hother) hn

end
variable (G : TestedFace (EuclideanSpace ℝ (Fin n)))

theorem strict (h : M.PosDef) :
    ∀ᵐ z ∂multivariateGaussian 0 M, ∀ x, G.Optimal A z x → G.signed A z x ≠ 0 := by
  have hd : G.dir ∉ G.corner := fun hm ↦ G.dir_out hm.1
  filter_upwards [strict_multiplier h hd, strict_multiplier h G.dir_out] with z hc hn x hx he
  have he' := hx.binding.mpr he.le
  have hz : ⟪z - A x, G.dir⟫ = 0 := by simpa [signed, slope, he'] using he
  have hm : x ∈ G.nuisance := ⟨hx.1.1, he'⟩
  by_cases ho : G.other x = 0
  · exact hc x ⟨hm, ho⟩ (fun _ hy ↦ hx.stationary hy.1 (fun _ ↦ hy.2)) hz
  exact hn x hm (fun _ hy ↦ hx.stationary hy (fun H ↦ (ho H).elim)) hz

theorem half (h : M.PosDef) (ho : ∀ y ∈ G.space, G.other y = 0)
    {X : V → V} (hx : ∀ z, G.Optimal A z (X z)) :
    multivariateGaussian 0 M {z | G.coord (X z) = 0} = 1/2 := by
  obtain ⟨e, he, hw, hproj⟩ := efficient_direction (matrixInformation h) G.dir_out
  refine Eq.trans (congrArg _ (Set.ext fun z ↦ ?_)) (gaussian_direction h he).2
  have hm : X z - G.coord (X z) • G.dir ∈ G.nuisance := by
    refine ⟨G.space.sub_mem (hx z).1.1 (G.space.smul_mem _ G.tangent), ?_⟩
    change G.coord _ = 0
    simp [G.unit]
  exact efficient_sign (matrixInformation h) he hw hproj (hx z).1.2.1 hm
    (fun y hy ↦ (hx z).stationary hy (fun _ ↦ ho y hy.1)) (hx z).signs.1 (hx z).signs.2

end TestedFace
end Asymptotics.Face
