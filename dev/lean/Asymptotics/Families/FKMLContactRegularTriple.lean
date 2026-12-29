module

public import Asymptotics.Families.FKMLContactGapTriple
public import Asymptotics.Face.BoundComparison
import Asymptotics.Face.Exponential

set_option linter.style.header false

/-! # Projected regular fit with location, scale and opposite shape free

Issue #142. With the contact pinned, the local coordinates are physical
scale and opposite shape. At the lower shape boundary the information
projection enforces the nonnegative second coordinate.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Triple

variable {t : ℝ}
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

def cost (t : ℝ) (Z x : V) : ℝ :=
  (∫ u, ⟪pairScore t u,x⟫^2 ∂unitLaw)/2 - ⟪Z,x⟫

def normal : V := EuclideanSpace.single 1 1

def optimum (t : ℝ) (Z : V) : V :=
  if t = -1 then Face.project normal (op (info t)⁻¹ normal) (op (info t)⁻¹ Z)
  else op (info t)⁻¹ Z

theorem continuous_optimum (t : ℝ) : Continuous (optimum t) := by
  unfold optimum
  by_cases he : t = -1
  · simp only [ite_eq_left he]
    exact (Face.continuous_project _ _).comp (op (info t)⁻¹).continuous
  simp only [ite_eq_right he]
  exact (op (info t)⁻¹).continuous

private theorem normal_inner (x : V) : ⟪normal,x⟫ = x 1 := by
  simp [normal,EuclideanSpace.inner_single_left]

private theorem depth (h : (info t).PosDef) : 0 < ⟪normal,op (info t)⁻¹ normal⟫ := by
  have hn : normal ≠ 0 := by simp [normal]
  rw [inner_toEuclideanCLM]
  simpa using (Matrix.posDef_inv_iff.mpr h).dotProduct_mulVec_pos
    (show WithLp.ofLp normal ≠ 0 from fun h ↦ hn (WithLp.ofLp_injective 2 h))

theorem optimum_feasible (ht : ScoreMoments unitLaw (pairScore t) (info t)) (Z : V) (he : t = -1) :
    0 ≤ optimum t Z 1 := by
  rw [← normal_inner,optimum,ite_eq_left he,Face.project_depth (depth ht.posDef)]
  exact le_max_left _ _

theorem cost_eq (ht : ScoreMoments unitLaw (pairScore t) (info t)) (Z x : V) :
    cost t Z x = Face.criterion (op (info t)) Z x := by
  rw [cost,Face.criterion,← ht.variance x,variance_eq_integral (ht.square_integrable x).aemeasurable]
  simp [ht.centered x]

theorem optimum_growth (ht : ScoreMoments unitLaw (pairScore t) (info t)) :
    ∃ k > (0:ℝ), ∀ Z x : V, (t = -1 → 0 ≤ x 1) →
      k*‖x-optimum t Z‖^2 ≤ cost t Z x - cost t Z (optimum t Z) := by
  let H := Face.matrixInformation ht.posDef
  have hinv (y : V) : op (info t) (op (info t)⁻¹ y) = y := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv (info t) ((Matrix.isUnit_iff_isUnit_det _).mp ht.posDef.isUnit),map_one]
    rfl
  refine ⟨H.curvature/2,half_pos H.positive,?_⟩
  intro Z x hx
  rw [cost_eq ht,cost_eq ht,optimum]
  split_ifs with he
  · exact Face.project_growth H (hinv Z) (hinv normal) (depth ht.posDef)
      (by rw [normal_inner];exact hx he)
  exact Face.ambient_growth H (hinv Z) x

end Asymptotics.FKMLContact.Triple
