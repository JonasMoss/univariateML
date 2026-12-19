module

public import Asymptotics.Families.SkewTSymExpansion
public import Asymptotics.Families.SkewTFaceJoint

set_option linter.style.header false

/-! # Gaussian projection for the centered skew-t fit

The same random vector drives both cones. Orthogonality leaves the
first three coordinates unchanged. The full fit clips the last
coordinate to its positive part, the restricted fit sets it to zero.

## Deviations

Standard normal truth in the efficient centered chart.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section

open ProbabilityTheory RealInnerProductSpace Chaining
open scoped ENNReal NNReal
open Twopiece3NormalDirect (V N)
open Supp3STSymmetric (efficientScore information scoreMoments)
open Singular.SkewNormal (truth score logDensity shellLikelihood)
local notation "G₀" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open SkewNormalInterior (law)
open SkewTFace (Choice nullSet)
open Face
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) information
local notation "Q" => multivariateGaussian 0 information⁻¹

local notation "e" => EuclideanSpace.basisFun (Fin 4) ℝ 3
local notation "H" => faceInformation scoreMoments.posDef

theorem null_mem : (0 : V) ∈ space ∩ nullSet := ⟨zero_mem, rfl⟩

theorem null_convex : Convex ℝ (space ∩ nullSet) :=
  space_convex.inter (FaceHessianCommon.coordinateNull_convex 3)

private theorem small_trial (x : V) (hx : 0 ≤ x 3) :
    ∃ n, localMap 0 n x ∈ space := by
  obtain ⟨ρ, hρ, hf⟩ := halfball
  have ht : Tendsto (fun n : ℕ ↦ (√(n : ℝ))⁻¹ * ‖x‖) atTop (𝓝 0) := by
    simpa using (tendsto_inv_atTop_zero.comp
      (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).mul_const ‖x‖
  obtain ⟨n, hn, hu⟩ := ((eventually_gt_atTop (0 : ℕ)).and
    (ht.eventually (gt_mem_nhds hρ))).exists
  refine ⟨n, hf _ ?_ ?_⟩
  · rw [Metric.mem_closedBall, dist_zero_right, localMap_apply, zero_add, norm_smul,
      Real.norm_of_nonneg (inv_nonneg.mpr (scale_pos n).le), scale_eq hn]
    exact hu.le
  rw [localMap_apply, zero_add]
  exact mul_nonneg (inv_nonneg.mpr (scale_pos n).le) hx

theorem full_tangent : tangent space 0 = {h | 0 ≤ ⟪e, h⟫} := by
  simp only [EuclideanSpace.basisFun_inner]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const
      (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3))
    intro x hx
    obtain ⟨n, hn⟩ := mem_iUnion.mp hx
    have hu : 0 ≤ localMap (0 : V) n x 3 := hn.2.1
    rw [localMap_apply, zero_add] at hu
    exact nonneg_of_mul_nonneg_right hu (inv_pos.mpr (scale_pos n))
  intro x hx
  obtain ⟨n, hn⟩ := small_trial x hx
  exact local_subset_tangent _ _ n hn

theorem null_tangent : tangent (space ∩ nullSet) 0 = {h | ⟪e, h⟫ = 0} := by
  simp only [EuclideanSpace.basisFun_inner]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3)
      continuous_const)
    intro x hx
    obtain ⟨n, hn⟩ := mem_iUnion.mp hx
    have hu : localMap (0 : V) n x 3 = 0 := hn.2
    rw [localMap_apply, zero_add] at hu
    exact (mul_eq_zero.mp hu).resolve_left (inv_ne_zero (scale_pos n).ne')
  intro x hx
  have hz : x 3 = 0 := hx
  obtain ⟨n, hn⟩ := small_trial x hz.ge
  refine local_subset_tangent _ _ n ⟨hn, ?_⟩
  change localMap (0 : V) n x 3 = 0
  rw [localMap_apply, zero_add, PiLp.smul_apply, smul_eq_mul, hz, mul_zero]

def clip (z : V) : V := WithLp.toLp 2 ![z 0, z 1, z 2, max 0 (z 3)]
def dropTail (z : V) : V := WithLp.toLp 2 ![z 0, z 1, z 2, 0]

theorem efficient_axis : J ((2 / 3 : ℝ) • e) = e := by
  apply ext_inner_right ℝ
  intro q
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM, EuclideanSpace.basisFun_inner]
  simp [information, Matrix.mulVec, dotProduct, Fin.sum_univ_four]

theorem projections (z : V) :
    (conePair space zero_mem H (J z)).1 = clip z ∧
    (conePair (space ∩ nullSet) null_mem H (J z)).1 = dropTail z ∧
    2 * (criterion J (J z) (dropTail z) - criterion J (J z) (clip z)) =
      (max 0 (z 3)) ^ 2 / (2 / 3) := by
  have hd : ⟪e, (2 / 3 : ℝ) • e⟫ = 2 / 3 := by
    rw [real_inner_smul_right, EuclideanSpace.basisFun_inner]
    simp
  have h := halfspace_quadratic H (b := z) rfl efficient_axis (by rw [hd]; norm_num)
  have h₁ : z + (max 0 (-⟪e, z⟫) / ⟪e, (2 / 3 : ℝ) • e⟫) • ((2 / 3 : ℝ) • e) = clip z := by
    rw [hd, EuclideanSpace.basisFun_inner, smul_smul, div_mul_cancel₀ _ (by norm_num)]
    ext i
    fin_cases i <;> simp [clip, EuclideanSpace.basisFun_apply]
    grind
  have h₂ : z + (-⟪e, z⟫ / ⟪e, (2 / 3 : ℝ) • e⟫) • ((2 / 3 : ℝ) • e) = dropTail z := by
    rw [hd, EuclideanSpace.basisFun_inner, smul_smul, div_mul_cancel₀ _ (by norm_num)]
    ext i
    fin_cases i <;> simp [dropTail, EuclideanSpace.basisFun_apply]
  dsimp only at h
  rw [h₁, h₂, ← full_tangent, ← null_tangent] at h
  have hu := argmax_spec isClosed_closure (zero_mem_tangent _ _ zero_mem) H (J z)
  have hv := argmax_spec isClosed_closure (zero_mem_tangent _ _ null_mem) H (J z)
  refine ⟨argmax_unique (tangent_convex _ _ space_convex zero_mem) H
    hu.1 h.1 hu.2 h.2.1, argmax_unique (tangent_convex _ _ null_convex null_mem) H
    hv.1 h.2.2.1 hv.2 h.2.2.2.1, ?_⟩
  simpa only [hd, EuclideanSpace.basisFun_inner] using h.2.2.2.2.2

end
end Asymptotics.SkewTSym
end
