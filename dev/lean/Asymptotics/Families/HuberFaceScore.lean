module

public import Asymptotics.Families.LeftHuberLaplaceMoments
public import Asymptotics.Families.NIGBoundaryNormalInformation
public import Asymptotics.NonSmooth.Laplace
import all Asymptotics.NonSmooth.Laplace
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Location and log-scale scores at the two Huber endpoints

Both scores are in standardized observations. At the Laplace kink we
choose the symmetric subgradient, zero.

## Deviations

None.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.HuberFaceScore

local notation "V" => EuclideanSpace ℝ (Fin 2)

noncomputable def normalScore (z : ℝ) : V := WithLp.toLp 2 ![z, z ^ 2 - 1]

noncomputable def normalInfo : Matrix (Fin 2) (Fin 2) ℝ := Matrix.diagonal ![1, 2]

noncomputable def laplaceScore (z : ℝ) : V := WithLp.toLp 2 ![NonSmooth.absSlope z, |z| - 1]

noncomputable def laplaceInfo : Matrix (Fin 2) (Fin 2) ℝ := 1

open NIGBoundaryNormalInformation in
theorem normalMoments : ScoreMoments (gaussianReal 0 1) normalScore normalInfo := by
  have hp (t : V) (z : ℝ) :
      ⟪normalScore z, t⟫ = projection (t 0) (2 * t 1) 0 0 z := by
    simp [normalScore, projection, PiLp.inner_apply, Fin.sum_univ_two]
    ring
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · apply Matrix.posDef_diagonal_iff.mpr
    intro i
    fin_cases i <;> norm_num
  · unfold normalScore
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
    apply measurable_pi_iff.mpr
    intro i
    fin_cases i <;> dsimp <;> fun_prop
  · intro t
    simp_rw [hp]
    exact projection_memLp _ _ _ _
  · intro t
    simp_rw [hp]
    exact projection_mean _ _ _ _
  · intro t
    simp_rw [hp]
    rw [variance_of_integral_eq_zero (projection_memLp _ _ _ _).aemeasurable
      (projection_mean _ _ _ _), projection_second, real_inner_comm,
      Matrix.inner_toEuclideanCLM]
    simp [normalInfo, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
    ring

open NonSmooth NonSmooth.Laplace LeftHuberLaplaceMoments

theorem laplaceMoments : ScoreMoments law laplaceScore laplaceInfo := by
  have hm : Measurable laplaceScore := by
    unfold laplaceScore
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).measurable.comp
    apply measurable_pi_iff.mpr
    intro i
    fin_cases i
    · exact measurable_absSlope
    · exact (continuous_abs.sub continuous_const).measurable
  have hp (t : V) (z : ℝ) : ⟪laplaceScore z, t⟫ = basis (-t 1) (t 0) z := by
    simp [laplaceScore, PiLp.inner_apply, Fin.sum_univ_two, basis, scaleScore]
    ring
  have hmean (t : V) : (∫ z, ⟪laplaceScore z, t⟫ ∂law) = 0 := by
    rw [law_integral]
    simp_rw [hp, ← baseDensity_eq]
    exact (basis_moments _ _ 0 0).1
  have hsq (t : V) : (∫ z, ⟪laplaceScore z, t⟫ ^ 2 ∂law) = ⟪t, t⟫ := by
    rw [law_integral]
    simp_rw [hp, ← baseDensity_eq, pow_two]
    rw [(basis_moments _ _ _ _).2]
    rw [PiLp.inner_apply]
    simp [Fin.sum_univ_two, pow_two, add_comm]
  refine ⟨Matrix.PosDef.one, hm, ?_, hmean, ?_⟩
  · intro t
    by_cases ht : t = 0
    · simp [ht]
    apply (memLp_two_iff_integrable_sq (hm.inner measurable_const).aestronglyMeasurable).mpr
    exact Integrable.of_integral_ne_zero ((hsq t).trans_ne (inner_self_ne_zero.mpr ht))
  · intro t
    rw [variance_of_integral_eq_zero (hm.inner measurable_const).aemeasurable (hmean t), hsq]
    simp [laplaceInfo]

end Asymptotics.HuberFaceScore
end
