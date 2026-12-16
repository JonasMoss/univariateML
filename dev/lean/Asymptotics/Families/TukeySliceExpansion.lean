module

public import Asymptotics.Families.TukeySeamInformation

set_option linter.style.header false

/-! # Restricting a Tukey score expansion to the free coordinates

The adjoint of coordinate inclusion is a contraction. Applying it to a
sample score expansion preserves the error bound and restricts the information
matrix to its principal block.

## Deviations

The ambient expansion is an explicit pointwise hypothesis. This deterministic
transfer does not require the score equation to hold at a constrained fit.
-/

@[expose] public section

open MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {k : ℕ} {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "E" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def freeScore (e : Fin k ↪ Fin 3) (p : V) (x : ℝ) : E :=
  (Held.includeCoordinates e).adjoint (gradient p x)

theorem normalized_freeScore (e : Fin k ↪ Fin 3) (s : IIDSample P (law p)) (q : V)
    (n : ℕ) (ω : Ω) :
    normalizedScore s (freeScore e q) n ω =
      (Held.includeCoordinates e).adjoint (normalizedScore s (gradient q) n ω) := by
  simp only [normalizedScore, freeScore, map_smul, map_sum]

private theorem projection_norm_le {d : ℕ} (e : Fin k ↪ Fin d)
    (v : EuclideanSpace ℝ (Fin d)) :
    ‖(Held.includeCoordinates e).adjoint v‖ ≤ ‖v‖ := by
  refine ((Held.includeCoordinates e).adjoint.le_opNorm v).trans ?_
  rw [ContinuousLinearMap.adjoint.norm_map]
  apply mul_le_of_le_one_left (norm_nonneg _)
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro u
  rw [(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _), one_mul]

theorem slice_expansion (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    {n : ℕ} {ω : Ω} {z : E} {ε : ℝ}
    (h : ‖normalizedScore s (gradient (slice e p z)) n ω -
      (normalizedScore s (gradient p) n ω -
        op (information p) (Real.sqrt (n : ℝ) • (slice e p z - p)))‖ ≤
      ε * ‖Real.sqrt (n : ℝ) • (slice e p z - p)‖) :
    ‖normalizedScore s (freeScore e (slice e p z)) n ω -
      (normalizedScore s (freeScore e p) n ω -
        op ((information p).submatrix e e) (Real.sqrt (n : ℝ) • (z - Held.freeTruth e p)))‖ ≤
      ε * ‖Real.sqrt (n : ℝ) • (z - Held.freeTruth e p)‖ := by
  have hz : Real.sqrt (n : ℝ) • (slice e p z - p) =
      Held.includeCoordinates e (Real.sqrt (n : ℝ) • (z - Held.freeTruth e p)) := by
    rw [slice, Held.chart, add_sub_cancel_left, map_smul]
  rw [hz, (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)] at h
  rw [normalized_freeScore, normalized_freeScore, ← Held.includeCoordinates_information,
    Held.information_operator, ContinuousLinearMap.comp_apply, ContinuousLinearMap.comp_apply,
    ← map_sub, ← map_sub]
  exact (projection_norm_le e _).trans h

end Asymptotics.TukeyLambdaRegular.Seam
