module

public import Asymptotics.Families.TukeyFittedExpansion
public import Asymptotics.Families.TukeyValueExpansion

set_option linter.style.header false

/-! # Quadratic likelihood gain at a fitted Tukey parameter

The affine slice preserves the norm of the displacement and restricts the
linear and quadratic terms to the free score and principal information block.
The smooth window and uniform Hessian control then give a relative quadratic
remainder at the fitted point.

## Deviations

The hypothesis is exact maximization with vanishing failure probability.
This result concerns likelihood values and does not assume a vanishing
score at a binding shape constraint. The real log gain agrees with the
extended likelihood difference on the smooth window used in the proof.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V} {k : ℕ}

local notation "E" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem slice_value (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    {n : ℕ} {ω : Ω} {z : E} {y ε : ℝ}
    (h : let d := Real.sqrt (n : ℝ) • (slice e p z - p)
         |y - ⟪normalizedScore s (gradient p) n ω, d⟫_ℝ +
           ⟪op (information p) d, d⟫_ℝ / 2| ≤ ε * ‖d‖ ^ 2) :
    let x := Real.sqrt (n : ℝ) • (z - Held.freeTruth e p)
    |y - ⟪normalizedScore s (freeScore e p) n ω, x⟫_ℝ +
      ⟪op ((information p).submatrix e e) x, x⟫_ℝ / 2| ≤ ε * ‖x‖ ^ 2 := by
  have hz : Real.sqrt (n : ℝ) • (slice e p z - p) =
      Held.includeCoordinates e (Real.sqrt (n : ℝ) • (z - Held.freeTruth e p)) := by
    rw [slice, Held.chart, add_sub_cancel_left, map_smul]
  dsimp only at h ⊢
  rw [hz, (Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)] at h
  rw [normalized_freeScore, ContinuousLinearMap.adjoint_inner_left,
    ← Held.includeCoordinates_information, Held.information_quadratic]
  exact h

noncomputable def fittedGain (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (n : ℕ) (ω : Ω) :=
  logGain s n ω (slice e p (m.estimate n ω))

theorem fitted_value [IsProbabilityMeasure P] (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) (ε : ℝ) (hε : 0 < ε) :
    let x := rootNError m.estimate (Held.freeTruth e p)
    Tendsto (fun n ↦ P {ω | ¬ |fittedGain e s m n ω -
      ⟪normalizedScore s (freeScore e p) n ω, x n ω⟫_ℝ +
      ⟪op ((information p).submatrix e e) (x n ω), x n ω⟫_ℝ / 2| ≤
      ε * ‖x n ω‖ ^ 2}) atTop (𝓝 0) := by
  dsimp only
  apply fitted_window_transfer e hp hl s m hm ε hε
  intro n ω r hw hn hh hq
  exact slice_value e s (hw.value_expansion s hn hε.le hh hq)

end Asymptotics.TukeyLambdaRegular.Seam
