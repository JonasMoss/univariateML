module

public import Asymptotics.Families.TukeyStrongFits
public import Asymptotics.Families.TukeyWindowRate

set_option linter.style.header false

/-!
# Linear expansion of the Tukey score in a smooth window

The uniform error of the mean Hessian controls the score remainder
relative to the root sample size times the parameter displacement.
The mean value inequality applies on the entire ambient ball.

## Deviations

This bound is deterministic. The hypotheses supply a smooth window and
a uniform Hessian error bound for the realized sample.
-/

public section

open Real Set MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V} {D : Set V}

local notation "op" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

theorem SmoothWindow.score_expansion {n : ℕ} {ω : Ω} {r ε : ℝ} (s : IIDSample P (law p))
    (hw : SmoothWindow p D r (fun i : Fin n ↦ s.obs i ω)) (hn : 0 < n)
    (hh : ∀ z : V, ‖z - p‖ ≤ r → ‖meanHessian s n ω z + op (information p)‖ ≤ ε)
    {q : V} (hq : ‖q - p‖ ≤ r) :
    ‖normalizedScore s (gradient q) n ω - (normalizedScore s (gradient p) n ω -
      op (information p) (Real.sqrt (n : ℝ) • (q - p)))‖ ≤
        ε * ‖Real.sqrt (n : ℝ) • (q - p)‖ := by
  have hm (z : V) : z ∈ Metric.closedBall p r ↔ ‖z - p‖ ≤ r := by
    rw [Metric.mem_closedBall, dist_eq_norm]
  have hmv := (convex_closedBall p r).norm_image_sub_le_of_norm_hasFDerivWithin_le'
    (φ := -op (information p))
    (fun z hz ↦ (hw.score_derivative s ((hm z).mp hz)).hasFDerivWithinAt)
    (fun z hz ↦ by rw [sub_neg_eq_add]; exact hh z ((hm z).mp hz))
    (Metric.mem_closedBall_self ((norm_nonneg _).trans hq)) ((hm q).mpr hq)
  rw [neg_apply, sub_neg_eq_add] at hmv
  have hq' : normalizedScore s (gradient q) n ω =
      Real.sqrt (n : ℝ) • averageScore (fun i : Fin n ↦ s.obs i ω) q := by
    rw [normalizedScore_eq_fin, finNormalizedScore, averageScore, smul_smul]
    have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
    have he : (Real.sqrt (n : ℝ))⁻¹ = Real.sqrt (n : ℝ) * (n : ℝ)⁻¹ := by
      field_simp
      exact (Real.sq_sqrt hn'.le).symm
    rw [he]
  rw [hq', normalizedScore_eq_averageScore, map_smul, ← smul_sub, ← smul_sub,
    sub_sub_eq_add_sub, add_sub_right_comm, norm_smul, norm_smul, mul_left_comm ε]
  exact mul_le_mul_of_nonneg_left hmv (norm_nonneg _)

end Asymptotics.TukeyLambdaRegular.Seam

end
