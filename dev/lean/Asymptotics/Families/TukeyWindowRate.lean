module

public import Asymptotics.Families.TukeyStrongWindow
public import Asymptotics.Families.TukeySeamInformation
public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-! # Joint root-n control of all Tukey maximizers

On a common strong concavity event, a large estimation error for any
maximizer forces a large normalized score at truth. The score central
limit theorem then bounds this probability without a measurable selection.

## Deviations

The strong window is assumed to hold with probability tending to one.
The conclusion controls all maximizers whenever they exist.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}

theorem normalizedScore_eq_averageScore (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) :
    normalizedScore s (gradient p) n ω =
      Real.sqrt (n : ℝ) • averageScore (fun i : Fin n ↦ s.obs i ω) p := by
  rw [normalizedScore_eq_fin, finNormalizedScore, averageScore, smul_smul]
  have he : (Real.sqrt (n : ℝ))⁻¹ = Real.sqrt (n : ℝ) * (n : ℝ)⁻¹ := by
    rcases eq_or_ne n 0 with rfl|hn
    · simp
    have hn' : 0 < (n : ℝ) := by positivity
    field_simp
    exact (Real.sq_sqrt hn'.le).symm
  rw [he]

variable [IsProbabilityMeasure P]

theorem strong_window_rate (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    {D : Set V} (hp : p ∈ D) (hc : Convex ℝ D) {K c : ℝ} (hc' : 0 < c)
    (hw : Tendsto (fun n ↦ P {ω | ¬ StrongWindow p D (K * logWindow n) c
      (fun i : Fin n ↦ s.obs i ω)}) atTop (𝓝 0)) :
    ∀ η : ℝ≥0∞, 0 < η → ∃ R : ℝ, 0 ≤ R ∧ ∀ᶠ n in atTop,
      P {ω | ∃ q, Maximizer D (fun i : Fin n ↦ s.obs i ω) q ∧
        R < Real.sqrt (n : ℝ) * ‖q-p‖} < η := by
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨B, hB, hscore⟩ := boundedInProbability_of_limit (score_clt hs hl s) (η / 2) hη'
  refine ⟨B / c, div_nonneg hB hc'.le, ?_⟩
  filter_upwards [hw.eventually (Iio_mem_nhds hη'), hscore] with n hbad ht
  let W (ω : Ω) := StrongWindow p D (K * logWindow n) c (fun i : Fin n ↦ s.obs i ω)
  let T := {ω | B < ‖normalizedScore s (gradient p) n ω‖}
  have hbad' : P {ω | ¬ W ω} < η / 2 := hbad
  refine ((measure_mono (t := {ω | ¬ W ω} ∪ T) ?_).trans (measure_union_le _ _)).trans_lt ?_
  · rintro ω ⟨q, hm, hq⟩
    by_cases h : W ω
    · right
      change B < ‖normalizedScore s (gradient p) n ω‖
      rw [normalizedScore_eq_averageScore, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
      apply lt_of_lt_of_le _ (mul_le_mul_of_nonneg_left (h.rate hp hc hm) (Real.sqrt_nonneg _))
      rw [mul_comm c, ← mul_assoc]
      exact (div_lt_iff₀ hc').mp hq
    · exact Or.inl h
  · simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hbad' ht

end Asymptotics.TukeyLambdaRegular.Seam
