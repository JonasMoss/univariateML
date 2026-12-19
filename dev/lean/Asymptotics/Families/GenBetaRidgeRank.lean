module

public import Asymptotics.Families.GenBetaRidgeCompact

set_option linter.style.header false

/-! # Full rank of the two scores at bounded powers

Near zero the centered shape score is unbounded below, even at the gamma
endpoint. The rate score stays bounded on this same interval.

## Deviations

The exponential truth has unit rate.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge

/-- The rate and shape scores are linearly independent at every finite power. -/
theorem compact_rank {a u v : ℝ} (ha : 0 ≤ a)
    (h : ∀ᵐ y ∂expMeasure 1, u * (1 - y) + v * compactScore a y = 0) :
    u = 0 ∧ v = 0 := by
  let m := ∫ x, compactKernel a x ∂expMeasure 1
  let δ := min 1 (exp (-a - |m| - |u/v|))
  have hδ : 0 < δ := lt_min one_pos (exp_pos _)
  rw [expMeasure_eq_withDensity] at h
  have hm : Measurable (exponentialPDF 1) := (measurable_exponentialPDFReal 1).ennreal_ofReal
  obtain ⟨y, hy, he⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (isOpen_Ioo.measure_pos (μ := (volume : Measure ℝ)) (nonempty_Ioo.mpr hδ)).ne'
    (ae_restrict_of_ae ((ae_withDensity_iff (μ := volume) hm).mp h))
  have h0 := hy.1
  obtain ⟨h1, h2⟩ := lt_min_iff.mp hy.2
  specialize he (by
    rw [exponentialPDF_of_nonneg h0.le]
    exact (ENNReal.ofReal_pos.mpr (by positivity)).ne')
  have hv : v = 0 := by
    by_contra hv
    have hl := (abs_le.mp (compactKernel_lip ha (le_refl 0) h0)).2
    rw [sub_zero, abs_of_nonneg ha, show compactKernel 0 y = log y by simp [compactKernel]] at hl
    have hs : compactScore a y < -|u/v| := by
      change compactKernel a y - m < _
      linarith [(log_lt_iff_lt_exp h0).mpr h2, neg_le_abs m, mul_le_mul_of_nonneg_right h1.le ha]
    have he' : compactScore a y = -(u/v) * (1-y) := by
      field_simp
      linarith
    have hb : |compactScore a y| ≤ |u/v| := by
      rw [he', abs_mul, abs_neg, abs_of_pos (sub_pos.mpr h1)]
      exact mul_le_of_le_one_right (abs_nonneg _) (by linarith)
    exact hs.not_ge (abs_le.mp hb).1
  rw [hv, zero_mul, add_zero] at he
  exact ⟨(mul_eq_zero.mp he).resolve_right (sub_pos.mpr h1).ne', hv⟩

end Asymptotics.GenBetaRidge
end
