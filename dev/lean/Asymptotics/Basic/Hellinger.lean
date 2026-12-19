module

public import Mathlib.MeasureTheory.Function.ConvergenceInMeasure
public import Mathlib.MeasureTheory.Function.L2Space
public import Mathlib.Analysis.SpecificLimits.Basic
import Mathlib.Analysis.Real.Sqrt

set_option linter.style.header false

/-!
# Affinity deficits of root likelihood ratios

For a square-integrable root likelihood ratio `R` under a probability
law, the squared error `∫ (R - 1)²` equals `∫ R² - 2 ∫ R + 1`. When the
second moment is at most one, affinity tending to one forces this error
to zero, and a subsequence of ratios tends to one almost everywhere.

## Deviations

Integrals vanishing in mean give pointwise convergence only along a
subsequence.
-/

public section

open Filter Topology MeasureTheory

namespace Asymptotics

variable {X : Type*} [MeasurableSpace X] {ν : Measure X}

/-- Nonnegative functions with vanishing integrals converge to zero
almost everywhere along a subsequence. -/
theorem zero_integral_limit_subseq (f : ℕ → X → ℝ)
    (hn : ∀ n x, 0 ≤ f n x) (hi : ∀ n, Integrable (f n) ν)
    (ht : Tendsto (fun n ↦ ∫ x, f n x ∂ν) atTop (𝓝 0)) :
    ∃ k : ℕ → ℕ, StrictMono k ∧
      ∀ᵐ x ∂ν, Tendsto (fun n ↦ f (k n) x) atTop (𝓝 0) := by
  have hm : TendstoInMeasure ν f atTop 0 := by
    apply tendstoInMeasure_of_tendsto_eLpNorm (p := 1) one_ne_zero
    have h := ENNReal.tendsto_ofReal ht
    rw [ENNReal.ofReal_zero] at h
    refine h.congr' (Eventually.of_forall fun n ↦ ?_)
    dsimp only
    rw [sub_zero, eLpNorm_one_eq_lintegral_eNorm (hi n).aestronglyMeasurable,
      ← ofReal_integral_norm_eq_lintegral_eNorm (hi n)]
    simp only [Real.norm_of_nonneg (hn _ _)]
  exact hm.exists_seq_tendsto_ae

/-- The squared error of a square-integrable root ratio. -/
theorem affinity_error [IsProbabilityMeasure ν] {R : X → ℝ}
    (hm : AEStronglyMeasurable R ν) (h2 : Integrable (fun x ↦ R x ^ 2) ν) :
    Integrable R ν ∧ Integrable (fun x ↦ (R x - 1) ^ 2) ν ∧
      (∫ x, (R x - 1) ^ 2 ∂ν) = (∫ x, R x ^ 2 ∂ν) - 2 * (∫ x, R x ∂ν) + 1 := by
  have hi : Integrable R ν :=
    ((memLp_two_iff_integrable_sq hm).mpr h2).integrable (by norm_num)
  have hd := hi.const_mul 2
  have hsub : Integrable (fun x ↦ R x ^ 2 - 2 * R x) ν := h2.sub hd
  have h1 : Integrable (fun _ : X ↦ (1 : ℝ)) ν := integrable_const 1
  simp_rw [sub_sq, mul_one, one_pow]
  refine ⟨hi, hsub.add h1, ?_⟩
  rw [integral_add hsub h1, integral_sub h2 hd, integral_const_mul, integral_const,
    probReal_univ, one_smul]

/-- Affinity tending to one gives root ratios tending to one almost
everywhere along a subsequence. -/
theorem affinity_subseq {R : ℕ → X → ℝ} (hi : ∀ n, Integrable (fun x ↦ (R n x - 1) ^ 2) ν)
    (hb : ∀ n, (∫ x, (R n x - 1) ^ 2 ∂ν) ≤ 2 * (1 - ∫ x, R n x ∂ν))
    (ha : ∀ n : ℕ, 1 - 1 / ((n : ℝ) + 1) < ∫ x, R n x ∂ν) :
    ∃ f : ℕ → ℕ, StrictMono f ∧ ∀ᵐ x ∂ν, Tendsto (fun n ↦ R (f n) x) atTop (𝓝 1) := by
  have hlim := (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).const_mul 2
  rw [mul_zero] at hlim
  obtain ⟨f, hf, h⟩ := zero_integral_limit_subseq (fun n x ↦ (R n x - 1) ^ 2)
    (fun _ _ ↦ sq_nonneg _) hi (tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      hlim (fun n ↦ integral_nonneg fun x ↦ sq_nonneg _)
      fun n ↦ (hb n).trans (by linarith only [ha n]))
  refine ⟨f, hf, h.mono fun x hx ↦ ?_⟩
  rw [tendsto_iff_dist_tendsto_zero]
  simpa only [Real.dist_eq, Real.sqrt_zero, Real.sqrt_sq_eq_abs] using hx.sqrt

end Asymptotics

end
