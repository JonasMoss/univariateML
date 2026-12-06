module

public import PaperLib.Probability.Cdf.Basic
public import PaperLib.Probability.Cdf.SublevelLimit
public import PaperLib.Statistics.Nonparametric.EmpiricalCdf
public import TauCeti.Probability.Distributions.Gaussian.Cdf

import PaperLib.Probability.Cdf.LatticeOscillation
import TauCeti.Probability.Distributions.Gaussian.Quantile

/-!
# Left-Censored Quantile Coverage, Kolmogorov Distance, and Pólya–Van der Vaart Convergence

This module develops left-censored cumulative distribution functions and exact finite-sample
Gaussian censored bootstrap coverage, the functional Kolmogorov supremum distance bridged to
`ProbabilityTheory.kolmogorovSmirnovDist`, quantitative quantile stability via
`ProbabilityTheory.quantileModulus`, Pólya's uniform convergence theorem in probability, and
Van der Vaart's and Janssen–Pauls' quantile convergence theorems:

1. **Sublevel CDF bridge and standard normal quantiles**: `ProbabilityTheory.isCdf_sublevelCdf`
   connecting `ProbabilityTheory.sublevelCdf` to `ProbabilityTheory.IsCdf`;
   `ProbabilityTheory.stdNormalQuantile` and `ProbabilityTheory.stdNormalUpperQuantile` bridged to
   `MeasureTheory.Measure.quantile (gaussianReal 0 1)` and `Real.erfInv` via `TauCeti`, together
   with two-sided inversion, strict monotonicity on `(0, 1)`, reflection symmetry, and median `0`.
2. **Left-censored CDFs and Gaussian censored bootstrap coverage**:
   `ProbabilityTheory.censoredCdf` and `ProbabilityTheory.censoredNormalCdf`, `IsCdf` closure,
   the threshold quantile formula `genInvCdf (censoredCdf F d) α = max (genInvCdf F α) d`,
   censored percentile interval reduction, and exact finite-sample coverage of the zero-censored
   Gaussian bootstrap percentile interval (`1 - α₁ - α₂` in the interior regime and `1 - α₁` at the
   boundary `θ₀ = 0`).
3. **Functional Kolmogorov distance, quantile stability modulus, and Pólya–quantile convergence**:
   `ProbabilityTheory.kolmogorovCdfDist` bridged to `ProbabilityTheory.kolmogorovSmirnovDist` via
   `ProbabilityTheory.kolmogorovCdfDist_cdf`, `ProbabilityTheory.quantileModulus` and
   `ProbabilityTheory.stdNormalQuantileModulus`, quantitative quantile stability, deterministic and
   stochastic Van der Vaart quantile convergence, Pólya's uniform theorem in probability, and
   Janssen–Pauls quantile convergence in probability.

## Main declarations

- `ProbabilityTheory.isCdf_sublevelCdf`, `ProbabilityTheory.stdNormalQuantile`,
  `ProbabilityTheory.stdNormalQuantile_eq_quantile`,
  `ProbabilityTheory.stdNormalQuantile_eq_erfInv`,
  `ProbabilityTheory.stdNormalUpperQuantile`.
- `ProbabilityTheory.censoredCdf`, `ProbabilityTheory.censoredNormalCdf`,
  `ProbabilityTheory.IsCdf.censoredCdf`, `ProbabilityTheory.IsCdf.genInvCdf_censoredCdf`,
  `ProbabilityTheory.IsCdf.mem_Icc_genInvCdf_censoredCdf_iff`,
  `ProbabilityTheory.gaussianReal_censored_bootstrap_coverage`,
  `ProbabilityTheory.gaussianReal_censored_bootstrap_coverage_of_pos`,
  `ProbabilityTheory.gaussianReal_censored_bootstrap_coverage_zero`.
- `ProbabilityTheory.kolmogorovCdfDist`, `ProbabilityTheory.kolmogorovCdfDist_cdf`,
  `ProbabilityTheory.quantileModulus`, `ProbabilityTheory.stdNormalQuantileModulus`,
  `ProbabilityTheory.IsCdf.quantileModulus_pos`,
  `ProbabilityTheory.IsCdf.abs_genInvCdf_sub_le_of_kolmogorovCdfDist_lt`,
  `ProbabilityTheory.IsCdf.tendsto_genInvCdf_of_tendsto_kolmogorovCdfDist`,
  `ProbabilityTheory.IsCdf.tendsto_prob_genInvCdf`,
  `ProbabilityTheory.tendstoInMeasure_kolmogorovCdfDist_of_pointwise`,
  `ProbabilityTheory.IsCdf.tendstoInMeasure_genInvCdf_of_pointwise`,
  `ProbabilityTheory.tendstoInMeasure_genInvCdf_stdNormalUpperQuantile_of_pointwise`.
-/

public section

open Filter MeasureTheory Set
open scoped NNReal Topology

namespace ProbabilityTheory

/-! ### Sublevel CDF bridge and standard normal quantiles -/

section SublevelAndStandardNormal

/-- On a probability space `(Ω, P)`, `ProbabilityTheory.sublevelCdf P Y` of an `AEMeasurable`
observable `Y : Ω → ℝ` satisfies `ProbabilityTheory.IsCdf`. -/
theorem isCdf_sublevelCdf {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {Y : Ω → ℝ} (hY : AEMeasurable Y P) :
    IsCdf (sublevelCdf P Y) := by
  rw [funext (sublevelCdf_eq_cdf_map hY)]
  exact isCdf_cdf (P.map Y)

/-- Standard normal lower quantile function `Φ⁻¹(α) := genInvCdf (cdf (gaussianReal 0 1)) α`. -/
noncomputable def stdNormalQuantile (α : ℝ) : ℝ :=
  genInvCdf (cdf (gaussianReal 0 1)) α

/-- Unfolding identity for `ProbabilityTheory.stdNormalQuantile` via `ProbabilityTheory.genInvCdf`.
-/
theorem stdNormalQuantile_def (α : ℝ) :
    stdNormalQuantile α = genInvCdf (cdf (gaussianReal 0 1)) α := by rfl

/-- `ProbabilityTheory.stdNormalQuantile` agrees everywhere with
`MeasureTheory.Measure.quantile (gaussianReal 0 1)`. -/
@[simp, grind =]
theorem stdNormalQuantile_eq_quantile (α : ℝ) :
    stdNormalQuantile α = (gaussianReal 0 1).quantile α := by
  rw [stdNormalQuantile_def, genInvCdf_cdf]

/-- Closed-form inverse-error-function representation of `ProbabilityTheory.stdNormalQuantile` on
`Set.Ioo 0 1`: `stdNormalQuantile α = √2 * Real.erfInv (2 * α - 1)`. -/
theorem stdNormalQuantile_eq_erfInv {α : ℝ} (hα : α ∈ Set.Ioo 0 1) :
    stdNormalQuantile α = √2 * Real.erfInv (2 * α - 1) := by
  rw [stdNormalQuantile_eq_quantile, TauCeti.Probability.quantile_gaussianReal_zero_one hα]

/-- Right-inversion of `cdf (gaussianReal 0 1)` by `ProbabilityTheory.stdNormalQuantile` on
`(0, 1)`. -/
theorem cdf_gaussianReal_stdNormalQuantile {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) :
    cdf (gaussianReal 0 1) (stdNormalQuantile α) = α := by
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [stdNormalQuantile_eq_quantile]
  exact Measure.cdf_quantile_of_noAtoms _ hα0 hα1

/-- Left-inversion of `cdf (gaussianReal 0 1)` by `ProbabilityTheory.stdNormalQuantile` on `ℝ`. -/
theorem stdNormalQuantile_cdf_gaussianReal (x : ℝ) :
    stdNormalQuantile (cdf (gaussianReal 0 1) x) = x := by
  rw [stdNormalQuantile_def]
  exact (isCdf_cdf (gaussianReal 0 1)).genInvCdf_apply_self_of_strictMono
    (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero) x

/-- `ProbabilityTheory.stdNormalQuantile` is strictly increasing on `Set.Ioo 0 1`. -/
theorem strictMonoOn_stdNormalQuantile : StrictMonoOn stdNormalQuantile (Set.Ioo 0 1) := by
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [funext stdNormalQuantile_eq_quantile]
  exact Measure.strictMonoOn_quantile_of_noAtoms _

/-- Reflection anti-symmetry `stdNormalQuantile (1 - α) = -stdNormalQuantile α` for `α ∈ (0, 1)`. -/
theorem stdNormalQuantile_one_sub {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) :
    stdNormalQuantile (1 - α) = -stdNormalQuantile α :=
  (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero).injective <| by
    rw [cdf_gaussianReal_stdNormalQuantile (sub_pos.mpr hα1) (sub_lt_self 1 hα0),
      TauCeti.Probability.cdf_gaussianReal_zero_one_neg,
      cdf_gaussianReal_stdNormalQuantile hα0 hα1]

/-- The standard normal median quantile `stdNormalQuantile (1 / 2)` vanishes. -/
theorem stdNormalQuantile_one_half : stdNormalQuantile (1 / 2) = 0 := by
  rw [← TauCeti.Probability.cdf_gaussianReal_self 0 one_ne_zero,
    stdNormalQuantile_cdf_gaussianReal]

/-- Simp-normal median evaluation `stdNormalQuantile 2⁻¹ = 0` (also simplifying
`stdNormalQuantile (1 / 2)` via `one_div`). -/
@[simp high, grind =]
theorem stdNormalQuantile_inv_two : stdNormalQuantile 2⁻¹ = 0 := by
  rw [← one_div, stdNormalQuantile_one_half]

private lemma stdNormalQuantile_pos_of_one_half_lt {α : ℝ} (hα : 1 / 2 < α) (hα1 : α < 1) :
    0 < stdNormalQuantile α := by
  rw [← stdNormalQuantile_one_half]
  exact strictMonoOn_stdNormalQuantile ⟨by norm_num, by norm_num⟩ ⟨by linarith, hα1⟩ hα

/-- Standard normal upper critical value `z_α := stdNormalQuantile (1 - α)`. -/
noncomputable def stdNormalUpperQuantile (α : ℝ) : ℝ :=
  stdNormalQuantile (1 - α)

/-- Unfolding equation for `ProbabilityTheory.stdNormalUpperQuantile`. -/
@[simp, grind =]
theorem stdNormalUpperQuantile_apply (α : ℝ) :
    stdNormalUpperQuantile α = stdNormalQuantile (1 - α) := by rfl

/-- Evaluating `cdf (gaussianReal 0 1)` at `stdNormalUpperQuantile α` yields `1 - α` for
`α ∈ (0, 1)`. -/
theorem cdf_gaussianReal_stdNormalUpperQuantile {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) :
    cdf (gaussianReal 0 1) (stdNormalUpperQuantile α) = 1 - α := by
  rw [stdNormalUpperQuantile_apply]
  exact cdf_gaussianReal_stdNormalQuantile (sub_pos.mpr hα1) (sub_lt_self 1 hα0)

end SublevelAndStandardNormal

/-! ### Left-censored CDFs and Gaussian censored bootstrap coverage -/

section CensoredCdfAndCoverage

/-- Left-censored cumulative distribution function `x ↦ if x < c then 0 else F x` at threshold
`c : ℝ`. -/
noncomputable def censoredCdf (F : ℝ → ℝ) (c x : ℝ) : ℝ :=
  if x < c then 0 else F x

/-- Function-level unfolding of `ProbabilityTheory.censoredCdf` at `(F, c)`. -/
theorem censoredCdf_def (F : ℝ → ℝ) (c : ℝ) :
    censoredCdf F c = fun x ↦ if x < c then 0 else F x := by rfl

/-- Pointwise evaluation of `ProbabilityTheory.censoredCdf F c` at `x : ℝ`. -/
@[simp, grind =]
theorem censoredCdf_apply (F : ℝ → ℝ) (c x : ℝ) :
    censoredCdf F c x = if x < c then 0 else F x := by rfl

/-- Below the censoring threshold (`x < c`), `censoredCdf F c x` vanishes. -/
theorem censoredCdf_of_lt (F : ℝ → ℝ) {c x : ℝ} (h : x < c) : censoredCdf F c x = 0 := by
  rw [censoredCdf_apply, ite_eq_left h]

/-- At or above the censoring threshold (`c ≤ x`), `censoredCdf F c x` equals `F x`. -/
theorem censoredCdf_of_le (F : ℝ → ℝ) {c x : ℝ} (h : c ≤ x) : censoredCdf F c x = F x := by
  rw [censoredCdf_apply, ite_eq_right (not_lt.mpr h)]

/-- Left-censored standard normal cumulative distribution function at threshold `c : ℝ`. -/
noncomputable def censoredNormalCdf (c x : ℝ) : ℝ :=
  censoredCdf (cdf (gaussianReal 0 1)) c x

/-- Function-level unfolding of `ProbabilityTheory.censoredNormalCdf` at threshold `c`. -/
theorem censoredNormalCdf_def (c : ℝ) :
    censoredNormalCdf c = censoredCdf (cdf (gaussianReal 0 1)) c := by rfl

/-- Pointwise evaluation of `ProbabilityTheory.censoredNormalCdf c` at `x : ℝ`. -/
@[simp, grind =]
theorem censoredNormalCdf_apply (c x : ℝ) :
    censoredNormalCdf c x = censoredCdf (cdf (gaussianReal 0 1)) c x := by rfl

/-- Left-censoring at any real threshold `c` preserves `ProbabilityTheory.IsCdf`. -/
theorem IsCdf.censoredCdf {F : ℝ → ℝ} (hF : IsCdf F) (c : ℝ) :
    IsCdf (ProbabilityTheory.censoredCdf F c) := by
  refine isCdf_iff.mpr ⟨fun x y hxy ↦ ?_, fun x ↦ ?_, ?_, ?_⟩
  · by_cases hcx : c ≤ x
    · rw [censoredCdf_of_le F hcx, censoredCdf_of_le F (hcx.trans hxy)]
      exact hF.monotone hxy
    · rw [censoredCdf_of_lt F (not_le.mp hcx)]
      by_cases hcy : c ≤ y
      · rw [censoredCdf_of_le F hcy]
        exact hF.nonneg y
      · rw [censoredCdf_of_lt F (not_le.mp hcy)]
  · by_cases hcx : c ≤ x
    · exact (hF.continuousWithinAt_Ici x).congr
        (fun y hy ↦ censoredCdf_of_le F (hcx.trans hy)) (censoredCdf_of_le F hcx)
    · exact continuousWithinAt_const.congr_of_eventuallyEq
        (Filter.Eventually.mono (nhdsWithin_le_nhds (Iio_mem_nhds (not_le.mp hcx))) fun y hy ↦
          censoredCdf_of_lt F hy) (censoredCdf_of_lt F (not_le.mp hcx))
  · exact tendsto_const_nhds.congr'
      ((eventually_lt_atBot c).mono fun x hx ↦ (censoredCdf_of_lt F hx).symm)
  · exact hF.tendsto_atTop.congr'
      ((eventually_ge_atTop c).mono fun x hx ↦ (censoredCdf_of_le F hx).symm)

/-- Typeclass instance witnessing that `ProbabilityTheory.censoredCdf F c` satisfies
`ProbabilityTheory.IsCdf` whenever `F` does. -/
instance instIsCdfCensoredCdf {F : ℝ → ℝ} [hF : IsCdf F] (c : ℝ) :
    IsCdf (censoredCdf F c) :=
  hF.censoredCdf c

/-- For every threshold `c : ℝ`, `ProbabilityTheory.censoredNormalCdf c` satisfies
`ProbabilityTheory.IsCdf`. -/
theorem isCdf_censoredNormalCdf (c : ℝ) : IsCdf (censoredNormalCdf c) := by
  rw [censoredNormalCdf_def]
  infer_instance

/-- Left-censored quantile equivariance: for any cumulative distribution function `F`, threshold
`d : ℝ`, and level `α ∈ (0, 1)`, `genInvCdf (censoredCdf F d) α = max (genInvCdf F α) d`. -/
theorem IsCdf.genInvCdf_censoredCdf {F : ℝ → ℝ} (hF : IsCdf F) (d : ℝ) {α : ℝ}
    (hα0 : 0 < α) (hα1 : α < 1) :
    genInvCdf (ProbabilityTheory.censoredCdf F d) α = max (genInvCdf F α) d := by
  refine eq_of_forall_ge_iff fun x ↦ ?_
  rw [(hF.censoredCdf d).genInvCdf_le_iff hα0 hα1, max_le_iff, hF.genInvCdf_le_iff hα0 hα1]
  by_cases hdx : d ≤ x
  · simp [not_lt.mpr hdx, hdx]
  · simp [not_le.mp hdx, hdx, hα0.not_ge]

/-- Censored percentile interval reduction: for `d ≤ θ₀`, `d ≤ θHat`, `σ₀ > 0`, `n > 0`,
`α₁ ∈ (0, 1)`, `1 - α₂ ∈ (0, 1)`, and `0 ≤ genInvCdf H (1 - α₂)`, membership of `θ₀` in the
`[α₁, 1 - α₂]` quantile interval of `censoredCdf (x ↦ H (√n * (x - θHat) / σ₀)) d` is equivalent to
`genInvCdf H α₁ ≤ √n * (θ₀ - θHat) / σ₀ ≤ genInvCdf H (1 - α₂)`. -/
theorem IsCdf.mem_Icc_genInvCdf_censoredCdf_iff {H : ℝ → ℝ} (hH : IsCdf H)
    {d θ₀ θHat : ℝ} (hd : d ≤ θ₀) (hd_hat : d ≤ θHat) {σ₀ n : ℝ} (hσ₀ : 0 < σ₀) (hn : 0 < n)
    {α₁ α₂ : ℝ} (hα₁0 : 0 < α₁) (hα₁1 : α₁ < 1) (hα₂0 : 0 < 1 - α₂) (hα₂1 : 1 - α₂ < 1)
    (hq₂ : 0 ≤ genInvCdf H (1 - α₂)) :
    θ₀ ∈ Icc
      (genInvCdf (ProbabilityTheory.censoredCdf (fun x ↦ H (√n * (x - θHat) / σ₀)) d) α₁)
      (genInvCdf (ProbabilityTheory.censoredCdf (fun x ↦ H (√n * (x - θHat) / σ₀)) d) (1 - α₂)) ↔
      genInvCdf H α₁ ≤ √n * (θ₀ - θHat) / σ₀ ∧ √n * (θ₀ - θHat) / σ₀ ≤ genInvCdf H (1 - α₂) := by
  have hsqrt : 0 < √n := Real.sqrt_pos.mpr hn
  have hscale : 0 < σ₀ / √n := div_pos hσ₀ hsqrt
  have hG_eq : (fun x ↦ H (√n * (x - θHat) / σ₀)) = fun x ↦ H ((x - θHat) / (σ₀ / √n)) := by
    ext x; congr 1; rw [div_div_eq_mul_div, mul_comm]
  have hmax : max (σ₀ / √n * genInvCdf H (1 - α₂) + θHat) d =
      σ₀ / √n * genInvCdf H (1 - α₂) + θHat :=
    max_eq_left (by linarith [mul_nonneg hscale.le hq₂])
  rw [Set.mem_Icc, hG_eq, (hH.comp_sub_div θHat hscale).genInvCdf_censoredCdf d hα₁0 hα₁1,
    hH.genInvCdf_comp_sub_div θHat hscale hα₁0 hα₁1,
    (hH.comp_sub_div θHat hscale).genInvCdf_censoredCdf d hα₂0 hα₂1,
    hH.genInvCdf_comp_sub_div θHat hscale hα₂0 hα₂1, hmax, max_le_iff, and_iff_left hd,
    div_mul_eq_mul_div, div_mul_eq_mul_div, ← le_sub_iff_add_le, ← sub_le_iff_le_add,
    div_le_iff₀ hsqrt, le_div_iff₀ hσ₀, le_div_iff₀ hsqrt, div_le_iff₀ hσ₀]
  exact and_congr ⟨fun h ↦ by linarith, fun h ↦ by linarith⟩
    ⟨fun h ↦ by linarith, fun h ↦ by linarith⟩

/-- Exact finite-sample Gaussian censored bootstrap coverage: for `θ₀ ≥ 0`, `n > 0`, and
`α₁, α₂ ∈ (0, 1 / 2)`, under `gaussianReal 0 1` the coverage probability of the `[α₁, 1 - α₂]`
zero-censored Gaussian bootstrap percentile interval centered at `max (θ₀ + z / √n) 0` equals
`1 - α₁ - α₂` if `stdNormalQuantile (1 - α₂) < √n * θ₀`, and `1 - α₁` otherwise. -/
theorem gaussianReal_censored_bootstrap_coverage {θ₀ n : ℝ} (hθ₀ : 0 ≤ θ₀) (hn : 0 < n)
    {α₁ α₂ : ℝ} (hα₁0 : 0 < α₁) (hα₁1 : α₁ < 1 / 2) (hα₂0 : 0 < α₂) (hα₂1 : α₂ < 1 / 2) :
    (gaussianReal 0 1).real {z : ℝ | θ₀ ∈ Icc
      (genInvCdf (censoredCdf (fun x ↦
        cdf (gaussianReal 0 1) (√n * (x - max (θ₀ + z / √n) 0))) 0) α₁)
      (genInvCdf (censoredCdf (fun x ↦
        cdf (gaussianReal 0 1) (√n * (x - max (θ₀ + z / √n) 0))) 0) (1 - α₂))} =
      if stdNormalQuantile (1 - α₂) < √n * θ₀ then 1 - α₁ - α₂ else 1 - α₁ := by
  have hsqrt : 0 < √n := Real.sqrt_pos.mpr hn
  have hq₂_pos := stdNormalQuantile_pos_of_one_half_lt (by linarith) (by linarith : 1 - α₂ < 1)
  have hq₁_pos := stdNormalQuantile_pos_of_one_half_lt (by linarith) (by linarith : 1 - α₁ < 1)
  have hq_le := (strictMonoOn_stdNormalQuantile ⟨hα₂0, by linarith⟩ ⟨by linarith, by linarith⟩
    (by linarith : α₂ < 1 - α₁)).le
  have h_event : {z : ℝ | θ₀ ∈ Icc
      (genInvCdf (censoredCdf (fun x ↦
        cdf (gaussianReal 0 1) (√n * (x - max (θ₀ + z / √n) 0))) 0) α₁)
      (genInvCdf (censoredCdf (fun x ↦
        cdf (gaussianReal 0 1) (√n * (x - max (θ₀ + z / √n) 0))) 0) (1 - α₂))} =
      {z : ℝ | stdNormalQuantile α₂ ≤ max z (-√n * θ₀) ∧ z ≤ stdNormalQuantile (1 - α₁)} := by
    ext z
    simp only [mem_ofPred_eq]
    have h_iff := (isCdf_cdf (gaussianReal 0 1)).mem_Icc_genInvCdf_censoredCdf_iff hθ₀
      (le_max_right (θ₀ + z / √n) 0) zero_lt_one hn hα₁0 (by linarith) (by linarith) (by linarith)
      (stdNormalQuantile_def (1 - α₂) ▸ hq₂_pos.le)
    simp only [div_one] at h_iff
    rw [h_iff]
    have h_stat : √n * (θ₀ - max (θ₀ + z / √n) 0) = -max z (-√n * θ₀) := by
      rcases le_total (θ₀ + z / √n) 0 with hle | hge
      · rw [max_eq_right hle, max_eq_right (by
          linarith [(div_le_iff₀ hsqrt).mp (by linarith : z / √n ≤ -θ₀)])]
        ring
      · rw [max_eq_left hge, max_eq_left (by
          linarith [(le_div_iff₀ hsqrt).mp (by linarith : -θ₀ ≤ z / √n)])]
        field_simp [hsqrt.ne']
        ring
    have h_q1 : stdNormalQuantile α₁ = -stdNormalQuantile (1 - α₁) := by
      rw [stdNormalQuantile_one_sub hα₁0 (by linarith), neg_neg]
    rw [h_stat, ← stdNormalQuantile_def, ← stdNormalQuantile_def,
      stdNormalQuantile_one_sub hα₂0 (by linarith), h_q1, neg_le_neg_iff, max_le_iff,
      and_iff_left (by nlinarith : -√n * θ₀ ≤ stdNormalQuantile (1 - α₁)), neg_le_neg_iff,
      and_comm]
  rw [h_event]
  split_ifs with h_case
  · have h_neg_lt : -√n * θ₀ < stdNormalQuantile α₂ := by
      rw [stdNormalQuantile_one_sub hα₂0 (by linarith)] at h_case; linarith
    have h_set_eq : {z : ℝ | stdNormalQuantile α₂ ≤ max z (-√n * θ₀) ∧
        z ≤ stdNormalQuantile (1 - α₁)} =
        Icc (stdNormalQuantile α₂) (stdNormalQuantile (1 - α₁)) := by
      ext z
      simp only [mem_ofPred_eq, Set.mem_Icc, le_max_iff, not_le.mpr h_neg_lt, or_false]
    rw [h_set_eq, TauCeti.Probability.measureReal_gaussianReal_eq_cdf_zero_one 0 one_ne_zero hq_le
      Ioo_subset_Icc_self Subset.rfl]
    simp only [NNReal.coe_one, Real.sqrt_one, sub_zero, div_one]
    rw [cdf_gaussianReal_stdNormalQuantile (by linarith) (by linarith),
      cdf_gaussianReal_stdNormalQuantile hα₂0 (by linarith)]
  · rw [stdNormalQuantile_one_sub hα₂0 (by linarith)] at h_case
    have h_set_eq : {z : ℝ | stdNormalQuantile α₂ ≤ max z (-√n * θ₀) ∧
        z ≤ stdNormalQuantile (1 - α₁)} = Iic (stdNormalQuantile (1 - α₁)) := by
      ext z
      exact ⟨fun h ↦ h.2, fun h ↦ ⟨le_max_of_le_right (by linarith), h⟩⟩
    rw [h_set_eq, ← cdf_eq_real, cdf_gaussianReal_stdNormalQuantile (by linarith) (by linarith)]

/-- Interior-regime Gaussian censored bootstrap coverage: when
`stdNormalQuantile (1 - α₂) < √n * θ₀`, coverage equals `1 - α₁ - α₂`. -/
theorem gaussianReal_censored_bootstrap_coverage_of_pos {θ₀ n : ℝ} (hn : 0 < n) {α₁ α₂ : ℝ}
    (hα₁0 : 0 < α₁) (hα₁1 : α₁ < 1 / 2) (hα₂0 : 0 < α₂) (hα₂1 : α₂ < 1 / 2)
    (h_int : stdNormalQuantile (1 - α₂) < √n * θ₀) :
    (gaussianReal 0 1).real {z : ℝ | θ₀ ∈ Icc
      (genInvCdf (censoredCdf (fun x ↦
        cdf (gaussianReal 0 1) (√n * (x - max (θ₀ + z / √n) 0))) 0) α₁)
      (genInvCdf (censoredCdf (fun x ↦
        cdf (gaussianReal 0 1) (√n * (x - max (θ₀ + z / √n) 0))) 0) (1 - α₂))} =
      1 - α₁ - α₂ := by
  have hq₂ := stdNormalQuantile_pos_of_one_half_lt (by linarith : 1 / 2 < 1 - α₂) (by linarith)
  have hθ₀ : 0 ≤ θ₀ := nonneg_of_mul_nonneg_right (hq₂.trans h_int).le (Real.sqrt_pos.mpr hn)
  rw [gaussianReal_censored_bootstrap_coverage hθ₀ hn hα₁0 hα₁1 hα₂0 hα₂1, ite_eq_left h_int]

/-- Boundary Gaussian censored bootstrap overcoverage: at `θ₀ = 0`, coverage equals `1 - α₁`
rather than `1 - α₁ - α₂`. -/
theorem gaussianReal_censored_bootstrap_coverage_zero {n : ℝ} (hn : 0 < n) {α₁ α₂ : ℝ}
    (hα₁0 : 0 < α₁) (hα₁1 : α₁ < 1 / 2) (hα₂0 : 0 < α₂) (hα₂1 : α₂ < 1 / 2) :
    (gaussianReal 0 1).real {z : ℝ | (0 : ℝ) ∈ Icc
      (genInvCdf (censoredCdf (fun x ↦ cdf (gaussianReal 0 1) (√n * (x - max (z / √n) 0))) 0) α₁)
      (genInvCdf (censoredCdf (fun x ↦ cdf (gaussianReal 0 1) (√n * (x - max (z / √n) 0))) 0)
        (1 - α₂))} = 1 - α₁ := by
  have hq₂ := stdNormalQuantile_pos_of_one_half_lt (by linarith : 1 / 2 < 1 - α₂) (by linarith)
  have hc := gaussianReal_censored_bootstrap_coverage (θ₀ := 0) le_rfl hn hα₁0 hα₁1 hα₂0 hα₂1
  simpa only [zero_add, mul_zero, ite_eq_right (not_lt_of_gt hq₂)] using hc

end CensoredCdfAndCoverage

/-! ### Kolmogorov functional distance, quantile stability modulus, and Pólya–quantile limits -/

section KolmogorovAndQuantileConvergence

/-- Functional Kolmogorov supremum distance `sSup (Set.range fun x : ℝ ↦ |F x - G x|)` between
two functions `F, G : ℝ → ℝ`. -/
noncomputable def kolmogorovCdfDist (F G : ℝ → ℝ) : ℝ :=
  sSup (Set.range fun x : ℝ ↦ |F x - G x|)

/-- Unfolding identity for `ProbabilityTheory.kolmogorovCdfDist`. -/
theorem kolmogorovCdfDist_def (F G : ℝ → ℝ) :
    kolmogorovCdfDist F G = sSup (Set.range fun x : ℝ ↦ |F x - G x|) := by rfl

private lemma kolmogorovCdfDist_nonneg (F G : ℝ → ℝ) : 0 ≤ kolmogorovCdfDist F G := by
  rw [kolmogorovCdfDist_def]
  exact Real.sSup_nonneg (by rintro _ ⟨x, rfl⟩; exact abs_nonneg _)

/-- `ProbabilityTheory.kolmogorovCdfDist` vanishes on identical functions. -/
@[simp]
theorem kolmogorovCdfDist_self (F : ℝ → ℝ) : kolmogorovCdfDist F F = 0 := by
  rw [kolmogorovCdfDist_def]
  simp [Set.range_const]

/-- Symmetry of `ProbabilityTheory.kolmogorovCdfDist`. -/
theorem kolmogorovCdfDist_comm (F G : ℝ → ℝ) :
    kolmogorovCdfDist F G = kolmogorovCdfDist G F := by
  simp_rw [kolmogorovCdfDist_def, abs_sub_comm]

/-- Invariance of `ProbabilityTheory.kolmogorovCdfDist` under simultaneous vertical translation. -/
@[simp]
theorem kolmogorovCdfDist_add_const (F G : ℝ → ℝ) (c : ℝ) :
    kolmogorovCdfDist (fun x ↦ F x + c) (fun x ↦ G x + c) = kolmogorovCdfDist F G := by
  simp_rw [kolmogorovCdfDist_def, add_sub_add_right_eq_sub]

/-- For any `F, G : ℝ → ℝ` valued in `Set.Icc 0 1`, `Set.range (fun x ↦ |F x - G x|)` is bounded
above. -/
theorem bddAbove_range_abs_sub_of_Icc {F G : ℝ → ℝ} (hF : ∀ x, F x ∈ Set.Icc (0 : ℝ) 1)
    (hG : ∀ x, G x ∈ Set.Icc (0 : ℝ) 1) :
    BddAbove (Set.range fun x : ℝ ↦ |F x - G x|) :=
  ⟨1, by
    rintro _ ⟨x, rfl⟩
    exact abs_sub_le_iff.mpr
      ⟨by linarith [(hF x).2, (hG x).1], by linarith [(hG x).2, (hF x).1]⟩⟩

/-- When `Set.range (fun y ↦ |F y - G y|)` is bounded above, every pointwise discrepancy
`|F x - G x|` is at most `kolmogorovCdfDist F G`. -/
theorem abs_sub_le_kolmogorovCdfDist {F G : ℝ → ℝ}
    (hbdd : BddAbove (Set.range fun y : ℝ ↦ |F y - G y|)) (x : ℝ) :
    |F x - G x| ≤ kolmogorovCdfDist F G := by
  rw [kolmogorovCdfDist_def]
  exact le_csSup hbdd ⟨x, rfl⟩

/-- Least-upper-bound characterization of `ProbabilityTheory.kolmogorovCdfDist` when
`Set.range (fun x ↦ |F x - G x|)` is bounded above. -/
theorem kolmogorovCdfDist_le_iff {F G : ℝ → ℝ} {c : ℝ}
    (hbdd : BddAbove (Set.range fun x : ℝ ↦ |F x - G x|)) :
    kolmogorovCdfDist F G ≤ c ↔ ∀ x : ℝ, |F x - G x| ≤ c := by
  refine ⟨fun h x ↦ (abs_sub_le_kolmogorovCdfDist hbdd x).trans h, fun h ↦ ?_⟩
  rw [kolmogorovCdfDist_def]
  exact csSup_le (Set.range_nonempty _) (by rintro _ ⟨x, rfl⟩; exact h x)

/-- On measure cumulative distribution functions `cdf μ` and `cdf ν`,
`ProbabilityTheory.kolmogorovCdfDist` coincides with `ProbabilityTheory.kolmogorovSmirnovDist`. -/
@[simp, grind =]
theorem kolmogorovCdfDist_cdf (μ ν : Measure ℝ) :
    kolmogorovCdfDist (cdf μ) (cdf ν) = kolmogorovSmirnovDist μ ν := by
  rw [kolmogorovCdfDist_def, kolmogorovSmirnovDist_def]

/-- Quantile stability modulus `min (α - G (genInvCdf G α - ε)) (G (genInvCdf G α + ε) - α)` of
`G : ℝ → ℝ` at level `α` and radius `ε`. -/
noncomputable def quantileModulus (G : ℝ → ℝ) (α ε : ℝ) : ℝ :=
  min (α - G (genInvCdf G α - ε)) (G (genInvCdf G α + ε) - α)

/-- Function-level unfolding of `ProbabilityTheory.quantileModulus`. -/
theorem quantileModulus_def (G : ℝ → ℝ) :
    quantileModulus G =
      fun α ε ↦ min (α - G (genInvCdf G α - ε)) (G (genInvCdf G α + ε) - α) := by rfl

/-- Pointwise evaluation of `ProbabilityTheory.quantileModulus G` at level `α` and radius `ε`. -/
@[simp, grind =]
theorem quantileModulus_apply (G : ℝ → ℝ) (α ε : ℝ) :
    quantileModulus G α ε = min (α - G (genInvCdf G α - ε)) (G (genInvCdf G α + ε) - α) := by rfl

/-- Standard normal quantile stability modulus `quantileModulus (cdf (gaussianReal 0 1)) α ε`. -/
noncomputable def stdNormalQuantileModulus (α ε : ℝ) : ℝ :=
  quantileModulus (cdf (gaussianReal 0 1)) α ε

/-- Unfolding identity for `ProbabilityTheory.stdNormalQuantileModulus`. -/
theorem stdNormalQuantileModulus_def (α ε : ℝ) :
    stdNormalQuantileModulus α ε = quantileModulus (cdf (gaussianReal 0 1)) α ε := by rfl

/-- For a continuous strictly increasing cumulative distribution function `G`, `α ∈ (0, 1)`, and
`ε > 0`, `quantileModulus G α ε` is strictly positive. -/
theorem IsCdf.quantileModulus_pos {G : ℝ → ℝ} (hG : IsCdf G) (hG_cont : Continuous G)
    (hG_strict : StrictMono G) {α ε : ℝ} (hα0 : 0 < α) (hα1 : α < 1) (hε : 0 < ε) :
    0 < quantileModulus G α ε := by
  rw [quantileModulus_apply]
  have hq : G (genInvCdf G α) = α := hG.apply_genInvCdf hG_cont hα0 hα1
  have h1 := hG_strict (sub_lt_self (genInvCdf G α) hε)
  have h2 := hG_strict (lt_add_of_pos_right (genInvCdf G α) hε)
  exact lt_min (by linarith) (by linarith)

/-- For `α ∈ (0, 1)` and `ε > 0`, `stdNormalQuantileModulus α ε` is strictly positive. -/
theorem stdNormalQuantileModulus_pos {α ε : ℝ} (hα0 : 0 < α) (hα1 : α < 1) (hε : 0 < ε) :
    0 < stdNormalQuantileModulus α ε := by
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [stdNormalQuantileModulus_def]
  exact (isCdf_cdf (gaussianReal 0 1)).quantileModulus_pos
    (Measure.continuous_cdf_of_noAtoms _)
    (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero) hα0 hα1 hε

/-- Quantitative quantile stability: for cumulative distribution functions `F, G : ℝ → ℝ` and
`0 < α`, `kolmogorovCdfDist F G < quantileModulus G α ε` implies
`|genInvCdf F α - genInvCdf G α| ≤ ε`. -/
theorem IsCdf.abs_genInvCdf_sub_le_of_kolmogorovCdfDist_lt {F G : ℝ → ℝ} (hF : IsCdf F)
    (hG : IsCdf G) {α ε : ℝ} (hα0 : 0 < α)
    (h_dist : kolmogorovCdfDist F G < quantileModulus G α ε) :
    |genInvCdf F α - genInvCdf G α| ≤ ε := by
  let q := genInvCdf G α
  have hbdd := bddAbove_range_abs_sub_of_Icc hF.mem_Icc hG.mem_Icc
  have h_lt (x : ℝ) : |F x - G x| < quantileModulus G α ε :=
    (abs_sub_le_kolmogorovCdfDist hbdd x).trans_lt h_dist
  have h_up_mem : q + ε ∈ {x : ℝ | α ≤ F x} := by
    rw [mem_ofPred_eq]
    have h1 := (abs_lt.mp (h_lt (q + ε))).1
    rw [quantileModulus_apply] at h1
    linarith [min_le_right (α - G (q - ε)) (G (q + ε) - α)]
  have h_up : genInvCdf F α ≤ q + ε := hF.genInvCdf_le_of_le hα0 h_up_mem
  have h_low : q - ε ≤ genInvCdf F α := by
    rw [genInvCdf_apply]
    refine le_csInf ⟨q + ε, h_up_mem⟩ fun x hx ↦ ?_
    by_contra! hlt
    have h_mono := hG.monotone hlt.le
    have hFx : α ≤ F x := hx
    have h2 := (abs_lt.mp (h_lt x)).2
    rw [quantileModulus_apply] at h2
    linarith [min_le_left (α - G (q - ε)) (G (q + ε) - α)]
  exact abs_sub_le_iff.mpr ⟨by linarith, by linarith⟩

/-- Standard normal specialization of quantitative quantile stability: if `F` is a cumulative
distribution function, `0 < α`, and
`kolmogorovCdfDist F (cdf (gaussianReal 0 1)) < stdNormalQuantileModulus α ε`, then
`|genInvCdf F α - stdNormalQuantile α| ≤ ε`. -/
theorem IsCdf.abs_genInvCdf_sub_stdNormalQuantile_le {F : ℝ → ℝ} (hF : IsCdf F)
    {α ε : ℝ} (hα0 : 0 < α)
    (h_dist : kolmogorovCdfDist F (cdf (gaussianReal 0 1)) < stdNormalQuantileModulus α ε) :
    |genInvCdf F α - stdNormalQuantile α| ≤ ε := by
  rw [stdNormalQuantile_def]
  rw [stdNormalQuantileModulus_def] at h_dist
  exact hF.abs_genInvCdf_sub_le_of_kolmogorovCdfDist_lt (isCdf_cdf (gaussianReal 0 1)) hα0 h_dist

/-- Deterministic Van der Vaart quantile convergence: if `G` is a continuous strictly increasing
cumulative distribution function and `kolmogorovCdfDist (F i) G → 0` along `l`, then
`genInvCdf (F i) α → genInvCdf G α` along `l` for every `α ∈ (0, 1)`. -/
theorem IsCdf.tendsto_genInvCdf_of_tendsto_kolmogorovCdfDist {ι : Type*} {l : Filter ι}
    {G : ℝ → ℝ} (hG : IsCdf G) (hG_cont : Continuous G) (hG_strict : StrictMono G)
    {F : ι → ℝ → ℝ} (hF : ∀ i, IsCdf (F i))
    (h_dist : Tendsto (fun i ↦ kolmogorovCdfDist (F i) G) l (𝓝 0))
    {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) :
    Tendsto (fun i ↦ genInvCdf (F i) α) l (𝓝 (genInvCdf G α)) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [h_dist.eventually
    (gt_mem_nhds (hG.quantileModulus_pos hG_cont hG_strict hα0 hα1 (half_pos hε)))] with i hi
  rw [Real.dist_eq]
  exact ((hF i).abs_genInvCdf_sub_le_of_kolmogorovCdfDist_lt hG hα0 hi).trans_lt (half_lt_self hε)

/-- Standard normal deterministic Van der Vaart quantile convergence along a filter `l`. -/
theorem tendsto_genInvCdf_stdNormal_of_tendsto_kolmogorovCdfDist {ι : Type*} {l : Filter ι}
    {F : ι → ℝ → ℝ} (hF : ∀ i, IsCdf (F i))
    (h_dist : Tendsto (fun i ↦ kolmogorovCdfDist (F i) (cdf (gaussianReal 0 1))) l (𝓝 0))
    {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) :
    Tendsto (fun i ↦ genInvCdf (F i) α) l (𝓝 (stdNormalQuantile α)) := by
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [stdNormalQuantile_def]
  exact (isCdf_cdf (gaussianReal 0 1)).tendsto_genInvCdf_of_tendsto_kolmogorovCdfDist
    (Measure.continuous_cdf_of_noAtoms _)
    (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero) hF h_dist hα0 hα1

/-- Stochastic Van der Vaart quantile convergence under varying finite measures `(P i)`: if `G` is
a continuous strictly increasing cumulative distribution function and
`(P i).real {ω | δ < kolmogorovCdfDist (F i ω) G} → 0` for every `δ > 0`, then
`(P i).real {ω | ε < |genInvCdf (F i ω) α - genInvCdf G α|} → 0` for all `α ∈ (0, 1)` and
`ε > 0`. -/
theorem IsCdf.tendsto_prob_genInvCdf {Ω ι : Type*} [MeasurableSpace Ω] {l : Filter ι}
    {G : ℝ → ℝ} (hG : IsCdf G) (hG_cont : Continuous G) (hG_strict : StrictMono G)
    (P : ι → Measure Ω) [∀ i, IsFiniteMeasure (P i)] {F : ι → Ω → ℝ → ℝ}
    (hF : ∀ i ω, IsCdf (F i ω))
    (h_dist : ∀ δ : ℝ, 0 < δ →
      Tendsto (fun i ↦ (P i).real {ω | δ < kolmogorovCdfDist (F i ω) G}) l (𝓝 0))
    {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun i ↦ (P i).real {ω | ε < |genInvCdf (F i ω) α - genInvCdf G α|}) l (𝓝 0) := by
  have hmod : 0 < quantileModulus G α ε :=
    hG.quantileModulus_pos hG_cont hG_strict hα0 hα1 hε
  refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun i ↦ measureReal_mono fun ω hω ↦ ?_)
    (h_dist _ (half_pos hmod))
  simp only [mem_ofPred_eq] at hω ⊢
  by_contra! hle
  linarith [(hF i ω).abs_genInvCdf_sub_le_of_kolmogorovCdfDist_lt hG hα0
    (hle.trans_lt (half_lt_self hmod))]

/-- Standard normal stochastic Van der Vaart quantile convergence under varying finite measures
`(P i)`. -/
theorem tendsto_prob_genInvCdf_stdNormal {Ω ι : Type*} [MeasurableSpace Ω] {l : Filter ι}
    (P : ι → Measure Ω) [∀ i, IsFiniteMeasure (P i)] {F : ι → Ω → ℝ → ℝ}
    (hF : ∀ i ω, IsCdf (F i ω))
    (h_dist : ∀ δ : ℝ, 0 < δ → Tendsto
      (fun i ↦ (P i).real {ω | δ < kolmogorovCdfDist (F i ω) (cdf (gaussianReal 0 1))}) l (𝓝 0))
    {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun i ↦ (P i).real {ω | ε < |genInvCdf (F i ω) α - stdNormalQuantile α|})
      l (𝓝 0) := by
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  simp_rw [stdNormalQuantile_def]
  exact (isCdf_cdf (gaussianReal 0 1)).tendsto_prob_genInvCdf
    (Measure.continuous_cdf_of_noAtoms _)
    (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero) P hF h_dist hα0 hα1 hε

/-- Pólya finite-grid bound for `ProbabilityTheory.kolmogorovCdfDist`: given a continuous monotone
`H : ℝ → ℝ` with limits `0` at `-∞` and `1` at `+∞` and any `η > 0`, there exists a finite grid
`t : Fin (m + 2) → ℝ` upgrading gridwise `η`-closeness to `kolmogorovCdfDist F H ≤ 2 * η` for
every monotone `F : ℝ → [0, 1]`. -/
theorem exists_kolmogorovCdfDist_grid_bound {H : ℝ → ℝ} (hH_mono : Monotone H)
    (hH_cont : Continuous H) (hH_bot : Tendsto H atBot (𝓝 0)) (hH_top : Tendsto H atTop (𝓝 1))
    {η : ℝ} (hη : 0 < η) :
    ∃ (m : ℕ) (t : Fin (m + 2) → ℝ), ∀ F : ℝ → ℝ, Monotone F → (∀ x, F x ∈ Set.Icc 0 1) →
      (∀ k, |F (t k) - H (t k)| ≤ η) → kolmogorovCdfDist F H ≤ 2 * η := by
  have hH_mem (x : ℝ) : H x ∈ Set.Icc (0 : ℝ) 1 :=
    ⟨le_of_tendsto hH_bot ((eventually_le_atBot x).mono fun _ hy ↦ hH_mono hy),
      ge_of_tendsto hH_top ((eventually_ge_atTop x).mono fun _ hy ↦ hH_mono hy)⟩
  obtain ⟨m, t, hgrid⟩ := exists_monotone_uniform_grid hH_mono hH_cont hH_bot hH_top hη
  refine ⟨m, t, fun F hF_mono hF_bdd hF_grid ↦ ?_⟩
  rw [kolmogorovCdfDist_le_iff (bddAbove_range_abs_sub_of_Icc hF_bdd hH_mem)]
  exact hgrid F hF_mono hF_bdd hF_grid

/-- Deterministic Pólya uniform theorem: pointwise convergence of monotone `[0, 1]`-valued
functions `F i` to a continuous monotone `H` with limits `0` at `-∞` and `1` at `+∞` upgrades to
`kolmogorovCdfDist (F i) H → 0`. -/
theorem tendsto_kolmogorovCdfDist_of_pointwise {ι : Type*} {l : Filter ι} {F : ι → ℝ → ℝ}
    {H : ℝ → ℝ} (hF_mono : ∀ᶠ i in l, Monotone (F i))
    (hF_bdd : ∀ᶠ i in l, ∀ x : ℝ, F i x ∈ Set.Icc 0 1) (hH_mono : Monotone H)
    (hH_cont : Continuous H) (hH_bot : Tendsto H atBot (𝓝 0)) (hH_top : Tendsto H atTop (𝓝 1))
    (hpoint : ∀ x : ℝ, Tendsto (fun i ↦ F i x) l (𝓝 (H x))) :
    Tendsto (fun i ↦ kolmogorovCdfDist (F i) H) l (𝓝 0) := by
  simp_rw [kolmogorovCdfDist_def]
  exact tendsto_sSup_abs_sub_of_monotone_tendsto hF_mono hF_bdd hH_mono hH_cont hH_bot hH_top
    hpoint

/-- Pólya's uniform theorem in probability: if `F i ω` is monotone and valued in `Set.Icc 0 1` for
all `i, ω`, `H` is continuous and monotone with limits `0` at `-∞` and `1` at `+∞`, and
`ω ↦ F i ω x` converges in `P`-measure to `H x` along `l` for every `x : ℝ`, then
`ω ↦ kolmogorovCdfDist (F i ω) H` converges in `P`-measure to `0` along `l`. -/
theorem tendstoInMeasure_kolmogorovCdfDist_of_pointwise {Ω ι : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {l : Filter ι} {F : ι → Ω → ℝ → ℝ} {H : ℝ → ℝ}
    (hF_mono : ∀ i ω, Monotone (F i ω)) (hF_bdd : ∀ i ω x, F i ω x ∈ Set.Icc 0 1)
    (hH_mono : Monotone H) (hH_cont : Continuous H) (hH_bot : Tendsto H atBot (𝓝 0))
    (hH_top : Tendsto H atTop (𝓝 1))
    (hpoint : ∀ x : ℝ, TendstoInMeasure P (fun i ω ↦ F i ω x) l (fun _ ↦ H x)) :
    TendstoInMeasure P (fun i ω ↦ kolmogorovCdfDist (F i ω) H) l (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  let η := ε / 3
  have hη : 0 < η := by positivity
  obtain ⟨m, t, hgrid_bound⟩ := exists_kolmogorovCdfDist_grid_bound hH_mono hH_cont hH_bot hH_top
    hη
  have hsum : Tendsto
      (fun i ↦ ∑ k : Fin (m + 2), P {ω | η ≤ dist (F i ω (t k)) (H (t k))}) l (𝓝 0) := by
    simpa using tendsto_finsetSum Finset.univ fun k _ ↦
      (tendstoInMeasure_iff_dist.mp (hpoint (t k))) η hη
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hsum (fun _ ↦ bot_le)
    fun i ↦ (measure_mono fun ω hω ↦ ?_).trans (measure_biUnion_finset_le Finset.univ _)
  simp only [mem_ofPred_eq, mem_iUnion, Finset.mem_univ, exists_true_left, Real.dist_eq,
    sub_zero] at hω ⊢
  rw [abs_of_nonneg (kolmogorovCdfDist_nonneg _ _)] at hω
  by_contra! hgrid
  have hsup := hgrid_bound (F i ω) (hF_mono i ω) (hF_bdd i ω) fun k ↦ (hgrid k).le
  dsimp [η] at hsup
  linarith

/-- Janssen–Pauls quantile convergence in probability for a general continuous strictly increasing
cumulative distribution function `G`: pointwise convergence in `P`-measure of random cumulative
distribution functions `F i ω` to `G` implies convergence in `P`-measure of `genInvCdf (F i ω) β`
to `genInvCdf G β` for every `β ∈ (0, 1)`. -/
theorem IsCdf.tendstoInMeasure_genInvCdf_of_pointwise {Ω ι : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {l : Filter ι} {G : ℝ → ℝ} (hG : IsCdf G) (hG_cont : Continuous G)
    (hG_strict : StrictMono G) {F : ι → Ω → ℝ → ℝ} (hF : ∀ i ω, IsCdf (F i ω))
    (hpoint : ∀ x : ℝ, TendstoInMeasure P (fun i ω ↦ F i ω x) l (fun _ ↦ G x))
    {β : ℝ} (hβ0 : 0 < β) (hβ1 : β < 1) :
    TendstoInMeasure P (fun i ω ↦ genInvCdf (F i ω) β) l (fun _ ↦ genInvCdf G β) := by
  have hkol := tendstoInMeasure_kolmogorovCdfDist_of_pointwise (fun i ω ↦ (hF i ω).monotone)
    (fun i ω x ↦ (hF i ω).mem_Icc x) hG.monotone hG_cont hG.tendsto_atBot hG.tendsto_atTop hpoint
  rw [tendstoInMeasure_iff_dist] at hkol ⊢
  intro ε hε
  have hmod : 0 < quantileModulus G β (ε / 2) :=
    hG.quantileModulus_pos hG_cont hG_strict hβ0 hβ1 (half_pos hε)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (hkol (quantileModulus G β (ε / 2) / 2) (half_pos hmod)) (fun _ ↦ bot_le) fun i ↦
    measure_mono fun ω hω ↦ ?_
  simp only [mem_ofPred_eq, Real.dist_eq, sub_zero] at hω ⊢
  rw [abs_of_nonneg (kolmogorovCdfDist_nonneg _ _)]
  by_contra! hlt
  have hq := (hF i ω).abs_genInvCdf_sub_le_of_kolmogorovCdfDist_lt hG hβ0
    (hlt.trans (half_lt_self hmod))
  linarith [half_lt_self hε]

/-- Standard normal upper-quantile specialization of Janssen–Pauls quantile convergence in
probability: pointwise convergence in `P`-measure of random cumulative distribution functions
`F i ω` to `cdf (gaussianReal 0 1)` implies convergence in `P`-measure of
`genInvCdf (F i ω) (1 - α)` to `stdNormalUpperQuantile α` for every `α ∈ (0, 1)`. -/
theorem tendstoInMeasure_genInvCdf_stdNormalUpperQuantile_of_pointwise {Ω ι : Type*}
    [MeasurableSpace Ω] {P : Measure Ω} {l : Filter ι} {F : ι → Ω → ℝ → ℝ}
    (hF : ∀ i ω, IsCdf (F i ω))
    (hpoint : ∀ x : ℝ, TendstoInMeasure P (fun i ω ↦ F i ω x) l
      (fun _ ↦ cdf (gaussianReal 0 1) x))
    {α : ℝ} (hα0 : 0 < α) (hα1 : α < 1) :
    TendstoInMeasure P (fun i ω ↦ genInvCdf (F i ω) (1 - α)) l
      (fun _ ↦ stdNormalUpperQuantile α) := by
  have : NullSingletonClass (gaussianReal 0 1) := nullSingletonClass_gaussianReal one_ne_zero
  rw [stdNormalUpperQuantile_apply, stdNormalQuantile_def]
  exact (isCdf_cdf (gaussianReal 0 1)).tendstoInMeasure_genInvCdf_of_pointwise
    (Measure.continuous_cdf_of_noAtoms _)
    (TauCeti.Probability.strictMono_cdf_gaussianReal 0 one_ne_zero) hF hpoint
    (sub_pos.mpr hα1) (sub_lt_self 1 hα0)

end KolmogorovAndQuantileConvergence

end ProbabilityTheory
