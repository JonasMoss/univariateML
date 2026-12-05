module

public import Mathlib.Probability.Distributions.Gaussian.Real
public import Mathlib.Probability.Moments.SubGaussian

import Mathlib.MeasureTheory.OuterMeasure.BorelCantelli
import PaperLib.Statistics.HighDimensional.SubgaussianProcess

/-!
# Sub-Gaussian Concentration and Strong Laws for Gaussian Linear Forms

This module develops exact variance-proxy sub-Gaussian moment-generating function bounds for
centered Gaussian laws, weighted finite sums of independent centered Gaussian random variables with
sharp two-sided Chernoff tail inequalities and degenerate zero-variance vanishing, and an
exponential Borel–Cantelli strong law of large numbers for bounded-weight triangular arrays of
independent centered Gaussians with uniformly bounded variances.

## Main declarations

- **Centered Gaussian sub-Gaussian MGF**:
  `ProbabilityTheory.hasSubgaussianMGF_of_hasLaw_gaussianReal_zero`,
  `ProbabilityTheory.HasLaw.hasSubgaussianMGF_gaussianReal_zero`.
- **Weighted finite sums of independent centered Gaussians**:
  `ProbabilityTheory.hasSubgaussianMGF_sum_mul_of_hasLaw_gaussianReal`,
  `ProbabilityTheory.measureReal_abs_sum_mul_ge_le_of_hasLaw_gaussianReal`,
  `ProbabilityTheory.ae_sum_mul_eq_zero_of_hasLaw_gaussianReal_of_sum_eq_zero`,
  `ProbabilityTheory.measureReal_abs_sum_mul_ge_eq_zero_of_hasLaw_gaussianReal`.
- **Exponential Borel–Cantelli strong law for Gaussian triangular arrays**:
  `ProbabilityTheory.ae_tendsto_inv_mul_sum_mul_of_hasLaw_gaussianReal`.
- **Non-vacuity and sharpness witnesses**:
  `ProbabilityTheory.gaussianLinearForm_stdNormal_witness`,
  `ProbabilityTheory.gaussianLinearForm_zeroVar_witness`.
-/

public section

open Filter MeasureTheory Real
open scoped ENNReal NNReal ProbabilityTheory Topology

namespace ProbabilityTheory

/-! ### 1. Zero-Mean Gaussian Laws Have Sub-Gaussian MGF -/

section CenteredGaussian

variable {Ω : Type*} {mΩ : MeasurableSpace Ω} {μ : Measure Ω}

/-- Every zero-mean Gaussian random variable `HasLaw X (gaussianReal 0 v) μ` (`v : ℝ≥0`) has a
sub-Gaussian moment-generating function with variance proxy `v`. -/
theorem hasSubgaussianMGF_of_hasLaw_gaussianReal_zero {X : Ω → ℝ} {v : ℝ≥0}
    (hX : HasLaw X (gaussianReal 0 v) μ) : HasSubgaussianMGF X v μ := by
  refine (HasSubgaussianMGF.id_map_iff hX.aemeasurable).mp ?_
  rw [hX.map_eq]
  exact ⟨fun t ↦ by simpa using integrable_exp_mul_gaussianReal (μ := 0) (v := v) t,
    fun t ↦ by simp [mgf_id_gaussianReal]⟩

/-- Dot-notation alias for `hasSubgaussianMGF_of_hasLaw_gaussianReal_zero`. -/
theorem HasLaw.hasSubgaussianMGF_gaussianReal_zero {X : Ω → ℝ} {v : ℝ≥0}
    (hX : HasLaw X (gaussianReal 0 v) μ) : HasSubgaussianMGF X v μ :=
  hasSubgaussianMGF_of_hasLaw_gaussianReal_zero hX

end CenteredGaussian

/-! ### 2. Weighted Finite Sums of Independent Zero-Mean Gaussians -/

section WeightedFiniteSum

variable {Ω ι : Type*} [MeasurableSpace Ω] {μ : Measure Ω}

private lemma coe_sum_sq_mul (a : ι → ℝ) (v : ι → ℝ≥0) (s : Finset ι) :
    ((∑ k ∈ s, ⟨(a k) ^ 2, sq_nonneg _⟩ * v k : ℝ≥0) : ℝ) =
      ∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) := by
  push_cast
  rfl

/-- **Sub-Gaussian MGF of a weighted finite Gaussian sum**: if `X : ι → Ω → ℝ` is an independent
family under `μ` with `HasLaw (X k) (gaussianReal 0 (v k)) μ` for each `k`, then for any weights
`a : ι → ℝ` and `s : Finset ι`, `∑ k ∈ s, a k * X k` is sub-Gaussian with variance proxy
`∑ k ∈ s, a_k^2 * v_k`. -/
theorem hasSubgaussianMGF_sum_mul_of_hasLaw_gaussianReal
    {X : ι → Ω → ℝ} (hindep : iIndepFun X μ) {v : ι → ℝ≥0}
    (hX : ∀ k, HasLaw (X k) (gaussianReal 0 (v k)) μ) (a : ι → ℝ) (s : Finset ι) :
    HasSubgaussianMGF (fun ω ↦ ∑ k ∈ s, a k * X k ω)
      (∑ k ∈ s, ⟨(a k) ^ 2, sq_nonneg _⟩ * v k) μ := by
  have hindep_mul : iIndepFun (fun k ω ↦ a k * X k ω) μ :=
    hindep.comp (fun k x ↦ a k * x) (fun k ↦ measurable_const.mul measurable_id)
  exact HasSubgaussianMGF.sum_of_iIndepFun hindep_mul
    (fun k _ ↦ (hX k).hasSubgaussianMGF_gaussianReal_zero.const_mul (a k))

/-- **Two-sided Chernoff tail bound for weighted Gaussian sums**: if `X : ι → Ω → ℝ` is an
independent family of centered Gaussians `gaussianReal 0 (v k)` under `μ`, then for any
`s : Finset ι`, weights `a : ι → ℝ`, threshold `t ≥ 0`, and upper variance bound `V > 0` satisfying
`∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) ≤ V`,
`μ.real {ω | t ≤ |∑ k ∈ s, a k * X k ω|} ≤ 2 * exp (-t ^ 2 / (2 * V))`. -/
theorem measureReal_abs_sum_mul_ge_le_of_hasLaw_gaussianReal
    {X : ι → Ω → ℝ} (hindep : iIndepFun X μ) {v : ι → ℝ≥0}
    (hX : ∀ k, HasLaw (X k) (gaussianReal 0 (v k)) μ) (a : ι → ℝ) (s : Finset ι)
    {t V : ℝ} (ht : 0 ≤ t) (hV : 0 < V)
    (hsum : ∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) ≤ V) :
    μ.real {ω | t ≤ |∑ k ∈ s, a k * X k ω|} ≤ 2 * Real.exp (-t ^ 2 / (2 * V)) := by
  let Vnn : ℝ≥0 := ⟨V, hV.le⟩
  have hVnn_pos : (0 : ℝ≥0) < Vnn := by exact_mod_cast hV
  have hproxy_le : (∑ k ∈ s, ⟨(a k) ^ 2, sq_nonneg _⟩ * v k : ℝ≥0) ≤ Vnn :=
    NNReal.coe_le_coe.mp ((coe_sum_sq_mul a v s).trans_le hsum)
  have hsub : HasSubgaussianMGF (fun ω ↦ ∑ k ∈ s, a k * X k ω) Vnn μ :=
    (hasSubgaussianMGF_sum_mul_of_hasLaw_gaussianReal hindep hX a s).mono hproxy_le
  have hbound := hsub.measure_abs_ge_le hVnn_pos ht
  rwa [show (Vnn : ℝ) = V from rfl] at hbound

/-- **Degenerate zero-variance almost-everywhere vanishing**: when
`∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) = 0`, the weighted sum `∑ k ∈ s, a k * X k` vanishes `μ`-almost
everywhere. -/
theorem ae_sum_mul_eq_zero_of_hasLaw_gaussianReal_of_sum_eq_zero
    {X : ι → Ω → ℝ} (hindep : iIndepFun X μ) {v : ι → ℝ≥0}
    (hX : ∀ k, HasLaw (X k) (gaussianReal 0 (v k)) μ) (a : ι → ℝ) (s : Finset ι)
    (hzero : ∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) = 0) :
    (fun ω ↦ ∑ k ∈ s, a k * X k ω) =ᵐ[μ] 0 := by
  have hproxy_zero : (∑ k ∈ s, ⟨(a k) ^ 2, sq_nonneg _⟩ * v k : ℝ≥0) = 0 :=
    NNReal.eq ((coe_sum_sq_mul a v s).trans hzero)
  have hsub0 : HasSubgaussianMGF (fun ω ↦ ∑ k ∈ s, a k * X k ω) 0 μ :=
    hproxy_zero ▸ hasSubgaussianMGF_sum_mul_of_hasLaw_gaussianReal hindep hX a s
  exact hsub0.ae_eq_zero_of_hasSubgaussianMGF_zero

/-- **Degenerate `V = 0` tail vanishing**: when `∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) ≤ 0` and `0 < t`,
`μ.real {ω | t ≤ |∑ k ∈ s, a k * X k ω|} = 0`. -/
theorem measureReal_abs_sum_mul_ge_eq_zero_of_hasLaw_gaussianReal
    {X : ι → Ω → ℝ} (hindep : iIndepFun X μ) {v : ι → ℝ≥0}
    (hX : ∀ k, HasLaw (X k) (gaussianReal 0 (v k)) μ) (a : ι → ℝ) (s : Finset ι)
    {t : ℝ} (ht : 0 < t)
    (hzero : ∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) ≤ 0) :
    μ.real {ω | t ≤ |∑ k ∈ s, a k * X k ω|} = 0 := by
  have hsum_nn : 0 ≤ ∑ k ∈ s, (a k) ^ 2 * (v k : ℝ) :=
    Finset.sum_nonneg fun k _ ↦ mul_nonneg (sq_nonneg _) (NNReal.coe_nonneg _)
  have hproxy_zero : (∑ k ∈ s, ⟨(a k) ^ 2, sq_nonneg _⟩ * v k : ℝ≥0) = 0 :=
    NNReal.eq ((coe_sum_sq_mul a v s).trans
      ((le_antisymm hzero hsum_nn).trans NNReal.coe_zero.symm))
  have hsub0 : HasSubgaussianMGF (fun ω ↦ ∑ k ∈ s, a k * X k ω) 0 μ :=
    hproxy_zero ▸ hasSubgaussianMGF_sum_mul_of_hasLaw_gaussianReal hindep hX a s
  exact hsub0.measure_abs_ge_eq_zero_of_zero ht

end WeightedFiniteSum

/-! ### 3. Exponential Borel–Cantelli SLLN for Bounded-Weight Gaussian Triangular Arrays -/

section TriangularArraySLLN

private lemma ae_eventually_abs_inv_mul_sum_lt_of_pos
    {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X μ) {v : ℕ → ℝ≥0}
    (hX : ∀ k, HasLaw (X k) (gaussianReal 0 (v k)) μ)
    {γ : ℝ} (hv : ∀ k, (v k : ℝ) ≤ γ)
    {a : ℕ → ℕ → ℝ} {C : ℝ} (ha : ∀ m k, |a m k| ≤ C)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ ω ∂μ, ∀ᶠ m : ℕ in atTop,
      |(m : ℝ)⁻¹ * ∑ k ∈ Finset.range m, a m k * X k ω| < ε := by
  have : IsProbabilityMeasure μ := hindep.isProbabilityMeasure
  have hγ_nn : 0 ≤ γ := (NNReal.coe_nonneg (v 0)).trans (hv 0)
  have hC_nn : 0 ≤ C := (abs_nonneg (a 0 0)).trans (ha 0 0)
  let K : ℝ := C ^ 2 * γ + 1
  have hK_pos : 0 < K := by positivity
  let q : ℝ := Real.exp (-ε ^ 2 / (2 * K))
  have hq_nn : 0 ≤ q := (Real.exp_pos _).le
  have hq_lt_one : q < 1 := by
    rw [Real.exp_lt_one_iff]
    exact div_neg_of_neg_of_pos (neg_neg_of_pos (sq_pos_of_pos hε)) (by positivity)
  let E : ℕ → Set Ω := fun m ↦
    {ω | ε ≤ |(m : ℝ)⁻¹ * ∑ k ∈ Finset.range m, a m k * X k ω|}
  have htail : ∀ m : ℕ, 1 ≤ m → μ (E m) ≤ ENNReal.ofReal (2 * q ^ m) := by
    intro m hm
    have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr (Nat.pos_of_ne_zero (by omega))
    have hVm_pos : 0 < (m : ℝ) * K := mul_pos hm_pos hK_pos
    have hvar_le : ∑ k ∈ Finset.range m, (a m k) ^ 2 * (v k : ℝ) ≤ (m : ℝ) * K := by
      calc ∑ k ∈ Finset.range m, (a m k) ^ 2 * (v k : ℝ)
          ≤ ∑ _k ∈ Finset.range m, C ^ 2 * γ := by
            refine Finset.sum_le_sum fun k _ ↦ ?_
            have ha_sq : (a m k) ^ 2 ≤ C ^ 2 := by
              rw [← sq_abs (a m k)]
              exact pow_le_pow_left₀ (abs_nonneg _) (ha m k) 2
            exact mul_le_mul ha_sq (hv k) (NNReal.coe_nonneg _) (sq_nonneg C)
        _ = (m : ℝ) * (C ^ 2 * γ) := by simp [Finset.sum_const, nsmul_eq_mul]
        _ ≤ (m : ℝ) * K := by
            refine mul_le_mul_of_nonneg_left ?_ hm_pos.le
            dsimp [K]; linarith
    have hset : E m = {ω | (m : ℝ) * ε ≤ |∑ k ∈ Finset.range m, a m k * X k ω|} := by
      ext ω
      simp only [E, Set.mem_ofPred_eq, abs_mul, abs_inv, abs_of_pos hm_pos]
      rw [le_inv_mul_iff₀ hm_pos]
    have hreal : μ.real (E m) ≤ 2 * q ^ m := by
      rw [hset]
      calc μ.real {ω | (m : ℝ) * ε ≤ |∑ k ∈ Finset.range m, a m k * X k ω|}
          ≤ 2 * Real.exp (-((m : ℝ) * ε) ^ 2 / (2 * ((m : ℝ) * K))) :=
            measureReal_abs_sum_mul_ge_le_of_hasLaw_gaussianReal hindep hX (a m)
              (Finset.range m) (mul_nonneg hm_pos.le hε.le) hVm_pos hvar_le
        _ = 2 * q ^ m := by
            congr 1
            rw [← Real.exp_nat_mul]
            congr 1
            have hm_ne : (m : ℝ) ≠ 0 := hm_pos.ne'
            have hK_ne : K ≠ 0 := hK_pos.ne'
            field_simp
    rw [← MeasureTheory.ofReal_measureReal (measure_ne_top μ (E m))]
    exact ENNReal.ofReal_le_ofReal hreal
  have hsum_ne_top : (∑' m : ℕ, μ (E m)) ≠ ∞ := by
    have hgeom : Summable (fun m : ℕ ↦ 2 * q ^ (m + 1)) :=
      ((summable_geometric_of_lt_one hq_nn hq_lt_one).comp_injective
        (add_left_injective 1)).mul_left 2
    have hshift : (∑' m : ℕ, μ (E (m + 1))) ≠ ∞ := by
      refine ne_top_of_le_ne_top hgeom.tsum_ofReal_ne_top ?_
      exact tsum_le_tsum fun m ↦ htail (m + 1) (Nat.le_add_left 1 m)
    intro htop
    exact hshift (ENNReal.tsum_add_one_eq_top htop (measure_ne_top μ (E 0)))
  filter_upwards [ae_eventually_notMem hsum_ne_top] with ω hω
  exact hω.mono fun m hm ↦ lt_of_not_ge hm

/-- **Strong law of large numbers for bounded-weight Gaussian triangular arrays**: let
`X : ℕ → Ω → ℝ` be an independent sequence of zero-mean Gaussian random variables
`HasLaw (X k) (gaussianReal 0 (v k)) μ` on a probability space with uniformly bounded variances
`∀ k, (v k : ℝ) ≤ γ`, and let `a : ℕ → ℕ → ℝ` be deterministic weights satisfying
`∀ m k, |a m k| ≤ C`. Then almost surely as `m → ∞`,
`m⁻¹ * ∑ k ∈ Finset.range m, a m k * X k ω → 0`. -/
theorem ae_tendsto_inv_mul_sum_mul_of_hasLaw_gaussianReal
    {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    {X : ℕ → Ω → ℝ} (hindep : iIndepFun X μ) {v : ℕ → ℝ≥0}
    (hX : ∀ k, HasLaw (X k) (gaussianReal 0 (v k)) μ)
    {γ : ℝ} (hv : ∀ k, (v k : ℝ) ≤ γ)
    {a : ℕ → ℕ → ℝ} {C : ℝ} (ha : ∀ m k, |a m k| ≤ C) :
    ∀ᵐ ω ∂μ, Tendsto (fun m : ℕ ↦ (m : ℝ)⁻¹ * ∑ k ∈ Finset.range m, a m k * X k ω)
      atTop (𝓝 0) := by
  have hall : ∀ᵐ ω ∂μ, ∀ r : ℕ, ∀ᶠ m : ℕ in atTop,
      |(m : ℝ)⁻¹ * ∑ k ∈ Finset.range m, a m k * X k ω| < ((r : ℝ) + 1)⁻¹ :=
    ae_all_iff.mpr fun r ↦
      ae_eventually_abs_inv_mul_sum_lt_of_pos hindep hX hv ha
        (inv_pos.mpr (by positivity))
  filter_upwards [hall] with ω hω
  rw [Metric.tendsto_atTop]
  intro ε hε
  obtain ⟨r, hr⟩ := exists_nat_gt ε⁻¹
  have hr_lt : ((r : ℝ) + 1)⁻¹ < ε := by
    rw [inv_lt_comm₀ (by positivity) hε]
    linarith
  obtain ⟨M, hM⟩ := eventually_atTop.mp (hω r)
  refine ⟨M, fun m hm ↦ ?_⟩
  rw [Real.dist_0_eq_abs]
  exact (hM m hm).trans hr_lt

end TriangularArraySLLN

/-! ### 4. Non-Vacuity and Degenerate Sharpness Witnesses -/

section Witnesses

/-- **Standard normal concentration witness**: on `(ℝ, gaussianReal 0 1)`, the identity map
satisfies `HasSubgaussianMGF id 1 (gaussianReal 0 1)`, has strictly positive variance `1`, and
satisfies the two-sided tail bound
`(gaussianReal 0 1).real {x | t ≤ |x|} ≤ 2 * exp (-t ^ 2 / 2)` for every `t ≥ 0`. -/
theorem gaussianLinearForm_stdNormal_witness :
    HasSubgaussianMGF (id : ℝ → ℝ) 1 (gaussianReal 0 1) ∧
      Var[id; gaussianReal 0 1] = 1 ∧
      ∀ t : ℝ, 0 ≤ t →
        (gaussianReal 0 1).real {x : ℝ | t ≤ |x|} ≤ 2 * Real.exp (-t ^ 2 / 2) := by
  have hlaw : HasLaw (id : ℝ → ℝ) (gaussianReal 0 1) (gaussianReal 0 1) :=
    ⟨measurable_id.aemeasurable, Measure.map_id⟩
  have hsub : HasSubgaussianMGF (id : ℝ → ℝ) 1 (gaussianReal 0 1) :=
    hlaw.hasSubgaussianMGF_gaussianReal_zero
  refine ⟨hsub, variance_id_gaussianReal, fun t ht ↦ ?_⟩
  simpa using hsub.measure_abs_ge_le zero_lt_one ht

/-- **Degenerate zero-variance Gaussian witness**: on `(ℝ, gaussianReal 0 0)`, the identity map
satisfies `HasSubgaussianMGF id 0 (gaussianReal 0 0)`, vanishes `(gaussianReal 0 0)`-almost
everywhere, and for every `a : ℝ` and `t > 0`, `(gaussianReal 0 0).real {x | t ≤ |a * x|} = 0`. -/
theorem gaussianLinearForm_zeroVar_witness :
    HasSubgaussianMGF (id : ℝ → ℝ) 0 (gaussianReal 0 0) ∧
      ((id : ℝ → ℝ) =ᵐ[gaussianReal 0 0] 0) ∧
      ∀ (a : ℝ) {t : ℝ}, 0 < t →
        (gaussianReal 0 0).real {x : ℝ | t ≤ |a * x|} = 0 := by
  have hlaw : HasLaw (id : ℝ → ℝ) (gaussianReal 0 0) (gaussianReal 0 0) :=
    ⟨measurable_id.aemeasurable, Measure.map_id⟩
  have hsub : HasSubgaussianMGF (id : ℝ → ℝ) 0 (gaussianReal 0 0) :=
    hlaw.hasSubgaussianMGF_gaussianReal_zero
  refine ⟨hsub, hsub.ae_eq_zero_of_hasSubgaussianMGF_zero, fun a t ht ↦ ?_⟩
  have hsub_a : HasSubgaussianMGF (fun x : ℝ ↦ a * x) 0 (gaussianReal 0 0) :=
    (hsub.const_mul a).mono (mul_zero (⟨a ^ 2, sq_nonneg a⟩ : ℝ≥0)).le
  exact hsub_a.measure_abs_ge_eq_zero_of_zero ht

end Witnesses

end ProbabilityTheory
