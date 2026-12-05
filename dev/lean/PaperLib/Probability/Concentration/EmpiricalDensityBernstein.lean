module

public import Mathlib.MeasureTheory.Function.L2Space
public import Mathlib.Probability.Independence.Basic

import TauCeti.Probability.Distributions.Rademacher.Basic
import TauCeti.Probability.Moments.Basic
import TauCeti.Probability.Moments.Bernstein

/-!
# Stochastic Big-O, Empirical Density Bernstein Concentration, and Orthonormal Parseval

Reusable Layer 3 probabilistic and Hilbert-space concentration infrastructure:
1. Uniform stochastic boundedness (`ProbabilityTheory.IsBigOInProbability`), algebraic closure,
   and Markov / `L²`-moment and high-probability tail bridges.
2. Empirical averages (`ProbabilityTheory.empiricalMean`) against an i.i.d. density sample, exact
   expectation and variance identities, density/uniform variance bounds, sharp and simplified
   two-sided empirical density Bernstein inequalities, quantile inversions, and finite union bounds.
3. Finite-dimensional orthonormal subspace Parseval identities and `L²(ν)` integral specializations.
4. Non-vacuity and sharpness witnesses on Rademacher product spaces.

## Main declarations

* `ProbabilityTheory.IsBigOInProbability`, `isBigOInProbability_{def,iff_abs,iff_le}`,
  `isBigOInProbability_of_{tail_le,ae_le_const,le_const,second_moment_le}`,
  `IsBigOInProbability.{mono,neg,add,sub,smul,mul}`.
* `ProbabilityTheory.empiricalMean`, `empiricalMean_{def,zero,add,sub,smul,const,sub_const}`,
  `integral_empiricalMean_eq_density`,
  `integral_sq_empiricalMean_sub_{eq_variance_div,le_density,le_mul_integral_sq,le_sq_of_abs_le}`,
  `measureReal_abs_empiricalMean_sub_ge_le`, `measureReal_abs_empiricalMean_sub_ge_le_two`,
  `exp_bernstein_le_of_ge_quantile`, `exp_bernstein_le_delta_of_ge_quantile`,
  `measureReal_exists_mem_ge_le_sum`, `measureReal_sup'_ge_le_sum`,
  `measureReal_sup'_abs_empiricalMean_sub_ge_le`.
* `ProbabilityTheory.inner_eq_sum_of_orthonormal_mem_span`,
  `inner_eq_sum_of_orthonormal_mem_span_right`, `norm_sq_eq_sum_inner_sq_of_orthonormal_mem_span`,
  `integral_mul_eq_sum_integral_mul_of_orthonormal`, `integral_mul_eq_sum_integral_mul_of_memLp`.
* `ProbabilityTheory.exists_nontrivial_isBigOInProbability_rademacher`,
  `exists_nontrivial_not_isBigOInProbability`,
  `exists_nontrivial_empiricalDensityBernstein_witness`.
-/

@[expose] public section

open MeasureTheory Set Filter
open scoped ENNReal NNReal RealInnerProductSpace

namespace ProbabilityTheory

/-! ### 1. Stochastic Big-O (`IsBigOInProbability`) -/

section BigOInProbability

variable {ι : Type*} {Ω : ι → Type*} [∀ k, MeasurableSpace (Ω k)]

/-- Uniform stochastic boundedness `X = O_P(r)` across an arbitrary parameter family `ι`. -/
def IsBigOInProbability (μ : ∀ k, Measure (Ω k)) (X : ∀ k, Ω k → ℝ) (r : ι → ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ M : ℝ, 0 < M ∧ ∀ k, (μ k).real {ω | M * |r k| < |X k ω|} ≤ ε

/-- Definitional unfolding of `IsBigOInProbability`. -/
theorem isBigOInProbability_def (μ : ∀ k, Measure (Ω k)) (X : ∀ k, Ω k → ℝ) (r : ι → ℝ) :
    IsBigOInProbability μ X r ↔
      ∀ ε : ℝ, 0 < ε → ∃ M : ℝ, 0 < M ∧ ∀ k, (μ k).real {ω | M * |r k| < |X k ω|} ≤ ε := Iff.rfl

/-- `IsBigOInProbability` depends only on the absolute values `|X k|` and `|r k|`. -/
@[simp]
theorem isBigOInProbability_iff_abs (μ : ∀ k, Measure (Ω k)) (X : ∀ k, Ω k → ℝ) (r : ι → ℝ) :
    IsBigOInProbability μ (fun k ω ↦ |X k ω|) (fun k ↦ |r k|) ↔ IsBigOInProbability μ X r := by
  simp [IsBigOInProbability]

variable {μ : ∀ k, Measure (Ω k)} {X Y : ∀ k, Ω k → ℝ} {r s : ι → ℝ}

/-- High-probability bridge: uniform weak-inequality tail bounds imply `IsBigOInProbability`. -/
theorem isBigOInProbability_of_tail_le [∀ k, IsFiniteMeasure (μ k)]
    (h : ∀ ε : ℝ, 0 < ε → ∃ M : ℝ, 0 < M ∧ ∀ k, (μ k).real {ω | M * |r k| ≤ |X k ω|} ≤ ε) :
    IsBigOInProbability μ X r := fun ε hε ↦ by
  obtain ⟨M, hM, htail⟩ := h ε hε
  exact ⟨M, hM, fun k ↦
    (measureReal_mono fun _ hω ↦ le_of_lt (show M * |r k| < |X k _| from hω)).trans (htail k)⟩

/-- For nowhere-vanishing rates under finite measures, `IsBigOInProbability` is equivalent to
uniformly bounded weak-inequality tails `{ω | M * |r k| ≤ |X k ω|}`. -/
theorem isBigOInProbability_iff_le [∀ k, IsFiniteMeasure (μ k)] (hr : ∀ k, r k ≠ 0) :
    IsBigOInProbability μ X r ↔
      ∀ ε : ℝ, 0 < ε → ∃ M : ℝ, 0 < M ∧ ∀ k, (μ k).real {ω | M * |r k| ≤ |X k ω|} ≤ ε := by
  refine ⟨fun h ε hε ↦ ?_, isBigOInProbability_of_tail_le⟩
  obtain ⟨M, hM, htail⟩ := h ε hε
  refine ⟨2 * M, by positivity, fun k ↦ (measureReal_mono fun ω hω ↦ ?_).trans (htail k)⟩
  have := abs_pos.mpr (hr k)
  change M * |r k| < |X k ω|; nlinarith [show 2 * M * |r k| ≤ |X k ω| from hω]

/-- Almost-sure deterministic domination `|X k ω| ≤ C * |r k|` implies `IsBigOInProbability`. -/
theorem isBigOInProbability_of_ae_le_const {C : ℝ}
    (h : ∀ k, ∀ᵐ ω ∂(μ k), |X k ω| ≤ C * |r k|) : IsBigOInProbability μ X r := fun ε hε ↦ by
  refine ⟨max C 0 + 1, by positivity, fun k ↦ ?_⟩
  have hnull : (μ k) {ω | (max C 0 + 1) * |r k| < |X k ω|} = 0 :=
    measure_mono_null (fun ω hω ↦ not_le_of_gt <| lt_of_le_of_lt
      (mul_le_mul_of_nonneg_right ((le_max_left C 0).trans (by linarith)) (abs_nonneg _))
      (show (max C 0 + 1) * |r k| < |X k ω| from hω)) (ae_iff.mp (h k))
  simp [Measure.real, hnull, hε.le]

/-- Pointwise deterministic domination `|X k ω| ≤ C * |r k|` implies `IsBigOInProbability`. -/
theorem isBigOInProbability_of_le_const {C : ℝ} (h : ∀ k ω, |X k ω| ≤ C * |r k|) :
    IsBigOInProbability μ X r :=
  isBigOInProbability_of_ae_le_const fun k ↦ Eventually.of_forall (h k)

/-- Rate monotonicity: if `X = O_P(r)` and `|r k| ≤ C * |s k|`, then `X = O_P(s)`. -/
theorem IsBigOInProbability.mono [∀ k, IsFiniteMeasure (μ k)] {C : ℝ}
    (hX : IsBigOInProbability μ X r) (hrs : ∀ k, |r k| ≤ C * |s k|) :
    IsBigOInProbability μ X s := fun ε hε ↦ by
  obtain ⟨M, hM, htail⟩ := hX ε hε
  refine ⟨M * max C 1, mul_pos hM (lt_of_lt_of_le zero_lt_one (le_max_right C 1)), fun k ↦ ?_⟩
  refine (measureReal_mono fun ω hω ↦ lt_of_le_of_lt ?_
    (show M * max C 1 * |s k| < |X k ω| from hω)).trans (htail k)
  calc M * |r k| ≤ M * (C * |s k|) := by gcongr; exact hrs k
    _ ≤ M * (max C 1 * |s k|) := by gcongr; exact le_max_left C 1
    _ = M * max C 1 * |s k| := by ring

/-- Negation stability of `IsBigOInProbability`. -/
theorem IsBigOInProbability.neg (hX : IsBigOInProbability μ X r) :
    IsBigOInProbability μ (fun k ω ↦ -X k ω) r := by simpa [IsBigOInProbability] using hX

/-- Additive closure of `IsBigOInProbability` for a common rate `r`. -/
theorem IsBigOInProbability.add [∀ k, IsFiniteMeasure (μ k)]
    (hX : IsBigOInProbability μ X r) (hY : IsBigOInProbability μ Y r) :
    IsBigOInProbability μ (fun k ω ↦ X k ω + Y k ω) r := fun ε hε ↦ by
  obtain ⟨M₁, hM₁, htail₁⟩ := hX (ε / 2) (half_pos hε)
  obtain ⟨M₂, hM₂, htail₂⟩ := hY (ε / 2) (half_pos hε)
  refine ⟨M₁ + M₂, add_pos hM₁ hM₂, fun k ↦ ?_⟩
  have hsub : {ω | (M₁ + M₂) * |r k| < |X k ω + Y k ω|} ⊆
      {ω | M₁ * |r k| < |X k ω|} ∪ {ω | M₂ * |r k| < |Y k ω|} := fun ω hω ↦ by
    by_contra hmem; simp only [mem_union, mem_ofPred_eq, not_or, not_lt] at hmem
    linarith [abs_add_le (X k ω) (Y k ω), show (M₁ + M₂) * |r k| < |X k ω + Y k ω| from hω]
  exact (measureReal_mono hsub).trans ((measureReal_union_le _ _).trans
    ((add_le_add (htail₁ k) (htail₂ k)).trans_eq (add_halves ε)))

/-- Difference closure of `IsBigOInProbability` for a common rate `r`. -/
theorem IsBigOInProbability.sub [∀ k, IsFiniteMeasure (μ k)]
    (hX : IsBigOInProbability μ X r) (hY : IsBigOInProbability μ Y r) :
    IsBigOInProbability μ (fun k ω ↦ X k ω - Y k ω) r := by
  simpa [sub_eq_add_neg] using hX.add hY.neg

/-- Scalar-multiplication closure of `IsBigOInProbability`. -/
theorem IsBigOInProbability.smul (c : ℝ) (hX : IsBigOInProbability μ X r) :
    IsBigOInProbability μ (fun k ω ↦ c * X k ω) r := by
  rcases eq_or_ne c 0 with rfl | hc
  · exact isBigOInProbability_of_le_const (C := 0) fun _ _ ↦ by simp
  · intro ε hε
    obtain ⟨M, hM, htail⟩ := hX ε hε
    have hc_pos : 0 < |c| := abs_pos.mpr hc
    refine ⟨|c| * M, mul_pos hc_pos hM, fun k ↦ ?_⟩
    rw [show {ω | |c| * M * |r k| < |c * X k ω|} = {ω | M * |r k| < |X k ω|} by
      ext ω; simp only [mem_ofPred_eq, abs_mul, mul_assoc]; exact mul_lt_mul_iff_right₀ hc_pos]
    exact htail k

/-- Product closure of `IsBigOInProbability`: `O_P(r) * O_P(s) = O_P(r * s)`. -/
theorem IsBigOInProbability.mul [∀ k, IsFiniteMeasure (μ k)]
    (hX : IsBigOInProbability μ X r) (hY : IsBigOInProbability μ Y s) :
    IsBigOInProbability μ (fun k ω ↦ X k ω * Y k ω) (fun k ↦ r k * s k) := fun ε hε ↦ by
  obtain ⟨M₁, hM₁, htail₁⟩ := hX (ε / 2) (half_pos hε)
  obtain ⟨M₂, hM₂, htail₂⟩ := hY (ε / 2) (half_pos hε)
  refine ⟨M₁ * M₂, mul_pos hM₁ hM₂, fun k ↦ ?_⟩
  have hsub : {ω | M₁ * M₂ * |r k * s k| < |X k ω * Y k ω|} ⊆
      {ω | M₁ * |r k| < |X k ω|} ∪ {ω | M₂ * |s k| < |Y k ω|} := fun ω hω ↦ by
    by_contra hmem; simp only [mem_union, mem_ofPred_eq, not_or, not_lt] at hmem
    have hprod := mul_le_mul hmem.1 hmem.2 (abs_nonneg _) (mul_nonneg hM₁.le (abs_nonneg _))
    have hlt : (M₁ * |r k|) * (M₂ * |s k|) < |X k ω| * |Y k ω| := by
      simpa only [abs_mul, mul_assoc, mul_left_comm] using
        (show M₁ * M₂ * |r k * s k| < |X k ω * Y k ω| from hω)
    linarith
  exact (measureReal_mono hsub).trans ((measureReal_union_le _ _).trans
    ((add_le_add (htail₁ k) (htail₂ k)).trans_eq (add_halves ε)))

/-- Markov / `L²`-moment bridge: `∫ (X k)^2 d(μ k) ≤ C * (r k)^2` uniformly implies `O_P(r)`. -/
theorem isBigOInProbability_of_second_moment_le {C : ℝ}
    (h_int : ∀ k, Integrable (fun ω ↦ (X k ω) ^ 2) (μ k))
    (h_bound : ∀ k, ∫ ω, (X k ω) ^ 2 ∂(μ k) ≤ C * (r k) ^ 2) :
    IsBigOInProbability μ X r := fun ε hε ↦ by
  let C₀ : ℝ := max C 0; let M : ℝ := Real.sqrt (C₀ / ε) + 1
  refine ⟨M, by positivity, fun k ↦ ?_⟩
  rcases eq_or_ne (r k) 0 with hr0 | hr_ne
  · have hae := (integral_eq_zero_iff_of_nonneg_ae (Eventually.of_forall fun _ ↦ sq_nonneg _)
      (h_int k)).mp (le_antisymm (by simpa [hr0] using h_bound k)
        (integral_nonneg fun _ ↦ sq_nonneg _))
    have hnull : (μ k) {ω | M * |r k| < |X k ω|} = 0 :=
      measure_mono_null (fun ω hω ↦ pow_ne_zero 2 <| abs_pos.mp <| by
        simpa [hr0] using (show M * |r k| < |X k ω| from hω)) (ae_iff.mp hae)
    simp [Measure.real, hnull, hε.le]
  · set c : ℝ := (M * |r k|) ^ 2; have hc : 0 < c := by positivity
    have hfin : (μ k) {ω | c ≤ (X k ω) ^ 2} ≠ ∞ := fun htop ↦ by
      have hmul := lt_of_le_of_lt (mul_le_mul_right (measure_mono
        (show {ω | c ≤ (X k ω) ^ 2} ⊆ {ω | ENNReal.ofReal c ≤ ENNReal.ofReal ((X k ω) ^ 2)} from
          fun _ hω ↦ ENNReal.ofReal_le_ofReal hω)) _) ((mul_meas_ge_le_lintegral₀
        (h_int k).aemeasurable.ennreal_ofReal (ENNReal.ofReal c)).trans_lt (by
          simpa only [HasFiniteIntegral, Real.eNorm_eq_ofReal (sq_nonneg _)] using (h_int k).2))
      rw [htop, ENNReal.mul_top (ENNReal.ofReal_pos.mpr hc).ne'] at hmul; exact lt_irrefl _ hmul
    have hsub : {ω | M * |r k| < |X k ω|} ⊆ {ω | c ≤ (X k ω) ^ 2} := fun ω hω ↦ by
      simpa [c, sq_abs] using pow_le_pow_left₀ (by positivity)
        (le_of_lt (show M * |r k| < |X k ω| from hω)) 2
    have h1 : c * (μ k).real {ω | M * |r k| < |X k ω|} ≤ C₀ * (r k) ^ 2 :=
      (mul_le_mul_of_nonneg_left (measureReal_mono hsub hfin) hc.le).trans
        ((mul_meas_ge_le_integral_of_nonneg (Eventually.of_forall fun _ ↦ sq_nonneg _)
          (h_int k) c).trans ((h_bound k).trans (by gcongr; exact le_max_left C 0)))
    have hM2 : C₀ ≤ M ^ 2 * ε := (div_le_iff₀ hε).mp <|
      (Real.sq_sqrt (div_nonneg (le_max_right C 0) hε.le)).symm.le.trans
        (pow_le_pow_left₀ (Real.sqrt_nonneg _) (le_add_of_nonneg_right zero_le_one) 2)
    have hC₀_le : C₀ * (r k) ^ 2 ≤ ε * c :=
      (mul_le_mul_of_nonneg_right hM2 (sq_nonneg _)).trans_eq (by simp [c, mul_pow, sq_abs]; ring)
    exact le_of_mul_le_mul_left (by linarith) hc

end BigOInProbability

/-! ### 2. Empirical Averages Against a Density and Bernstein Concentration -/

section EmpiricalMeanAPI

variable {N : ℕ} {Ω α : Type*} (X : Fin N → Ω → α)

/-- The empirical average `N⁻¹ * ∑ i : Fin N, φ (X i ω)` over an `N`-sample `X`. -/
noncomputable def empiricalMean (φ : α → ℝ) (ω : Ω) : ℝ := (N : ℝ)⁻¹ * ∑ i : Fin N, φ (X i ω)

/-- Definitional unfolding of `empiricalMean`. -/
theorem empiricalMean_def (φ : α → ℝ) (ω : Ω) :
    empiricalMean X φ ω = (N : ℝ)⁻¹ * ∑ i : Fin N, φ (X i ω) := rfl

/-- The empirical average of the zero observable vanishes. -/
@[simp, grind =]
theorem empiricalMean_zero (ω : Ω) : empiricalMean X (0 : α → ℝ) ω = 0 := by simp [empiricalMean]

/-- Additivity of `empiricalMean` in the observable. -/
theorem empiricalMean_add (φ ψ : α → ℝ) (ω : Ω) :
    empiricalMean X (fun x ↦ φ x + ψ x) ω = empiricalMean X φ ω + empiricalMean X ψ ω := by
  simp [empiricalMean, Finset.sum_add_distrib, mul_add]

/-- Subtraction linearity of `empiricalMean` in the observable. -/
theorem empiricalMean_sub (φ ψ : α → ℝ) (ω : Ω) :
    empiricalMean X (fun x ↦ φ x - ψ x) ω = empiricalMean X φ ω - empiricalMean X ψ ω := by
  simp [empiricalMean, Finset.sum_sub_distrib, mul_sub]

/-- Scalar homogeneity of `empiricalMean` in the observable. -/
theorem empiricalMean_smul (c : ℝ) (φ : α → ℝ) (ω : Ω) :
    empiricalMean X (fun x ↦ c * φ x) ω = c * empiricalMean X φ ω := by
  simp only [empiricalMean, ← Finset.mul_sum]; ring

/-- The empirical average of a constant observable equals that constant whenever `N ≠ 0`. -/
theorem empiricalMean_const (hN : N ≠ 0) (c : ℝ) (ω : Ω) :
    empiricalMean X (fun _ ↦ c) ω = c := by simp [empiricalMean, Nat.cast_ne_zero.mpr hN]

/-- Centering identity for `empiricalMean` when `N ≠ 0`. -/
theorem empiricalMean_sub_const (hN : N ≠ 0) (φ : α → ℝ) (m : ℝ) (ω : Ω) :
    empiricalMean X φ ω - m = (N : ℝ)⁻¹ * ∑ i : Fin N, (φ (X i ω) - m) := by
  simp [empiricalMean_def, Finset.sum_sub_distrib, mul_sub, Nat.cast_ne_zero.mpr hN]

end EmpiricalMeanAPI

section EmpiricalDensity

variable {N : ℕ} {Ω α : Type*} [MeasurableSpace Ω] [MeasurableSpace α]
  {μ : Measure Ω} {ν : Measure α}

private lemma integrable_comp_iff_density {Y : Ω → α} {p φ : α → ℝ} (hY : AEMeasurable Y μ)
    (h_law : μ.map Y = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x)
    (hφ_meas : AEStronglyMeasurable φ (ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))) :
    Integrable (fun ω ↦ φ (Y ω)) μ ↔ Integrable (fun x ↦ φ x * p x) ν := by
  have hp' : AEMeasurable (fun x ↦ ENNReal.ofReal (p x)) ν :=
    ENNReal.measurable_ofReal.comp_aemeasurable hp_meas
  change Integrable (φ ∘ Y) μ ↔ _
  rw [← integrable_map_measure (by rwa [h_law]) hY, h_law,
    integrable_withDensity_iff_integrable_smul₀' hp'
      (Eventually.of_forall fun _ ↦ ENNReal.ofReal_lt_top)]
  exact integrable_congr (hp_nonneg.mono fun _ hx ↦ by simp [ENNReal.toReal_ofReal hx, mul_comm])

private lemma integral_comp_eq_density {Y : Ω → α} {p φ : α → ℝ} (hY : AEMeasurable Y μ)
    (h_law : μ.map Y = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x)
    (hφ_meas : AEStronglyMeasurable φ (ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))) :
    ∫ ω, φ (Y ω) ∂μ = ∫ x, φ x * p x ∂ν := by
  have hp' : AEMeasurable (fun x ↦ ENNReal.ofReal (p x)) ν :=
    ENNReal.measurable_ofReal.comp_aemeasurable hp_meas
  rw [← integral_map hY (by rwa [h_law]), h_law,
    integral_withDensity_eq_integral_toReal_smul₀ hp'
      (Eventually.of_forall fun _ ↦ ENNReal.ofReal_lt_top)]
  exact integral_congr_ae (hp_nonneg.mono fun _ hx ↦ by simp [ENNReal.toReal_ofReal hx, mul_comm])

private lemma ae_comp_of_ae_density {Y : Ω → α} {p : α → ℝ} {P : α → Prop} (hY : AEMeasurable Y μ)
    (h_law : μ.map Y = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hP_meas : MeasurableSet {x | P x}) (hP : ∀ᵐ x ∂ν, P x) : ∀ᵐ ω ∂μ, P (Y ω) :=
  (ae_map_iff hY hP_meas).mp (h_law.symm ▸ withDensity_absolutelyContinuous ν _ hP)

private lemma integrable_sq_mul_density_of_le {p φ : α → ℝ} {M_p : ℝ} (hp_meas : AEMeasurable p ν)
    (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x) (hp_le : ∀ᵐ x ∂ν, p x ≤ M_p) (hφ_meas : Measurable φ)
    (hφ_sq_int : Integrable (fun x ↦ (φ x) ^ 2) ν) :
    Integrable (fun x ↦ (φ x) ^ 2 * p x) ν ∧
      ∫ x, (φ x) ^ 2 * p x ∂ν ≤ M_p * ∫ x, (φ x) ^ 2 ∂ν := by
  have hint : Integrable (fun x ↦ (φ x) ^ 2 * p x) ν :=
    (hφ_sq_int.const_mul M_p).mono'
      ((hφ_meas.pow_const 2).aemeasurable.mul hp_meas).aestronglyMeasurable
      (by filter_upwards [hp_nonneg, hp_le] with x hx0 hxp
          rw [Real.norm_of_nonneg (mul_nonneg (sq_nonneg _) hx0)]; nlinarith [sq_nonneg (φ x)])
  refine ⟨hint, ?_⟩
  rw [← integral_const_mul]
  exact integral_mono_ae hint (hφ_sq_int.const_mul M_p)
    (hp_le.mono fun x hxp ↦ by nlinarith [sq_nonneg (φ x)])

private lemma integral_sq_centered_le_density [IsProbabilityMeasure μ] {Y : Ω → α} {p φ : α → ℝ}
    (hY : AEMeasurable Y μ) (h_law : μ.map Y = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x) (hφ_meas : Measurable φ) :
    ∫ ω, (φ (Y ω) - ∫ x, φ x * p x ∂ν) ^ 2 ∂μ ≤ ∫ x, (φ x) ^ 2 * p x ∂ν := by
  have hφ2 : AEStronglyMeasurable (fun x ↦ (φ x) ^ 2)
      (ν.withDensity (fun x ↦ ENNReal.ofReal (p x))) := (hφ_meas.pow_const 2).aestronglyMeasurable
  rw [← integral_comp_eq_density hY h_law hp_meas hp_nonneg hφ_meas.aestronglyMeasurable,
    ← variance_eq_integral (X := fun ω ↦ φ (Y ω)) (hφ_meas.comp_aemeasurable hY),
    ← integral_comp_eq_density hY h_law hp_meas hp_nonneg hφ2]
  simpa [Pi.pow_apply] using variance_le_expectation_sq (X := fun ω ↦ φ (Y ω))
    (hφ_meas.comp_aemeasurable hY).aestronglyMeasurable

/-- Expectation identity for the empirical mean of an identically distributed density sample. -/
theorem integral_empiricalMean_eq_density {X : Fin N → Ω → α} {p φ : α → ℝ} (hN : 1 ≤ N)
    (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x)
    (hφ_meas : AEStronglyMeasurable φ (ν.withDensity (fun x ↦ ENNReal.ofReal (p x))))
    (h_int : Integrable (fun x ↦ φ x * p x) ν) :
    ∫ ω, empiricalMean X φ ω ∂μ = ∫ x, φ x * p x ∂ν := by
  have hNr : (N : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (by omega)
  simp only [empiricalMean_def]
  rw [integral_const_mul, integral_finsetSum _ fun i _ ↦
    (integrable_comp_iff_density (hX i) (h_law i) hp_meas hp_nonneg hφ_meas).mpr h_int]
  simp_rw [fun i ↦ integral_comp_eq_density (hX i) (h_law i) hp_meas hp_nonneg hφ_meas,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← mul_assoc,
    inv_mul_cancel₀ hNr, one_mul]

/-- Exact `L²`-error / variance identity for the empirical mean of an i.i.d. density sample. -/
theorem integral_sq_empiricalMean_sub_eq_variance_div {X : Fin N → Ω → α} {p φ : α → ℝ}
    (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x)
    (hφ_meas : Measurable φ) (hφ_sq_int : Integrable (fun x ↦ (φ x) ^ 2 * p x) ν) :
    ∫ ω, (empiricalMean X φ ω - ∫ x, φ x * p x ∂ν) ^ 2 ∂μ =
      (N : ℝ)⁻¹ * ∫ ω, (φ (X ⟨0, hN⟩ ω) - ∫ x, φ x * p x ∂ν) ^ 2 ∂μ := by
  have : IsProbabilityMeasure μ := h_indep.isProbabilityMeasure
  have hNr : (N : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (by omega)
  have hmemLp : ∀ i : Fin N, MemLp (fun ω ↦ φ (X i ω)) 2 μ := fun i ↦
    (memLp_two_iff_integrable_sq (hφ_meas.comp_aemeasurable (hX i)).aestronglyMeasurable).mpr
      ((integrable_comp_iff_density (hX i) (h_law i) hp_meas hp_nonneg
        (hφ_meas.pow_const 2).aestronglyMeasurable).mpr hφ_sq_int)
  have hφp_int : Integrable (fun x ↦ φ x * p x) ν :=
    (integrable_comp_iff_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hp_meas hp_nonneg
      hφ_meas.aestronglyMeasurable).mp ((hmemLp ⟨0, hN⟩).integrable one_le_two)
  have hvar_eq : ∀ i : Fin N, Var[fun ω ↦ φ (X i ω); μ] = Var[fun ω ↦ φ (X ⟨0, hN⟩ ω); μ] := by
    intro i; change Var[φ ∘ X i; μ] = Var[φ ∘ X ⟨0, hN⟩; μ]
    rw [← variance_map hφ_meas.aemeasurable (hX i), h_law i, ← h_law ⟨0, hN⟩,
      variance_map hφ_meas.aemeasurable (hX ⟨0, hN⟩)]
  conv_lhs =>
    rw [← integral_empiricalMean_eq_density hN hX h_law hp_meas hp_nonneg
      hφ_meas.aestronglyMeasurable hφp_int,
      ← variance_eq_integral (X := empiricalMean X φ)
        ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hφ_meas.comp_aemeasurable (hX i)).const_mul _)]
  rw [← integral_comp_eq_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hp_meas hp_nonneg
      hφ_meas.aestronglyMeasurable,
    ← variance_eq_integral (X := fun ω ↦ φ (X ⟨0, hN⟩ ω)) (hφ_meas.comp_aemeasurable (hX ⟨0, hN⟩)),
    show empiricalMean X φ = fun ω ↦ (N : ℝ)⁻¹ * (∑ i : Fin N, fun ω ↦ φ (X i ω)) ω by
      ext ω; simp [empiricalMean_def],
    variance_const_mul,
    IndepFun.variance_sum (fun i _ ↦ hmemLp i)
      (fun i _ j _ hij ↦ (h_indep.comp (fun _ ↦ φ) (fun _ ↦ hφ_meas)).indepFun hij)]
  simp_rw [hvar_eq, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  field_simp [hNr]

/-- Density second-moment upper bound on the empirical-mean `L²` error. -/
theorem integral_sq_empiricalMean_sub_le_density {X : Fin N → Ω → α} {p φ : α → ℝ}
    (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x)
    (hφ_meas : Measurable φ) (hφ_sq_int : Integrable (fun x ↦ (φ x) ^ 2 * p x) ν) :
    ∫ ω, (empiricalMean X φ ω - ∫ x, φ x * p x ∂ν) ^ 2 ∂μ ≤
      (N : ℝ)⁻¹ * ∫ x, (φ x) ^ 2 * p x ∂ν := by
  have : IsProbabilityMeasure μ := h_indep.isProbabilityMeasure
  rw [integral_sq_empiricalMean_sub_eq_variance_div hN h_indep hX h_law hp_meas hp_nonneg
    hφ_meas hφ_sq_int]
  exact mul_le_mul_of_nonneg_left
    (integral_sq_centered_le_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hp_meas hp_nonneg hφ_meas)
    (by positivity)

/-- Bounded-density `L²`-error upper bound: `≤ N⁻¹ * M_p * ∫ φ^2 dν`. -/
theorem integral_sq_empiricalMean_sub_le_mul_integral_sq {X : Fin N → Ω → α} {p φ : α → ℝ}
    {M_p : ℝ} (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x) (hp_le : ∀ᵐ x ∂ν, p x ≤ M_p)
    (hφ_meas : Measurable φ) (hφ_sq_int : Integrable (fun x ↦ (φ x) ^ 2) ν) :
    ∫ ω, (empiricalMean X φ ω - ∫ x, φ x * p x ∂ν) ^ 2 ∂μ ≤
      (N : ℝ)⁻¹ * M_p * ∫ x, (φ x) ^ 2 ∂ν := by
  obtain ⟨hφp_sq_int, hle⟩ :=
    integrable_sq_mul_density_of_le hp_meas hp_nonneg hp_le hφ_meas hφ_sq_int
  exact (integral_sq_empiricalMean_sub_le_density hN h_indep hX h_law hp_meas hp_nonneg hφ_meas
    hφp_sq_int).trans ((mul_le_mul_of_nonneg_left hle (by positivity)).trans_eq (by ring))

private lemma ae_abs_comp_of_density {Y : Ω → α} {p φ : α → ℝ} {M_φ : ℝ} (hY : AEMeasurable Y μ)
    (h_law : μ.map Y = ν.withDensity (fun x ↦ ENNReal.ofReal (p x))) (hφ_meas : Measurable φ)
    (hφ_le : ∀ᵐ x ∂ν, |φ x| ≤ M_φ) : ∀ᵐ ω ∂μ, |φ (Y ω)| ≤ M_φ :=
  ae_comp_of_ae_density hY h_law
    (measurableSet_le (continuous_abs.measurable.comp hφ_meas) measurable_const) hφ_le

/-- Uniformly bounded observable `L²`-error upper bound: `≤ N⁻¹ * M_φ^2`. -/
theorem integral_sq_empiricalMean_sub_le_sq_of_abs_le {X : Fin N → Ω → α} {p φ : α → ℝ}
    {M_φ : ℝ} (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x)
    (hφ_meas : Measurable φ) (hφ_le : ∀ᵐ x ∂ν, |φ x| ≤ M_φ) :
    ∫ ω, (empiricalMean X φ ω - ∫ x, φ x * p x ∂ν) ^ 2 ∂μ ≤ (N : ℝ)⁻¹ * M_φ ^ 2 := by
  have : IsProbabilityMeasure μ := h_indep.isProbabilityMeasure
  have hsq_ae : ∀ᵐ ω ∂μ, (φ (X ⟨0, hN⟩ ω)) ^ 2 ≤ M_φ ^ 2 :=
    (ae_abs_comp_of_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hφ_meas hφ_le).mono
      fun _ hω ↦ by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hω 2
  have hsq_int : Integrable (fun ω ↦ (φ (X ⟨0, hN⟩ ω)) ^ 2) μ :=
    (integrable_const (M_φ ^ 2)).mono'
      ((hφ_meas.pow_const 2).comp_aemeasurable (hX ⟨0, hN⟩)).aestronglyMeasurable
      (hsq_ae.mono fun _ hω ↦ by rwa [Real.norm_of_nonneg (sq_nonneg _)])
  have h1 := integral_sq_empiricalMean_sub_le_density hN h_indep hX h_law hp_meas hp_nonneg hφ_meas
    ((integrable_comp_iff_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hp_meas hp_nonneg
      (hφ_meas.pow_const 2).aestronglyMeasurable).mp hsq_int)
  rw [← integral_comp_eq_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hp_meas hp_nonneg
    (hφ_meas.pow_const 2).aestronglyMeasurable] at h1
  exact h1.trans (mul_le_mul_of_nonneg_left
    ((integral_mono_ae hsq_int (integrable_const _) hsq_ae).trans_eq (by simp)) (by positivity))

/-- **Sharp two-sided empirical density Bernstein inequality.** -/
theorem measureReal_abs_empiricalMean_sub_ge_le {X : Fin N → Ω → α} {p φ : α → ℝ}
    {M_φ M_p t : ℝ} (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x) (hp_le : ∀ᵐ x ∂ν, p x ≤ M_p)
    (hφ_meas : Measurable φ) (hφ_le : ∀ᵐ x ∂ν, |φ x| ≤ M_φ)
    (hφ_sq_int : Integrable (fun x ↦ (φ x) ^ 2) ν) (ht : 0 ≤ t) :
    μ.real {ω | t ≤ |empiricalMean X φ ω - ∫ x, φ x * p x ∂ν|} ≤
      2 * Real.exp (-(N : ℝ) * t ^ 2 /
        (2 * (M_p * (∫ x, (φ x) ^ 2 ∂ν) + (2 / 3) * M_φ * t))) := by
  have : IsProbabilityMeasure μ := h_indep.isProbabilityMeasure
  have hNpos : (0 : ℝ) < (N : ℝ) := Nat.cast_pos.mpr (by omega)
  let m : ℝ := ∫ x, φ x * p x ∂ν; let Y : Fin N → Ω → ℝ := fun i ω ↦ φ (X i ω) - m
  have hY_meas : ∀ i, AEMeasurable (Y i) μ := fun i ↦
    (hφ_meas.sub measurable_const).comp_aemeasurable (hX i)
  have hφ_ae : ∀ i, ∀ᵐ ω ∂μ, |φ (X i ω)| ≤ M_φ := fun i ↦
    ae_abs_comp_of_density (hX i) (h_law i) hφ_meas hφ_le
  have hMφ : 0 ≤ M_φ := by obtain ⟨_, hω⟩ := (hφ_ae ⟨0, hN⟩).exists; exact (abs_nonneg _).trans hω
  have hφ_int : ∀ i, Integrable (fun ω ↦ φ (X i ω)) μ := fun i ↦
    (integrable_const M_φ).mono' (hφ_meas.comp_aemeasurable (hX i)).aestronglyMeasurable
      ((hφ_ae i).mono fun _ hω ↦ by simpa using hω)
  have hφ_mean : ∀ i, ∫ ω, φ (X i ω) ∂μ = m := fun i ↦
    integral_comp_eq_density (hX i) (h_law i) hp_meas hp_nonneg hφ_meas.aestronglyMeasurable
  have hm_abs : |m| ≤ M_φ := by
    rw [← hφ_mean ⟨0, hN⟩]
    exact abs_integral_le_integral_abs.trans
      ((integral_mono_ae (hφ_int _).abs (integrable_const _) (hφ_ae _)).trans_eq (by simp))
  have hY_bound : ∀ i, ∀ᵐ ω ∂μ, |Y i ω| ≤ 2 * M_φ := fun i ↦
    (hφ_ae i).mono fun ω hω ↦ by linarith [abs_sub (φ (X i ω)) m]
  have hbern := (h_indep.comp (fun _ x ↦ φ x - m) (fun _ ↦ hφ_meas.sub measurable_const)
    ).measureReal_abs_sum_ge_le_of_abs_le (s := Finset.univ) (b := 2 * M_φ) (ε := (N : ℝ) * t)
    (fun i _ ↦ hY_meas i) (fun i _ ↦ by
      change ∫ ω, (φ (X i ω) - m) ∂μ = 0
      rw [integral_sub (hφ_int i) (integrable_const m), hφ_mean i]; simp)
    (fun i _ ↦ hY_bound i) (mul_nonneg hNpos.le ht)
  rw [show {ω | t ≤ |empiricalMean X φ ω - m|} = {ω | (N : ℝ) * t ≤ |∑ i : Fin N, Y i ω|} by
    ext ω; simp only [mem_ofPred_eq, empiricalMean_sub_const X (by omega : N ≠ 0), abs_mul,
      abs_inv, abs_of_pos hNpos]; rw [← div_eq_inv_mul, le_div_iff₀' hNpos]]
  obtain ⟨_, hsq_le⟩ := integrable_sq_mul_density_of_le hp_meas hp_nonneg hp_le hφ_meas hφ_sq_int
  set v : ℝ := ∑ i : Fin N, ∫ ω, (Y i ω) ^ 2 ∂μ
  have hv_nn : 0 ≤ v := Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _
  have hv_le : v ≤ (N : ℝ) * (M_p * ∫ x, (φ x) ^ 2 ∂ν) :=
    (Finset.sum_le_sum fun i _ ↦ (integral_sq_centered_le_density (hX i) (h_law i) hp_meas hp_nonneg
      hφ_meas).trans hsq_le).trans_eq (by simp)
  rcases ht.eq_or_lt with rfl | ht_pos; · simp
  set D₁ : ℝ := v + 2 * M_φ * ((N : ℝ) * t) / 3
  set D₂ : ℝ := (N : ℝ) * (M_p * ∫ x, (φ x) ^ 2 ∂ν + 2 / 3 * M_φ * t)
  have hD₁_nn : 0 ≤ D₁ := by positivity
  have hD₁_le_D₂ : D₁ ≤ D₂ := by dsimp only [D₁, D₂]; linarith
  rcases hD₁_nn.eq_or_lt with hD₁_zero | hD₁_pos
  · have hv_zero : v = 0 := by
      have : 0 ≤ 2 * M_φ * ((N : ℝ) * t) / 3 := by positivity
      dsimp only [D₁] at hD₁_zero; linarith
    have hzero := TauCeti.ae_sum_eq_zero_of_sum_integral_sq_eq_zero (s := Finset.univ)
      (fun i _ ↦ MemLp.of_bound (hY_meas i).aestronglyMeasurable (2 * M_φ)
        (by simpa using hY_bound i)) hv_zero
    rw [(measureReal_eq_zero_iff).mpr <| measure_mono_null
      (show {ω | (N : ℝ) * t ≤ |∑ i : Fin N, Y i ω|} ⊆ {ω | ¬∑ i : Fin N, Y i ω = 0} from
        fun ω hω h0 ↦ by rw [mem_ofPred_eq, h0, abs_zero] at hω; linarith [mul_pos hNpos ht_pos])
      (ae_iff.mp hzero)]
    positivity
  · refine hbern.trans (mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr ?_) zero_le_two)
    rw [show -(N : ℝ) * t ^ 2 / (2 * (M_p * ∫ x, (φ x) ^ 2 ∂ν + 2 / 3 * M_φ * t)) =
        -((N : ℝ) * t) ^ 2 / (2 * D₂) by dsimp only [D₂]; field_simp [hNpos.ne']]
    simpa [neg_div] using neg_le_neg (show ((N : ℝ) * t) ^ 2 / (2 * D₂) ≤
      ((N : ℝ) * t) ^ 2 / (2 * D₁) by gcongr)

/-- Simplified empirical density Bernstein bound replacing `(2 / 3) * M_φ * t` with `M_φ * t`. -/
theorem measureReal_abs_empiricalMean_sub_ge_le_two {X : Fin N → Ω → α} {p φ : α → ℝ}
    {M_φ M_p t : ℝ} (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x) (hp_le : ∀ᵐ x ∂ν, p x ≤ M_p)
    (hφ_meas : Measurable φ) (hφ_le : ∀ᵐ x ∂ν, |φ x| ≤ M_φ)
    (hφ_sq_int : Integrable (fun x ↦ (φ x) ^ 2) ν) (ht : 0 ≤ t) :
    μ.real {ω | t ≤ |empiricalMean X φ ω - ∫ x, φ x * p x ∂ν|} ≤
      2 * Real.exp (-(N : ℝ) * t ^ 2 / (2 * (M_p * (∫ x, (φ x) ^ 2 ∂ν) + M_φ * t))) := by
  have : IsProbabilityMeasure μ := h_indep.isProbabilityMeasure
  have hsharp := measureReal_abs_empiricalMean_sub_ge_le hN h_indep hX h_law hp_meas hp_nonneg
    hp_le hφ_meas hφ_le hφ_sq_int ht
  have hMφ : 0 ≤ M_φ := by
    obtain ⟨_, hω⟩ := (ae_abs_comp_of_density (hX ⟨0, hN⟩) (h_law ⟨0, hN⟩) hφ_meas hφ_le).exists
    exact (abs_nonneg _).trans hω
  have hMpI : 0 ≤ M_p * ∫ x, (φ x) ^ 2 ∂ν :=
    (integral_nonneg_of_ae (hp_nonneg.mono fun _ hx ↦ mul_nonneg (sq_nonneg _) hx)).trans
      (integrable_sq_mul_density_of_le hp_meas hp_nonneg hp_le hφ_meas hφ_sq_int).2
  set A : ℝ := M_p * ∫ x, (φ x) ^ 2 ∂ν + 2 / 3 * M_φ * t
  set B : ℝ := M_p * ∫ x, (φ x) ^ 2 ∂ν + M_φ * t
  have hA_nn : 0 ≤ A := by positivity
  have hAB : A ≤ B := by dsimp only [A, B]; nlinarith
  rcases hA_nn.eq_or_lt with hA0 | hApos
  · have hB0 : B = 0 := by
      have : 0 ≤ 2 / 3 * M_φ * t := by positivity
      dsimp only [A] at hA0; dsimp only [B]; linarith
    simpa [A, B, ← hA0, hB0] using hsharp
  · refine hsharp.trans (mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr ?_) zero_le_two)
    simpa [neg_div, neg_mul] using neg_le_neg
      (show (N : ℝ) * t ^ 2 / (2 * B) ≤ (N : ℝ) * t ^ 2 / (2 * A) by
        have : 0 ≤ (N : ℝ) * t ^ 2 := by positivity
        gcongr)

/-- Algebraic Bernstein quantile inversion (`v > 0 ∨ b > 0`). -/
theorem exp_bernstein_le_of_ge_quantile {N v b L t : ℝ} (hN : 0 < N) (hv : 0 ≤ v) (hb : 0 ≤ b)
    (hL : 0 ≤ L) (hvb : 0 < v ∨ 0 < b)
    (ht : Real.sqrt (2 * v * L / N) + 2 * b * L / N ≤ t) :
    2 * Real.exp (-N * t ^ 2 / (2 * (v + b * t))) ≤ 2 * Real.exp (-L) := by
  refine mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr ?_) zero_le_two
  rcases hL.eq_or_lt with rfl | hL_pos
  · have ht_nn : 0 ≤ t := le_trans (by positivity) ht
    have hnn : 0 ≤ N * t ^ 2 / (2 * (v + b * t)) := by positivity
    simpa [neg_div, neg_mul] using neg_nonpos.mpr hnn
  · set s₁ : ℝ := Real.sqrt (2 * v * L / N); set s₂ : ℝ := 2 * b * L / N
    have hs₁ : 0 ≤ s₁ := Real.sqrt_nonneg _; have hs₂ : 0 ≤ s₂ := by positivity
    have hD_pos : 0 < v + b * t := by
      rcases hvb with hv_pos | hb_pos
      · linarith [mul_nonneg hb (le_trans (by positivity) ht)]
      · have hs₂_pos : 0 < s₂ := by positivity
        linarith [mul_pos hb_pos (lt_of_lt_of_le (by linarith) ht)]
    have hmul : 2 * L * (v + b * t) ≤ N * t ^ 2 := by
      have h1 := mul_le_mul_of_nonneg_left (show s₁ ^ 2 + s₂ * t ≤ t ^ 2 by nlinarith) hN.le
      have h2 : N * (s₁ ^ 2 + s₂ * t) = 2 * L * (v + b * t) := by
        rw [Real.sq_sqrt (by positivity)]; dsimp only [s₂]; field_simp [hN.ne']
      linarith
    simpa [neg_div, neg_mul] using neg_le_neg ((le_div_iff₀ (by positivity)).mpr (by linarith) :
      L ≤ N * t ^ 2 / (2 * (v + b * t)))

/-- Confidence-level Bernstein quantile inversion for `0 < δ ≤ 2`. -/
theorem exp_bernstein_le_delta_of_ge_quantile {N v b δ t : ℝ} (hN : 0 < N) (hv : 0 ≤ v)
    (hb : 0 ≤ b) (hδ : 0 < δ) (hδ2 : δ ≤ 2) (hvb : 0 < v ∨ 0 < b)
    (ht : Real.sqrt (2 * v * Real.log (2 / δ) / N) + 2 * b * Real.log (2 / δ) / N ≤ t) :
    2 * Real.exp (-N * t ^ 2 / (2 * (v + b * t))) ≤ δ := by
  have hL : 0 ≤ Real.log (2 / δ) := Real.log_nonneg ((one_le_div hδ).mpr hδ2)
  refine (exp_bernstein_le_of_ge_quantile hN hv hb hL hvb ht).trans_eq ?_
  rw [Real.exp_neg, Real.exp_log (div_pos two_pos hδ)]; field_simp [hδ.ne']

/-- Finite union bound for existential threshold exceedance over a `Finset`. -/
theorem measureReal_exists_mem_ge_le_sum {ι : Type*} (s : Finset ι)
    (f : ι → Ω → ℝ) (t : ι → ℝ) :
    μ.real {ω | ∃ i ∈ s, t i ≤ f i ω} ≤ ∑ i ∈ s, μ.real {ω | t i ≤ f i ω} := by
  rw [show {ω | ∃ i ∈ s, t i ≤ f i ω} = ⋃ i ∈ s, {ω | t i ≤ f i ω} by ext ω; simp]
  exact measureReal_biUnion_finset_le s _

/-- Finite union bound for the maximum `Finset.sup'` of a nonempty finite family. -/
theorem measureReal_sup'_ge_le_sum {ι : Type*} (s : Finset ι)
    (hs : s.Nonempty) (f : ι → Ω → ℝ) (t : ℝ) :
    μ.real {ω | t ≤ s.sup' hs fun i ↦ f i ω} ≤ ∑ i ∈ s, μ.real {ω | t ≤ f i ω} := by
  rw [show {ω | t ≤ s.sup' hs fun i ↦ f i ω} = {ω | ∃ i ∈ s, t ≤ f i ω} by
    ext ω; simp [Finset.le_sup'_iff]]
  exact measureReal_exists_mem_ge_le_sum s f (fun _ ↦ t)

/-- Uniform empirical density Bernstein bound over a nonempty finite family of observables. -/
theorem measureReal_sup'_abs_empiricalMean_sub_ge_le {ι : Type*} {X : Fin N → Ω → α} {p : α → ℝ}
    {s : Finset ι} (hs : s.Nonempty) {φ : ι → α → ℝ} {M_φ M_p t : ℝ}
    (hN : 1 ≤ N) (h_indep : iIndepFun X μ) (hX : ∀ i, AEMeasurable (X i) μ)
    (h_law : ∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (hp_meas : AEMeasurable p ν) (hp_nonneg : ∀ᵐ x ∂ν, 0 ≤ p x) (hp_le : ∀ᵐ x ∂ν, p x ≤ M_p)
    (hφ_meas : ∀ k ∈ s, Measurable (φ k)) (hφ_le : ∀ k ∈ s, ∀ᵐ x ∂ν, |φ k x| ≤ M_φ)
    (hφ_sq_int : ∀ k ∈ s, Integrable (fun x ↦ (φ k x) ^ 2) ν) (ht : 0 ≤ t) :
    μ.real {ω | t ≤ s.sup' hs fun k ↦ |empiricalMean X (φ k) ω - ∫ x, φ k x * p x ∂ν|} ≤
      ∑ k ∈ s, 2 * Real.exp (-(N : ℝ) * t ^ 2 /
        (2 * (M_p * (∫ x, (φ k x) ^ 2 ∂ν) + (2 / 3) * M_φ * t))) := by
  have : IsProbabilityMeasure μ := h_indep.isProbabilityMeasure
  exact (measureReal_sup'_ge_le_sum s hs
    (fun k ω ↦ |empiricalMean X (φ k) ω - ∫ x, φ k x * p x ∂ν|) t).trans
    (Finset.sum_le_sum fun k hk ↦ measureReal_abs_empiricalMean_sub_ge_le hN h_indep hX h_law
      hp_meas hp_nonneg hp_le (hφ_meas k hk) (hφ_le k hk) (hφ_sq_int k hk) ht)

end EmpiricalDensity

/-! ### 3. Finite-Dimensional Orthonormal Subspace Parseval Identities -/

section OrthonormalParseval

variable {ι E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] {s : Finset ι} {ψ : ι → E}

/-- Finite orthonormal subspace Parseval identity: `⟪F, G⟫ = ∑ k ∈ s, ⟪F, ψ k⟫ * ⟪G, ψ k⟫`
whenever `F` lies in the span of the orthonormal family `(ψ k)_{k ∈ s}`. -/
theorem inner_eq_sum_of_orthonormal_mem_span (hψ : Orthonormal ℝ (fun k : s ↦ ψ k)) {F G : E}
    (hF : F ∈ Submodule.span ℝ (Set.range (fun k : s ↦ ψ k))) :
    inner ℝ F G = ∑ k ∈ s, inner ℝ F (ψ k) * inner ℝ G (ψ k) := by
  rw [Submodule.mem_span_range_iff_exists_fun] at hF
  obtain ⟨c, rfl⟩ := hF
  have hcoeff : ∀ k : s, inner ℝ (∑ j : s, c j • ψ j) (ψ k) = c k := fun k ↦ by
    simpa using hψ.inner_left_fintype c k
  calc inner ℝ (∑ k : s, c k • ψ k) G
      = ∑ k : s, c k * inner ℝ (ψ k) G := by simp [sum_inner, inner_smul_left]
    _ = ∑ k : s, inner ℝ (∑ j : s, c j • ψ j) (ψ k) * inner ℝ G (ψ k) :=
        Finset.sum_congr rfl fun k _ ↦ by rw [hcoeff k, real_inner_comm]
    _ = ∑ k ∈ s, inner ℝ (∑ j : s, c j • ψ j) (ψ k) * inner ℝ G (ψ k) :=
        Finset.sum_coe_sort s (fun k ↦ inner ℝ (∑ j : s, c j • ψ j) (ψ k) * inner ℝ G (ψ k))

/-- Symmetric form of `inner_eq_sum_of_orthonormal_mem_span` when `G` lies in the span. -/
theorem inner_eq_sum_of_orthonormal_mem_span_right (hψ : Orthonormal ℝ (fun k : s ↦ ψ k)) {F G : E}
    (hG : G ∈ Submodule.span ℝ (Set.range (fun k : s ↦ ψ k))) :
    inner ℝ F G = ∑ k ∈ s, inner ℝ F (ψ k) * inner ℝ G (ψ k) := by
  rw [real_inner_comm, inner_eq_sum_of_orthonormal_mem_span hψ hG]
  exact Finset.sum_congr rfl fun _ _ ↦ mul_comm _ _

/-- Squared-norm Parseval identity on the span of a finite orthonormal family. -/
theorem norm_sq_eq_sum_inner_sq_of_orthonormal_mem_span (hψ : Orthonormal ℝ (fun k : s ↦ ψ k))
    {F : E} (hF : F ∈ Submodule.span ℝ (Set.range (fun k : s ↦ ψ k))) :
    ‖F‖ ^ 2 = ∑ k ∈ s, (inner ℝ F (ψ k)) ^ 2 := by
  rw [← real_inner_self_eq_norm_sq, inner_eq_sum_of_orthonormal_mem_span hψ hF]
  exact Finset.sum_congr rfl fun _ _ ↦ (sq _).symm

/-- `L²(ν)` integral Parseval identity for a finite orthonormal system `(ψ i)_{i ∈ s}`. -/
theorem integral_mul_eq_sum_integral_mul_of_orthonormal {α : Type*} [MeasurableSpace α]
    [DecidableEq ι] {ν : Measure α} {ψ : ι → α → ℝ} {a : ι → ℝ} {F G : α → ℝ}
    (hψ_int : ∀ i ∈ s, ∀ j ∈ s, Integrable (fun x ↦ ψ i x * ψ j x) ν)
    (hψ_orth : ∀ i ∈ s, ∀ j ∈ s, ∫ x, ψ i x * ψ j x ∂ν = if i = j then 1 else 0)
    (hF : ∀ᵐ x ∂ν, F x = ∑ i ∈ s, a i * ψ i x)
    (hG_int : ∀ i ∈ s, Integrable (fun x ↦ G x * ψ i x) ν) :
    ∫ x, F x * G x ∂ν = ∑ i ∈ s, (∫ x, F x * ψ i x ∂ν) * (∫ x, G x * ψ i x ∂ν) := by
  have hcoeff : ∀ k ∈ s, ∫ x, F x * ψ k x ∂ν = a k := fun k hk ↦ by
    have hae : ∀ᵐ x ∂ν, F x * ψ k x = ∑ i ∈ s, a i * (ψ i x * ψ k x) :=
      hF.mono fun x hx ↦ by
        rw [hx, Finset.sum_mul]; exact Finset.sum_congr rfl fun _ _ ↦ mul_assoc ..
    rw [integral_congr_ae hae, integral_finsetSum s fun i hi ↦ (hψ_int i hi k hk).const_mul (a i)]
    have hsum : ∑ i ∈ s, ∫ x, a i * (ψ i x * ψ k x) ∂ν = ∑ i ∈ s, a i * (if i = k then 1 else 0) :=
      Finset.sum_congr rfl fun i hi ↦ by rw [integral_const_mul, hψ_orth i hi k hk]
    rw [hsum]; simp [hk]
  have hae_FG : ∀ᵐ x ∂ν, F x * G x = ∑ i ∈ s, a i * (G x * ψ i x) :=
    hF.mono fun x hx ↦ by rw [hx, Finset.sum_mul]; exact Finset.sum_congr rfl fun _ _ ↦ by ring
  rw [integral_congr_ae hae_FG, integral_finsetSum s fun i hi ↦ (hG_int i hi).const_mul (a i)]
  exact Finset.sum_congr rfl fun i hi ↦ by rw [integral_const_mul, hcoeff i hi]

/-- `MemLp 2` specialization of `integral_mul_eq_sum_integral_mul_of_orthonormal`. -/
theorem integral_mul_eq_sum_integral_mul_of_memLp {α : Type*} [MeasurableSpace α] [DecidableEq ι]
    {ν : Measure α} {ψ : ι → α → ℝ} {a : ι → ℝ} {F G : α → ℝ}
    (hψ_L2 : ∀ i ∈ s, MemLp (ψ i) 2 ν)
    (hψ_orth : ∀ i ∈ s, ∀ j ∈ s, ∫ x, ψ i x * ψ j x ∂ν = if i = j then 1 else 0)
    (hF : ∀ᵐ x ∂ν, F x = ∑ i ∈ s, a i * ψ i x) (hG_L2 : MemLp G 2 ν) :
    ∫ x, F x * G x ∂ν = ∑ i ∈ s, (∫ x, F x * ψ i x ∂ν) * (∫ x, G x * ψ i x ∂ν) :=
  integral_mul_eq_sum_integral_mul_of_orthonormal
    (fun i hi j hj ↦ (hψ_L2 i hi).integrable_mul (hψ_L2 j hj)) hψ_orth hF
    (fun i hi ↦ hG_L2.integrable_mul (hψ_L2 i hi))

end OrthonormalParseval

/-! ### 4. Non-Vacuity and Sharpness Witnesses -/

section Witnesses

private lemma rademacherMeasure_eq_withDensity :
    TauCeti.Probability.rademacherMeasure =
      (Measure.dirac (-1 : ℝ) + Measure.dirac (1 : ℝ)).withDensity
        (fun _ ↦ ENNReal.ofReal (1 / 2 : ℝ)) := by
  have hhalf : ENNReal.ofReal (1 / 2 : ℝ) = ((1 / 2 : ℝ≥0) : ℝ≥0∞) := by
    rw [ENNReal.ofReal_div_of_pos zero_lt_two]; simp
  rw [TauCeti.Probability.rademacherMeasure_eq, hhalf, withDensity_const]
  ext s hs; simp [smul_add, ENNReal.smul_def]

private lemma rademacher_dirac_integrals :
    (∫ x : ℝ, x * (1 / 2 : ℝ) ∂(Measure.dirac (-1 : ℝ) + Measure.dirac (1 : ℝ)) = 0) ∧
    (∫ x : ℝ, x ^ 2 ∂(Measure.dirac (-1 : ℝ) + Measure.dirac (1 : ℝ)) = 2) := by
  constructor <;>
    rw [integral_add_measure (integrable_dirac (by simp)) (integrable_dirac (by simp))] <;>
    norm_num [integral_dirac]

private lemma rademacher_pi_law (N : ℕ) (i : Fin N) :
    (Measure.pi fun _ : Fin N ↦ TauCeti.Probability.rademacherMeasure).map (fun z ↦ z i) =
      (Measure.dirac (-1 : ℝ) + Measure.dirac (1 : ℝ)).withDensity
        (fun _ ↦ ENNReal.ofReal (1 / 2 : ℝ)) := by
  rw [(measurePreserving_eval _ i).map_eq, rademacherMeasure_eq_withDensity]

private lemma rademacher_ae_abs_eq_one :
    ∀ᵐ x : ℝ ∂TauCeti.Probability.rademacherMeasure, |x| = 1 :=
  (TauCeti.Probability.ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure
    (μ := TauCeti.Probability.rademacherMeasure) Measure.map_id).mono fun _ hx ↦ by
      rcases hx with rfl | rfl <;> norm_num

/-- Positive `[Nontrivial]` `O_P(N⁻¹/²)` witness via i.i.d. Rademacher empirical means. -/
theorem exists_nontrivial_isBigOInProbability_rademacher :
    ∃ (Ω : ℕ → Type) (_ : ∀ k, MeasurableSpace (Ω k)) (μ : ∀ k, Measure (Ω k))
      (X : ∀ k, Ω k → ℝ), (∀ k, Nontrivial (Ω k)) ∧ (∀ k, IsProbabilityMeasure (μ k)) ∧
      (∀ k, ∫ ω, (X k ω) ^ 2 ∂(μ k) = ((k + 1 : ℕ) : ℝ)⁻¹) ∧
      IsBigOInProbability μ X (fun k ↦ (Real.sqrt ((k + 1 : ℕ) : ℝ))⁻¹) := by
  let Ω : ℕ → Type := fun k ↦ Fin (k + 1) → ℝ
  let μ : ∀ k, Measure (Ω k) := fun k ↦
    Measure.pi fun _ : Fin (k + 1) ↦ TauCeti.Probability.rademacherMeasure
  let X : ∀ k, Ω k → ℝ := fun k ω ↦ empiricalMean (fun i (z : Ω k) ↦ z i) id ω
  let ν : Measure ℝ := Measure.dirac (-1 : ℝ) + Measure.dirac (1 : ℝ)
  have hsq : ∀ k : ℕ, ∫ ω, (X k ω) ^ 2 ∂(μ k) = ((k + 1 : ℕ) : ℝ)⁻¹ := fun k ↦ by
    have hvar := integral_sq_empiricalMean_sub_eq_variance_div (N := k + 1) (ν := ν)
      (p := fun _ ↦ 1 / 2) (φ := id) (Nat.succ_pos k)
      (iIndepFun_pi (μ := fun _ : Fin (k + 1) ↦ TauCeti.Probability.rademacherMeasure)
        fun _ ↦ aemeasurable_id) (fun i ↦ (measurable_pi_apply i).aemeasurable)
      (rademacher_pi_law (k + 1)) aemeasurable_const (Eventually.of_forall fun _ ↦ by norm_num)
      measurable_id
      (Integrable.add_measure (integrable_dirac (by simp)) (integrable_dirac (by simp)))
    have h0 : ∫ ω, (ω ⟨0, Nat.succ_pos k⟩) ^ 2 ∂(μ k) = 1 := by
      have hmp := measurePreserving_eval
        (fun _ : Fin (k + 1) ↦ TauCeti.Probability.rademacherMeasure) ⟨0, Nat.succ_pos k⟩
      rw [← integral_map (μ := μ k) (φ := fun z : Ω k ↦ z ⟨0, Nat.succ_pos k⟩)
        (f := fun x : ℝ ↦ x ^ 2) hmp.measurable.aemeasurable
        (measurable_id.pow_const 2).aestronglyMeasurable, hmp.map_eq]
      simp [TauCeti.Probability.integral_pow_rademacherMeasure 2]
    rw [show ∫ x, id x * (1 / 2 : ℝ) ∂ν = 0 from rademacher_dirac_integrals.1] at hvar
    simp only [sub_zero, id_eq] at hvar
    exact hvar.trans (by rw [show ∫ ω : Ω k, (ω ⟨0, Nat.succ_pos k⟩) ^ 2 ∂(μ k) = 1 from h0,
      mul_one])
  have h_int : ∀ k : ℕ, Integrable (fun ω ↦ (X k ω) ^ 2) (μ k) := fun k ↦ by
    have hmem : ∀ i : Fin (k + 1), MemLp (fun ω : Ω k ↦ ω i) 2 (μ k) := fun i ↦
      MemLp.of_bound (measurable_pi_apply i).aestronglyMeasurable 1
        (((measurePreserving_eval _ i).quasiMeasurePreserving.ae rademacher_ae_abs_eq_one).mono
          fun _ h ↦ by simpa [Real.norm_eq_abs] using h.le)
    have hXmem : MemLp (X k) 2 (μ k) := by
      simpa [X, empiricalMean_def, Finset.sum_apply] using
        (memLp_finsetSum Finset.univ fun i _ ↦ hmem i).const_mul (((k + 1 : ℕ) : ℝ)⁻¹)
    exact hXmem.integrable_sq
  refine ⟨Ω, fun _ ↦ inferInstance, μ, X, fun _ ↦ inferInstance, fun _ ↦ inferInstance, hsq,
    isBigOInProbability_of_second_moment_le (C := 1) h_int fun k ↦ ?_⟩
  rw [hsq k, one_mul, inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]

/-- Negative `[Nontrivial]` `IsBigOInProbability` witness showing non-tautology. -/
theorem exists_nontrivial_not_isBigOInProbability :
    ∃ (μ : ℕ → Measure ℝ) (X : ℕ → ℝ → ℝ),
      Nontrivial ℝ ∧ (∀ k, IsProbabilityMeasure (μ k)) ∧ ¬ IsBigOInProbability μ X (fun _ ↦ 1) := by
  let μ : ℕ → Measure ℝ := fun _ ↦ TauCeti.Probability.rademacherMeasure
  let X : ℕ → ℝ → ℝ := fun k x ↦ (k : ℝ) * x
  refine ⟨μ, X, inferInstance, fun _ ↦ inferInstance, fun hbigO ↦ ?_⟩
  obtain ⟨M, _, htail⟩ := hbigO (1 / 2) (by norm_num)
  let k : ℕ := ⌈M⌉₊ + 1
  have hk : M < (k : ℝ) := (Nat.le_ceil M).trans_lt (by exact_mod_cast Nat.lt_succ_self ⌈M⌉₊)
  have h_ae_mem : ∀ᵐ x ∂(μ k), x ∈ {x | M * |(1 : ℝ)| < |X k x|} :=
    rademacher_ae_abs_eq_one.mono fun x hx ↦ by
      change M * |(1 : ℝ)| < |(k : ℝ) * x|
      simpa [abs_mul, hx, abs_of_nonneg (Nat.cast_nonneg (α := ℝ) k)] using hk
  have huniv : (μ k) {x | M * |(1 : ℝ)| < |X k x|} = (μ k) Set.univ :=
    measure_congr (ae_eq_univ.mpr h_ae_mem)
  have hle : (μ k).real {x | M * |(1 : ℝ)| < |X k x|} ≤ 1 / 2 := htail k
  rw [measureReal_def, huniv, measure_univ, ENNReal.toReal_one] at hle
  norm_num at hle

/-- Positive `[Nontrivial]` finite-`N` Rademacher empirical density Bernstein witness. -/
theorem exists_nontrivial_empiricalDensityBernstein_witness {N : ℕ} (hN : 1 ≤ N) :
    ∃ (Ω : Type) (_ : MeasurableSpace Ω) (μ : Measure Ω) (ν : Measure ℝ)
      (X : Fin N → Ω → ℝ) (p φ : ℝ → ℝ),
      Nontrivial Ω ∧ IsProbabilityMeasure μ ∧ iIndepFun X μ ∧ (∀ i, AEMeasurable (X i) μ) ∧
      (∀ i, μ.map (X i) = ν.withDensity (fun x ↦ ENNReal.ofReal (p x))) ∧
      (∫ x, φ x * p x ∂ν = 0) ∧
      (∀ t : ℝ, 0 ≤ t →
        μ.real {ω | t ≤ |empiricalMean X φ ω|} ≤
          2 * Real.exp (-(N : ℝ) * t ^ 2 / (2 * (1 + (2 / 3) * t)))) := by
  let Ω : Type := Fin N → ℝ
  let μ : Measure Ω := Measure.pi fun _ : Fin N ↦ TauCeti.Probability.rademacherMeasure
  let X : Fin N → Ω → ℝ := fun i ω ↦ ω i
  have h_indep : iIndepFun X μ :=
    iIndepFun_pi (μ := fun _ : Fin N ↦ TauCeti.Probability.rademacherMeasure)
      fun _ ↦ aemeasurable_id
  have hX : ∀ i : Fin N, AEMeasurable (X i) μ := fun i ↦ (measurable_pi_apply i).aemeasurable
  have : Nonempty (Fin N) := ⟨⟨0, hN⟩⟩
  refine ⟨Ω, inferInstance, μ, Measure.dirac (-1 : ℝ) + Measure.dirac (1 : ℝ), X, fun _ ↦ 1 / 2, id,
    inferInstance, inferInstance, h_indep, hX, rademacher_pi_law N, rademacher_dirac_integrals.1,
    fun t ht ↦ ?_⟩
  have h := measureReal_abs_empiricalMean_sub_ge_le (M_φ := 1) (M_p := 1 / 2) hN h_indep hX
    (rademacher_pi_law N) aemeasurable_const (Eventually.of_forall fun _ ↦ by norm_num)
    (Eventually.of_forall fun _ ↦ le_rfl) measurable_id (by rw [ae_iff]; simp)
    (Integrable.add_measure (integrable_dirac (by simp)) (integrable_dirac (by simp))) ht
  simpa only [id_eq, rademacher_dirac_integrals.1, rademacher_dirac_integrals.2, sub_zero,
    one_mul, mul_one, show (1 / 2 : ℝ) * 2 = 1 by norm_num] using h

end Witnesses

end ProbabilityTheory
