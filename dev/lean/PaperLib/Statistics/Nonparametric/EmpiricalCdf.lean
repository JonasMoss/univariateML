module

public import Mathlib.Probability.Independence.InfinitePi
public import Mathlib.Probability.Moments.SubGaussian
public import TauCeti.Probability.Process.EmpiricalMeasure
public import TauCeti.Probability.Quantile

import Mathlib.Probability.StrongLaw
import TauCeti.Probability.Independence.InfinitePi
import TauCeti.Probability.McDiarmid.Basic

/-!
# Empirical Distribution Functions, Kolmogorov–Smirnov Distance, and Glivenko–Cantelli Theory

This module develops empirical cumulative distribution functions on `ℝ`, their exact finite-sample
second-order moment structure, the Kolmogorov–Smirnov uniform distance on Borel probability
measures on `ℝ` (totalized to all `Measure ℝ` via `ProbabilityTheory.cdf`),
distribution-free McDiarmid sub-Gaussian concentration of the empirical Kolmogorov–Smirnov
statistic, deterministic quantile-grid bracketing, and the Glivenko–Cantelli uniform almost-sure
convergence theorem under pairwise independence.

## Main declarations

- `ProbabilityTheory.empiricalCdfOfFintype`, `ProbabilityTheory.empiricalCdf`: empirical cumulative
  distribution functions of finite populations `x : κ → ℝ` and sequence prefixes `x : ℕ → ℝ`.
- `ProbabilityTheory.integral_empiricalCdfOfFintype`,
  `ProbabilityTheory.covariance_empiricalCdfOfFintype`,
  `ProbabilityTheory.variance_empiricalCdfOfFintype`: unbiasedness and exact finite-sample
  Bernoulli covariance and variance under pairwise independence.
- `ProbabilityTheory.kolmogorovSmirnovDist`, `ProbabilityTheory.kolmogorovSmirnovDist_eq_sSup_rat`,
  `ProbabilityTheory.kolmogorovSmirnovDist_eq_zero_iff`: Kolmogorov–Smirnov uniform distance,
  countable rational supremum reduction, and identity of indiscernibles on probability measures.
- `ProbabilityTheory.hasSubgaussianMGF_kolmogorovSmirnovDist_empiricalMeasure`,
  `ProbabilityTheory.measureReal_abs_kolmogorovSmirnovDist_sub_ge_le`: McDiarmid sub-Gaussian MGF
  and two-sided tail concentration for the empirical Kolmogorov–Smirnov statistic.
- `ProbabilityTheory.kolmogorovSmirnovDist_le_inv_add_sup_quantile`,
  `ProbabilityTheory.tendsto_kolmogorovSmirnovDist_empiricalMeasure_ae`,
  `ProbabilityTheory.tendsto_kolmogorovSmirnovDist_infinitePi_ae`: quantile-grid bracketing and
  Glivenko–Cantelli uniform almost-sure convergence.
-/

@[expose] public section

noncomputable section

open Filter MeasureTheory Set
open scoped ENNReal NNReal ProbabilityTheory Topology

namespace ProbabilityTheory

/-! ### Empirical Distribution Functions and Exact Second-Order Structure -/

section EmpiricalCdfDefs

variable {κ κ' : Type*} [Fintype κ] [Nonempty κ] [Fintype κ'] [Nonempty κ']

/-- The empirical cumulative distribution function $\hat{F}_x$ of a nonempty finite sample
$x : \kappa \to \mathbb{R}$, packaged as a `StieltjesFunction ℝ` via the cumulative distribution
function of `TauCeti.Probability.empiricalMeasureOfFintype x`. -/
def empiricalCdfOfFintype (x : κ → ℝ) : StieltjesFunction ℝ :=
  cdf (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ)

/-- Unfolding identity expressing `empiricalCdfOfFintype x` as the cumulative distribution function
of the empirical probability measure of `x`. -/
lemma empiricalCdfOfFintype_def (x : κ → ℝ) :
    empiricalCdfOfFintype x = cdf (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) :=
  rfl

/-- Pointwise evaluation of `empiricalCdfOfFintype x` at threshold $t \in \mathbb{R}$ as the
normalized indicator sum $|\kappa|^{-1} \sum_{i \in \kappa} \mathbf{1}_{(-\infty, t]}(x_i)$. -/
@[simp, grind =]
lemma empiricalCdfOfFintype_apply (x : κ → ℝ) (t : ℝ) :
    empiricalCdfOfFintype x t =
      ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, (Set.Iic t).indicator (1 : ℝ → ℝ) (x i) := by
  rw [empiricalCdfOfFintype_def, cdf_eq_real, Measure.real,
    TauCeti.Probability.empiricalMeasureOfFintype_apply measurableSet_Iic,
    ENNReal.toReal_mul, ENNReal.toReal_inv, ENNReal.toReal_natCast, ENNReal.toReal_sum]
  · congr 1
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    by_cases hi : x i ≤ t <;> simp [hi]
  · intro i _
    by_cases hi : x i ≤ t <;> simp [hi]

/-- The empirical distribution function `empiricalCdfOfFintype x` is monotone nondecreasing on
$\mathbb{R}$. -/
theorem monotone_empiricalCdfOfFintype (x : κ → ℝ) : Monotone (empiricalCdfOfFintype x) :=
  (empiricalCdfOfFintype x).mono

/-- The empirical distribution function `empiricalCdfOfFintype x` is right-continuous at every
point $t \in \mathbb{R}$. -/
theorem continuousWithinAt_empiricalCdfOfFintype_Ici (x : κ → ℝ) (t : ℝ) :
    ContinuousWithinAt (empiricalCdfOfFintype x) (Set.Ici t) t :=
  (empiricalCdfOfFintype x).right_continuous t

/-- The empirical distribution function `empiricalCdfOfFintype x` is nonnegative at every point
$t \in \mathbb{R}$. -/
theorem empiricalCdfOfFintype_nonneg (x : κ → ℝ) (t : ℝ) : 0 ≤ empiricalCdfOfFintype x t :=
  cdf_nonneg _ t

/-- The empirical distribution function `empiricalCdfOfFintype x` is bounded above by $1$ at every
point $t \in \mathbb{R}$. -/
theorem empiricalCdfOfFintype_le_one (x : κ → ℝ) (t : ℝ) : empiricalCdfOfFintype x t ≤ 1 :=
  cdf_le_one _ t

/-- As $t \to -\infty$, `empiricalCdfOfFintype x t` converges to $0$. -/
theorem tendsto_empiricalCdfOfFintype_atBot (x : κ → ℝ) :
    Tendsto (empiricalCdfOfFintype x) atBot (𝓝 0) :=
  tendsto_cdf_atBot _

/-- As $t \to +\infty$, `empiricalCdfOfFintype x t` converges to $1$. -/
theorem tendsto_empiricalCdfOfFintype_atTop (x : κ → ℝ) :
    Tendsto (empiricalCdfOfFintype x) atTop (𝓝 1) :=
  tendsto_cdf_atTop _

/-- Reindexing a nonempty finite sample along an equivalence $e : \kappa' \simeq \kappa$ leaves its
empirical distribution function unchanged. -/
@[simp]
theorem empiricalCdfOfFintype_comp_equiv (e : κ' ≃ κ) (x : κ → ℝ) :
    empiricalCdfOfFintype (x ∘ e) = empiricalCdfOfFintype x := by
  rw [empiricalCdfOfFintype_def, empiricalCdfOfFintype_def,
    TauCeti.Probability.empiricalMeasureOfFintype_comp_equiv]

/-- For every fixed threshold $t \in \mathbb{R}$, evaluating `empiricalCdfOfFintype x t` defines a
Borel measurable map $(\kappa \to \mathbb{R}) \to \mathbb{R}$. -/
theorem measurable_empiricalCdfOfFintype_apply (t : ℝ) :
    Measurable (fun x : κ → ℝ ↦ empiricalCdfOfFintype x t) := by
  simp_rw [empiricalCdfOfFintype_apply]
  exact measurable_const.mul (Finset.measurable_sum Finset.univ fun i _ ↦
    (measurable_const.indicator measurableSet_Iic).comp (measurable_pi_apply i))

end EmpiricalCdfDefs

section EmpiricalCdfSequence

/-- The $(n + 1)$-sample empirical cumulative distribution function $\hat{F}_{x, n}$ of the initial
prefix $(x_0, \dots, x_n)$ of a real sequence $x : \mathbb{N} \to \mathbb{R}$, packaged as a
`StieltjesFunction ℝ`. -/
def empiricalCdf (x : ℕ → ℝ) (n : ℕ) : StieltjesFunction ℝ :=
  cdf (TauCeti.Probability.empiricalMeasure x n : Measure ℝ)

/-- Unfolding identity expressing `empiricalCdf x n` as the cumulative distribution function of
`TauCeti.Probability.empiricalMeasure x n`. -/
lemma empiricalCdf_def (x : ℕ → ℝ) (n : ℕ) :
    empiricalCdf x n = cdf (TauCeti.Probability.empiricalMeasure x n : Measure ℝ) :=
  rfl

/-- Sequence empirical distribution functions agree with `empiricalCdfOfFintype` restricted to
`Fin (n + 1)`. -/
theorem empiricalCdf_eq_empiricalCdfOfFintype (x : ℕ → ℝ) (n : ℕ) :
    empiricalCdf x n = empiricalCdfOfFintype (fun i : Fin (n + 1) ↦ x i) := by
  have hmeas : (TauCeti.Probability.empiricalMeasure x n : Measure ℝ) =
      (TauCeti.Probability.empiricalMeasureOfFintype (fun i : Fin (n + 1) ↦ x i) : Measure ℝ) := by
    rw [TauCeti.Probability.empiricalMeasure_toMeasure,
      TauCeti.Probability.empiricalMeasureOfFintype_toMeasure, Fintype.card_fin]
    exact (Fin.sum_univ_eq_sum_range _ (n + 1)).symm
  rw [empiricalCdf_def, empiricalCdfOfFintype_def, hmeas]

/-- Pointwise evaluation of `empiricalCdf x n` at threshold $t \in \mathbb{R}$ as the prefix
indicator average $(n + 1)^{-1} \sum_{i = 0}^n \mathbf{1}_{(-\infty, t]}(x_i)$. -/
@[simp, grind =]
lemma empiricalCdf_apply (x : ℕ → ℝ) (n : ℕ) (t : ℝ) :
    empiricalCdf x n t =
      ((n + 1 : ℕ) : ℝ)⁻¹ *
        ∑ i ∈ Finset.range (n + 1), (Set.Iic t).indicator (1 : ℝ → ℝ) (x i) := by
  rw [empiricalCdf_eq_empiricalCdfOfFintype, empiricalCdfOfFintype_apply, Fintype.card_fin,
    Fin.sum_univ_eq_sum_range (fun i ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (x i))]

end EmpiricalCdfSequence

section EmpiricalCdfMoments

variable {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ]
  {Q : Measure ℝ} [IsProbabilityMeasure Q]
  {κ : Type*} [Fintype κ] [Nonempty κ] {X : κ → Ω → ℝ}

private lemma memLp_indicator_Iic {Y : Ω → ℝ} (hY : Measurable Y) (t : ℝ) (p : ℝ≥0∞) :
    MemLp (fun ω ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (Y ω)) p μ := by
  refine MemLp.of_bound
    ((measurable_const.indicator measurableSet_Iic).comp hY).aestronglyMeasurable 1
    (ae_of_all _ fun ω ↦ ?_)
  by_cases h : Y ω ≤ t <;> simp [h]

omit [IsProbabilityMeasure μ] in
private lemma integral_indicator_Iic_eq_cdf {Y : Ω → ℝ} (hY : Measurable Y)
    (hmap : μ.map Y = Q) (t : ℝ) :
    ∫ ω, (Set.Iic t).indicator (1 : ℝ → ℝ) (Y ω) ∂μ = cdf Q t := by
  have hpre : (fun ω ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (Y ω)) =
      (Y ⁻¹' Set.Iic t).indicator (1 : Ω → ℝ) := by
    ext ω
    by_cases h : Y ω ≤ t <;> simp [h]
  rw [hpre, integral_indicator_one (hY measurableSet_Iic),
    ← map_measureReal_apply hY measurableSet_Iic, hmap, cdf_eq_real]

private lemma covariance_indicator_Iic_self {Y : Ω → ℝ} (hY : Measurable Y)
    (hmap : μ.map Y = Q) (s t : ℝ) :
    cov[fun ω ↦ (Set.Iic s).indicator (1 : ℝ → ℝ) (Y ω),
        fun ω ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (Y ω); μ] =
      cdf Q (min s t) - cdf Q s * cdf Q t := by
  rw [covariance_eq_sub (memLp_indicator_Iic hY s 2) (memLp_indicator_Iic hY t 2)]
  have hmul : (fun ω ↦ (Set.Iic s).indicator (1 : ℝ → ℝ) (Y ω)) *
      (fun ω ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (Y ω)) =
      fun ω ↦ (Set.Iic (min s t)).indicator (1 : ℝ → ℝ) (Y ω) := by
    ext ω
    simp only [Pi.mul_apply, Set.indicator_apply, Set.mem_Iic, Pi.one_apply, le_min_iff]
    by_cases hs : Y ω ≤ s <;> by_cases ht : Y ω ≤ t <;> simp [hs, ht]
  rw [hmul, integral_indicator_Iic_eq_cdf hY hmap (min s t),
    integral_indicator_Iic_eq_cdf hY hmap s, integral_indicator_Iic_eq_cdf hY hmap t]

/-- For measurable real random variables $(X_i)_{i \in \kappa}$ on a probability space $(\Omega,
\mu)$, the empirical distribution function evaluated at any threshold $t \in \mathbb{R}$ belongs to
$L^2(\mu)$. -/
theorem memLp_empiricalCdfOfFintype (hX : ∀ i, Measurable (X i)) (t : ℝ) :
    MemLp (fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t) 2 μ := by
  have hm : Measurable (fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t) :=
    (measurable_empiricalCdfOfFintype_apply t).comp (measurable_pi_iff.mpr hX)
  refine MemLp.of_bound hm.aestronglyMeasurable 1 (ae_of_all _ fun ω ↦ ?_)
  rw [Real.norm_of_nonneg (empiricalCdfOfFintype_nonneg _ t)]
  exact empiricalCdfOfFintype_le_one _ t

/-- For measurable real random variables $(X_i)_{i \in \kappa}$ on a probability space $(\Omega,
\mu)$, the empirical distribution function evaluated at any threshold $t \in \mathbb{R}$ is Bochner
integrable. -/
theorem integrable_empiricalCdfOfFintype (hX : ∀ i, Measurable (X i)) (t : ℝ) :
    Integrable (fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t) μ :=
  (memLp_empiricalCdfOfFintype hX t).integrable one_le_two

/-- Unbiasedness of the empirical distribution function: if each $X_i$ is measurable with marginal
law $\mu \circ X_i^{-1} = Q$, then $\mathbb{E}[\hat{F}_X(t)] = F_Q(t)$ for every $t \in \mathbb{R}$.
-/
theorem integral_empiricalCdfOfFintype (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q) (t : ℝ) :
    ∫ ω, empiricalCdfOfFintype (fun i ↦ X i ω) t ∂μ = cdf Q t := by
  simp_rw [empiricalCdfOfFintype_apply]
  rw [integral_const_mul, integral_finsetSum Finset.univ fun i _ ↦
    (memLp_indicator_Iic (hX i) t 1).integrable le_rfl]
  simp_rw [integral_indicator_Iic_eq_cdf (hX _) (hmap _) t, Finset.sum_const, Finset.card_univ,
    nsmul_eq_mul]
  have hcard_ne : ((Fintype.card κ : ℕ) : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  exact inv_mul_cancel_left₀ hcard_ne (cdf Q t)

/-- Exact finite-sample covariance kernel of the empirical distribution function: if $(X_i)_{i \in
\kappa}$ are pairwise independent measurable random variables with common marginal law $Q$, then
$\mathrm{Cov}(\hat{F}_X(s), \hat{F}_X(t)) = (F_Q(\min(s, t)) - F_Q(s) F_Q(t)) / |\kappa|$. -/
theorem covariance_empiricalCdfOfFintype (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) (s t : ℝ) :
    cov[fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) s,
        fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t; μ] =
      (cdf Q (min s t) - cdf Q s * cdf Q t) / (Fintype.card κ : ℝ) := by
  classical
  simp_rw [empiricalCdfOfFintype_apply]
  rw [covariance_const_mul_left, covariance_const_mul_right,
    covariance_fun_sum_fun_sum (fun i ↦ memLp_indicator_Iic (hX i) s 2)
      (fun j ↦ memLp_indicator_Iic (hX j) t 2)]
  have hdiag : ∀ i : κ,
      (∑ j : κ, cov[fun ω ↦ (Set.Iic s).indicator (1 : ℝ → ℝ) (X i ω),
                    fun ω ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (X j ω); μ]) =
        cdf Q (min s t) - cdf Q s * cdf Q t := by
    intro i
    rw [Finset.sum_eq_single i]
    · exact covariance_indicator_Iic_self (hX i) (hmap i) s t
    · intro j _ hji
      have hij : IndepFun (fun ω ↦ (Set.Iic s).indicator (1 : ℝ → ℝ) (X i ω))
          (fun ω ↦ (Set.Iic t).indicator (1 : ℝ → ℝ) (X j ω)) μ :=
        (hindep hji.symm).comp (measurable_const.indicator measurableSet_Iic)
          (measurable_const.indicator measurableSet_Iic)
      exact hij.covariance_eq_zero (memLp_indicator_Iic (hX i) s 2)
        (memLp_indicator_Iic (hX j) t 2)
    · simp
  simp_rw [hdiag, Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  have hcard_ne : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  field_simp

/-- Exact finite-sample variance of the empirical distribution function: under pairwise
independence with common marginal law $Q$, $\mathrm{Var}(\hat{F}_X(t)) = F_Q(t)(1 - F_Q(t)) /
|\kappa|$. -/
theorem variance_empiricalCdfOfFintype (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) (t : ℝ) :
    Var[fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t; μ] =
      cdf Q t * (1 - cdf Q t) / (Fintype.card κ : ℝ) := by
  have hm : AEMeasurable (fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t) μ :=
    ((measurable_empiricalCdfOfFintype_apply t).comp (measurable_pi_iff.mpr hX)).aemeasurable
  rw [← covariance_self hm, covariance_empiricalCdfOfFintype hX hmap hindep t t, min_self]
  ring

/-- Exact pointwise mean squared error of the empirical distribution function: under pairwise
independence with common marginal law $Q$,
$\mathbb{E}[(\hat{F}_X(t) - F_Q(t))^2] = F_Q(t)(1 - F_Q(t)) / |\kappa|$. -/
theorem integral_sq_empiricalCdfOfFintype_sub_cdf (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) (t : ℝ) :
    ∫ ω, (empiricalCdfOfFintype (fun i ↦ X i ω) t - cdf Q t) ^ 2 ∂μ =
      cdf Q t * (1 - cdf Q t) / (Fintype.card κ : ℝ) := by
  have hm : AEMeasurable (fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t) μ :=
    ((measurable_empiricalCdfOfFintype_apply t).comp (measurable_pi_iff.mpr hX)).aemeasurable
  rw [← integral_empiricalCdfOfFintype hX hmap t, ← variance_eq_integral hm,
    integral_empiricalCdfOfFintype hX hmap t,
    variance_empiricalCdfOfFintype hX hmap hindep t]

/-- Universal distribution-free variance bound $\mathrm{Var}(\hat{F}_X(t)) \le (4|\kappa|)^{-1}$
for pairwise independent observations with common marginal law $Q$. -/
theorem variance_empiricalCdfOfFintype_le (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) (t : ℝ) :
    Var[fun ω ↦ empiricalCdfOfFintype (fun i ↦ X i ω) t; μ] ≤
      1 / (4 * (Fintype.card κ : ℝ)) := by
  rw [variance_empiricalCdfOfFintype hX hmap hindep t]
  have hcard_pos : (0 : ℝ) < Fintype.card κ := mod_cast Fintype.card_pos
  have hquad : cdf Q t * (1 - cdf Q t) ≤ 1 / 4 := by
    have hsq : 0 ≤ (cdf Q t - 1 / 2) ^ 2 := sq_nonneg _
    linarith
  rw [div_le_div_iff₀ hcard_pos (by positivity)]
  nlinarith

/-- Universal distribution-free pointwise mean squared error bound
$\mathbb{E}[(\hat{F}_X(t) - F_Q(t))^2] \le (4|\kappa|)^{-1}$ under pairwise independence. -/
theorem integral_sq_empiricalCdfOfFintype_sub_cdf_le (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) (t : ℝ) :
    ∫ ω, (empiricalCdfOfFintype (fun i ↦ X i ω) t - cdf Q t) ^ 2 ∂μ ≤
      1 / (4 * (Fintype.card κ : ℝ)) := by
  rw [integral_sq_empiricalCdfOfFintype_sub_cdf hX hmap hindep t,
    ← variance_empiricalCdfOfFintype hX hmap hindep t]
  exact variance_empiricalCdfOfFintype_le hX hmap hindep t

end EmpiricalCdfMoments

/-! ### Kolmogorov–Smirnov Uniform Distance and Sub-Gaussian Concentration -/

section KolmogorovSmirnovDist

/-- The Kolmogorov–Smirnov uniform distance between `ProbabilityTheory.cdf μ` and
`ProbabilityTheory.cdf ν` on `ℝ`, agreeing with $\sup_{t \in \mathbb{R}} |\mu((-\infty, t]) -
\nu((-\infty, t])|$ on Borel probability measures and totalized to all `Measure ℝ` via
`ProbabilityTheory.cdf`. -/
def kolmogorovSmirnovDist (μ ν : Measure ℝ) : ℝ :=
  sSup (Set.range fun t : ℝ ↦ |cdf μ t - cdf ν t|)

/-- Unfolding identity for `kolmogorovSmirnovDist`. -/
lemma kolmogorovSmirnovDist_def (μ ν : Measure ℝ) :
    kolmogorovSmirnovDist μ ν = sSup (Set.range fun t : ℝ ↦ |cdf μ t - cdf ν t|) :=
  rfl

private lemma abs_cdf_sub_le_one (μ ν : Measure ℝ) (t : ℝ) : |cdf μ t - cdf ν t| ≤ 1 :=
  abs_sub_le_iff.mpr
    ⟨by linarith [cdf_le_one μ t, cdf_nonneg ν t],
     by linarith [cdf_le_one ν t, cdf_nonneg μ t]⟩

private lemma bddAbove_range_abs_cdf_sub (μ ν : Measure ℝ) :
    BddAbove (Set.range fun t : ℝ ↦ |cdf μ t - cdf ν t|) := by
  refine ⟨1, ?_⟩
  rintro _ ⟨t, rfl⟩
  exact abs_cdf_sub_le_one μ ν t

/-- At every threshold $t \in \mathbb{R}$, `|cdf μ t - cdf ν t|` is bounded above by
`kolmogorovSmirnovDist μ ν`. -/
theorem abs_cdf_sub_le_kolmogorovSmirnovDist (μ ν : Measure ℝ) (t : ℝ) :
    |cdf μ t - cdf ν t| ≤ kolmogorovSmirnovDist μ ν :=
  le_csSup (bddAbove_range_abs_cdf_sub μ ν) ⟨t, rfl⟩

/-- Least-upper-bound characterization: `kolmogorovSmirnovDist μ ν ≤ c` holds if and only if
`|cdf μ t - cdf ν t| ≤ c` for every $t \in \mathbb{R}$. -/
theorem kolmogorovSmirnovDist_le_iff {μ ν : Measure ℝ} {c : ℝ} :
    kolmogorovSmirnovDist μ ν ≤ c ↔ ∀ t : ℝ, |cdf μ t - cdf ν t| ≤ c := by
  constructor
  · intro h t
    exact (abs_cdf_sub_le_kolmogorovSmirnovDist μ ν t).trans h
  · intro h
    refine csSup_le (Set.range_nonempty _) ?_
    rintro _ ⟨t, rfl⟩
    exact h t

/-- `kolmogorovSmirnovDist μ ν` is nonnegative for all measures $\mu, \nu$ on $\mathbb{R}$
(inheriting $[0, 1]$ bounds from `ProbabilityTheory.cdf`). -/
theorem kolmogorovSmirnovDist_nonneg (μ ν : Measure ℝ) :
    0 ≤ kolmogorovSmirnovDist μ ν :=
  (abs_nonneg _).trans (abs_cdf_sub_le_kolmogorovSmirnovDist μ ν 0)

/-- `kolmogorovSmirnovDist μ ν ≤ 1` for all measures $\mu, \nu$ on $\mathbb{R}$, since
`ProbabilityTheory.cdf` takes values in $[0, 1]$ on all `Measure ℝ` (agreeing with
$\mu((-\infty, \cdot])$ on Borel probability measures). -/
theorem kolmogorovSmirnovDist_le_one (μ ν : Measure ℝ) :
    kolmogorovSmirnovDist μ ν ≤ 1 :=
  kolmogorovSmirnovDist_le_iff.mpr (abs_cdf_sub_le_one μ ν)

/-- `kolmogorovSmirnovDist μ μ = 0` for every measure $\mu$ on $\mathbb{R}$. -/
@[simp, grind =]
theorem kolmogorovSmirnovDist_self (μ : Measure ℝ) :
    kolmogorovSmirnovDist μ μ = 0 := by
  apply le_antisymm _ (kolmogorovSmirnovDist_nonneg μ μ)
  rw [kolmogorovSmirnovDist_le_iff]
  intro t
  simp

/-- Symmetry of `kolmogorovSmirnovDist` on `Measure ℝ` via `ProbabilityTheory.cdf`. -/
theorem kolmogorovSmirnovDist_comm (μ ν : Measure ℝ) :
    kolmogorovSmirnovDist μ ν = kolmogorovSmirnovDist ν μ := by
  simp_rw [kolmogorovSmirnovDist_def, abs_sub_comm]

/-- Triangle inequality for `kolmogorovSmirnovDist` across any three measures $\mu, \nu, \rho$ on
$\mathbb{R}$ via `ProbabilityTheory.cdf`. -/
theorem kolmogorovSmirnovDist_triangle (μ ν ρ : Measure ℝ) :
    kolmogorovSmirnovDist μ ρ ≤ kolmogorovSmirnovDist μ ν + kolmogorovSmirnovDist ν ρ := by
  rw [kolmogorovSmirnovDist_le_iff]
  intro t
  calc
    |cdf μ t - cdf ρ t| ≤ |cdf μ t - cdf ν t| + |cdf ν t - cdf ρ t| := abs_sub_le _ _ _
    _ ≤ kolmogorovSmirnovDist μ ν + kolmogorovSmirnovDist ν ρ :=
      add_le_add (abs_cdf_sub_le_kolmogorovSmirnovDist μ ν t)
        (abs_cdf_sub_le_kolmogorovSmirnovDist ν ρ t)

/-- Reverse triangle inequality for `kolmogorovSmirnovDist` on `Measure ℝ`:
`|kolmogorovSmirnovDist μ ρ - kolmogorovSmirnovDist ν ρ| ≤ kolmogorovSmirnovDist μ ν`. -/
theorem abs_kolmogorovSmirnovDist_sub_le (μ ν ρ : Measure ℝ) :
    |kolmogorovSmirnovDist μ ρ - kolmogorovSmirnovDist ν ρ| ≤ kolmogorovSmirnovDist μ ν := by
  rw [abs_sub_le_iff]
  refine ⟨?_, ?_⟩
  · linarith [kolmogorovSmirnovDist_triangle μ ν ρ]
  · linarith [kolmogorovSmirnovDist_triangle ν μ ρ, kolmogorovSmirnovDist_comm μ ν]

/-- Countable rational supremum representation: by right-continuity of `ProbabilityTheory.cdf` and
density of $\mathbb{Q}$ in $\mathbb{R}$, `kolmogorovSmirnovDist μ ν` equals
`sSup (Set.range fun q : ℚ ↦ |cdf μ q - cdf ν q|)`. -/
theorem kolmogorovSmirnovDist_eq_sSup_rat (μ ν : Measure ℝ) :
    kolmogorovSmirnovDist μ ν = sSup (Set.range fun q : ℚ ↦ |cdf μ q - cdf ν q|) := by
  have hbddQ : BddAbove (Set.range fun q : ℚ ↦ |cdf μ q - cdf ν q|) := by
    refine ⟨1, ?_⟩
    rintro _ ⟨q, rfl⟩
    exact abs_cdf_sub_le_one μ ν q
  apply le_antisymm
  · rw [kolmogorovSmirnovDist_le_iff]
    intro t
    obtain ⟨u, _, hu_gt, hu_lim⟩ := exists_seq_strictAnti_tendsto t
    choose q hq1 hq2 using fun k ↦ exists_rat_btwn (hu_gt k)
    have hq_lim : Tendsto (fun k ↦ (q k : ℝ)) atTop (𝓝[≥] t) :=
      tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
        (tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hu_lim
          (fun k ↦ (hq1 k).le) (fun k ↦ (hq2 k).le))
        (Eventually.of_forall fun k ↦ (hq1 k).le)
    have hμ_lim : Tendsto (fun k ↦ cdf μ (q k)) atTop (𝓝 (cdf μ t)) :=
      ((cdf μ).right_continuous t).tendsto.comp hq_lim
    have hν_lim : Tendsto (fun k ↦ cdf ν (q k)) atTop (𝓝 (cdf ν t)) :=
      ((cdf ν).right_continuous t).tendsto.comp hq_lim
    exact le_of_tendsto (hμ_lim.sub hν_lim).abs
      (Eventually.of_forall fun k ↦ le_csSup hbddQ ⟨q k, rfl⟩)
  · refine csSup_le (Set.range_nonempty _) ?_
    rintro _ ⟨q, rfl⟩
    exact abs_cdf_sub_le_kolmogorovSmirnovDist μ ν q

/-- For any nonempty finite index set $\kappa$ and target Borel measure $\nu$ on $\mathbb{R}$, the
empirical Kolmogorov–Smirnov functional $x \mapsto D_{\mathrm{KS}}(\hat{P}_x, \nu)$ is Borel
measurable on $\mathbb{R}^\kappa$. -/
theorem measurable_kolmogorovSmirnovDist_empiricalMeasureOfFintype
    {κ : Type*} [Fintype κ] [Nonempty κ] (ν : Measure ℝ) :
    Measurable (fun x : κ → ℝ ↦
      kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) ν) := by
  simp_rw [kolmogorovSmirnovDist_eq_sSup_rat, sSup_range]
  refine Measurable.iSup fun q : ℚ ↦ ?_
  exact continuous_abs.measurable.comp
    ((measurable_empiricalCdfOfFintype_apply (q : ℝ)).sub measurable_const)

/-- Identity of indiscernibles for Borel probability measures on $\mathbb{R}$:
$D_{\mathrm{KS}}(\mu, \nu) = 0$ holds if and only if $\mu = \nu$. -/
@[simp, grind =]
theorem kolmogorovSmirnovDist_eq_zero_iff {μ ν : Measure ℝ}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν] :
    kolmogorovSmirnovDist μ ν = 0 ↔ μ = ν := by
  constructor
  · intro h
    apply Measure.eq_of_cdf
    ext t
    have hle : |cdf μ t - cdf ν t| ≤ 0 :=
      h ▸ abs_cdf_sub_le_kolmogorovSmirnovDist μ ν t
    exact sub_eq_zero.mp (abs_nonpos_iff.mp hle)
  · rintro rfl
    exact kolmogorovSmirnovDist_self μ

/-- Explicit separation witness on $\mathbb{R}$: the Dirac probability measures at $0$ and $1$
achieve the maximal Kolmogorov–Smirnov distance $1$. -/
@[simp]
theorem kolmogorovSmirnovDist_dirac_zero_dirac_one :
    kolmogorovSmirnovDist (Measure.dirac (0 : ℝ)) (Measure.dirac (1 : ℝ)) = 1 := by
  apply le_antisymm (kolmogorovSmirnovDist_le_one _ _)
  have h0 : cdf (Measure.dirac (0 : ℝ)) 0 = 1 := by
    rw [cdf_eq_real, measureReal_def, Measure.dirac_apply' _ measurableSet_Iic]
    simp
  have h1 : cdf (Measure.dirac (1 : ℝ)) 0 = 0 := by
    rw [cdf_eq_real, measureReal_def, Measure.dirac_apply' _ measurableSet_Iic]
    simp
  have hle := abs_cdf_sub_le_kolmogorovSmirnovDist
    (Measure.dirac (0 : ℝ)) (Measure.dirac (1 : ℝ)) 0
  rwa [h0, h1, sub_zero, abs_one] at hle

/-- Non-degeneracy witness: there exist Borel probability measures $\mu, \nu$ on the nontrivial
real line attaining $D_{\mathrm{KS}}(\mu, \nu) = 1 > 0$. -/
theorem exists_kolmogorovSmirnovDist_eq_one :
    ∃ μ ν : Measure ℝ, IsProbabilityMeasure μ ∧ IsProbabilityMeasure ν ∧
      kolmogorovSmirnovDist μ ν = 1 :=
  ⟨Measure.dirac 0, Measure.dirac 1, inferInstance, inferInstance,
   kolmogorovSmirnovDist_dirac_zero_dirac_one⟩

/-- Uniform half-open interval mass control: for Borel probability measures $\mu, \nu$ on
$\mathbb{R}$ and endpoints $a \le b$, $|\mu((a, b]) - \nu((a, b])| \le 2 D_{\mathrm{KS}}(\mu, \nu)$.
-/
theorem abs_measureReal_Ioc_sub_le_two_mul_kolmogorovSmirnovDist
    (μ ν : Measure ℝ) [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    {a b : ℝ} (hab : a ≤ b) :
    |μ.real (Set.Ioc a b) - ν.real (Set.Ioc a b)| ≤ 2 * kolmogorovSmirnovDist μ ν := by
  rw [μ.measureReal_Ioc_eq_cdf_sub hab, ν.measureReal_Ioc_eq_cdf_sub hab]
  have hsplit : (cdf μ b - cdf μ a) - (cdf ν b - cdf ν a) =
      (cdf μ b - cdf ν b) - (cdf μ a - cdf ν a) := by ring
  rw [hsplit]
  calc
    |(cdf μ b - cdf ν b) - (cdf μ a - cdf ν a)|
      ≤ |cdf μ b - cdf ν b| + |cdf μ a - cdf ν a| := abs_sub _ _
    _ ≤ kolmogorovSmirnovDist μ ν + kolmogorovSmirnovDist μ ν :=
      add_le_add (abs_cdf_sub_le_kolmogorovSmirnovDist μ ν b)
        (abs_cdf_sub_le_kolmogorovSmirnovDist μ ν a)
    _ = 2 * kolmogorovSmirnovDist μ ν := by ring

end KolmogorovSmirnovDist

section McDiarmidConcentration

variable {κ : Type*} [Fintype κ] [Nonempty κ]

/-- Modifying at most a single coordinate $i \in \kappa$ of $x \in \mathbb{R}^\kappa$ moves the
empirical probability measure by at most $|\kappa|^{-1}$ in Kolmogorov–Smirnov distance. -/
theorem kolmogorovSmirnovDist_empiricalMeasureOfFintype_le_inv_card
    {i : κ} {x x' : κ → ℝ} (h : ∀ j, j ≠ i → x j = x' j) :
    kolmogorovSmirnovDist
        (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ)
        (TauCeti.Probability.empiricalMeasureOfFintype x' : Measure ℝ) ≤
      1 / (Fintype.card κ : ℝ) := by
  classical
  rw [kolmogorovSmirnovDist_le_iff]
  intro t
  change |empiricalCdfOfFintype x t - empiricalCdfOfFintype x' t| ≤ 1 / (Fintype.card κ : ℝ)
  rw [empiricalCdfOfFintype_apply, empiricalCdfOfFintype_apply, ← mul_sub,
    ← Finset.sum_sub_distrib]
  have hsum : (∑ j : κ, ((Set.Iic t).indicator (1 : ℝ → ℝ) (x j) -
        (Set.Iic t).indicator (1 : ℝ → ℝ) (x' j))) =
      (Set.Iic t).indicator (1 : ℝ → ℝ) (x i) - (Set.Iic t).indicator (1 : ℝ → ℝ) (x' i) := by
    refine Finset.sum_eq_single i (fun j _ hji ↦ ?_) (by simp)
    rw [h j hji, sub_self]
  rw [hsum, abs_mul, abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg _)), one_div]
  have hind : |(Set.Iic t).indicator (1 : ℝ → ℝ) (x i) -
      (Set.Iic t).indicator (1 : ℝ → ℝ) (x' i)| ≤ 1 := by
    by_cases hxi : x i ≤ t <;> by_cases hxi' : x' i ≤ t <;> simp [hxi, hxi']
  exact (mul_le_mul_of_nonneg_left hind (inv_nonneg.mpr (Nat.cast_nonneg _))).trans_eq (mul_one _)

/-- Single-coordinate oscillation bound for the empirical Kolmogorov–Smirnov statistic: if
$x, x' \in \mathbb{R}^\kappa$ agree off coordinate $i$, then
$|D_{\mathrm{KS}}(\hat{P}_x, Q) - D_{\mathrm{KS}}(\hat{P}_{x'}, Q)| \le |\kappa|^{-1}$. -/
theorem abs_kolmogorovSmirnovDist_empiricalMeasureOfFintype_sub_le
    (Q : Measure ℝ) {i : κ} {x x' : κ → ℝ} (h : ∀ j, j ≠ i → x j = x' j) :
    |kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q -
        kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x' : Measure ℝ) Q| ≤
      1 / (Fintype.card κ : ℝ) :=
  (abs_kolmogorovSmirnovDist_sub_le _ _ Q).trans
    (kolmogorovSmirnovDist_empiricalMeasureOfFintype_le_inv_card h)

/-- Under any finite measure $\mu$ on $\mathbb{R}^\kappa$, the empirical Kolmogorov–Smirnov
functional $x \mapsto D_{\mathrm{KS}}(\hat{P}_x, Q)$ is Bochner integrable. -/
theorem integrable_kolmogorovSmirnovDist_empiricalMeasureOfFintype
    (Q : Measure ℝ) {μ : Measure (κ → ℝ)} [IsFiniteMeasure μ] :
    Integrable (fun x : κ → ℝ ↦
      kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q) μ := by
  refine (integrable_const (1 : ℝ)).mono'
    (measurable_kolmogorovSmirnovDist_empiricalMeasureOfFintype Q).aestronglyMeasurable
    (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_of_nonneg (kolmogorovSmirnovDist_nonneg _ _)]
  exact kolmogorovSmirnovDist_le_one _ _

/-- McDiarmid sub-Gaussian concentration of the centered empirical Kolmogorov–Smirnov statistic:
under the product probability measure $Q^{\otimes \kappa}$, the centered functional
$D_{\mathrm{KS}}(\hat{P}_x, Q) - \mathbb{E}[D_{\mathrm{KS}}(\hat{P}, Q)]$ has a sub-Gaussian
moment-generating function with variance proxy $(4|\kappa|)^{-1}$. -/
theorem hasSubgaussianMGF_kolmogorovSmirnovDist_empiricalMeasure
    (Q : Measure ℝ) [IsProbabilityMeasure Q] :
    HasSubgaussianMGF
      (fun x : κ → ℝ ↦
        kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q -
          ∫ y, kolmogorovSmirnovDist
            (TauCeti.Probability.empiricalMeasureOfFintype y : Measure ℝ) Q
            ∂Measure.pi (fun _ : κ ↦ Q))
      ((4 * (Fintype.card κ : ℝ≥0))⁻¹)
      (Measure.pi fun _ : κ ↦ Q) := by
  have hvar : (∑ _ : κ, ((1 / (Fintype.card κ : ℝ)).toNNReal ^ 2 / 4)) =
      (4 * (Fintype.card κ : ℝ≥0))⁻¹ := by
    have hne : (Fintype.card κ : ℝ≥0) ≠ 0 := mod_cast Fintype.card_ne_zero
    rw [Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
    ext
    push_cast
    rw [Real.coe_toNNReal _ (by positivity)]
    field_simp
  rw [← hvar]
  exact TauCeti.Probability.hasSubgaussianMGF_of_bounded_differences (fun _ : κ ↦ Q)
    (fun x : κ → ℝ ↦
      kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q)
    (measurable_kolmogorovSmirnovDist_empiricalMeasureOfFintype Q)
    (fun _ ↦ 1 / (Fintype.card κ : ℝ))
    (fun _ _ _ h ↦ abs_kolmogorovSmirnovDist_empiricalMeasureOfFintype_sub_le Q h)

/-- Explicit moment-generating function bound for the centered empirical Kolmogorov–Smirnov
statistic under $Q^{\otimes \kappa}$: for every $\lambda \in \mathbb{R}$,
$\mathbb{E}[\exp(\lambda (D_{\mathrm{KS}}(\hat{P}_x, Q) - \mathbb{E} D_{\mathrm{KS}}))] \le
\exp(\lambda^2 / (8|\kappa|))$. -/
theorem mgf_kolmogorovSmirnovDist_empiricalMeasureOfFintype_sub_le
    (Q : Measure ℝ) [IsProbabilityMeasure Q] (t : ℝ) :
    mgf (fun x : κ → ℝ ↦
        kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q -
          ∫ y, kolmogorovSmirnovDist
            (TauCeti.Probability.empiricalMeasureOfFintype y : Measure ℝ) Q
            ∂Measure.pi (fun _ : κ ↦ Q))
      (Measure.pi fun _ : κ ↦ Q) t ≤
      Real.exp (t ^ 2 / (8 * (Fintype.card κ : ℝ))) := by
  have hmgf := (hasSubgaussianMGF_kolmogorovSmirnovDist_empiricalMeasure
    (κ := κ) Q).mgf_le t
  have hcard_ne : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  have hexp : (((4 * (Fintype.card κ : ℝ≥0))⁻¹ : ℝ≥0) : ℝ) * t ^ 2 / 2 =
      t ^ 2 / (8 * (Fintype.card κ : ℝ)) := by
    push_cast
    field_simp
    ring
  rwa [hexp] at hmgf

/-- Distribution-free two-sided sub-Gaussian tail inequality for the empirical Kolmogorov–Smirnov
statistic around its expectation: for every $\varepsilon \ge 0$,
$Q^{\otimes \kappa}(|D_{\mathrm{KS}}(\hat{P}_x, Q) - \mathbb{E} D_{\mathrm{KS}}| \ge \varepsilon)
\le 2 \exp(-2 |\kappa| \varepsilon^2)$. -/
theorem measureReal_abs_kolmogorovSmirnovDist_sub_ge_le
    (Q : Measure ℝ) [IsProbabilityMeasure Q] {ε : ℝ} (hε : 0 ≤ ε) :
    (Measure.pi fun _ : κ ↦ Q).real
      {x : κ → ℝ | ε ≤
        |kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q -
          ∫ y, kolmogorovSmirnovDist
            (TauCeti.Probability.empiricalMeasureOfFintype y : Measure ℝ) Q
            ∂Measure.pi (fun _ : κ ↦ Q)|} ≤
      2 * Real.exp (-2 * (Fintype.card κ : ℝ) * ε ^ 2) := by
  set Z : (κ → ℝ) → ℝ := fun x ↦
    kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype x : Measure ℝ) Q -
      ∫ y, kolmogorovSmirnovDist (TauCeti.Probability.empiricalMeasureOfFintype y : Measure ℝ) Q
        ∂Measure.pi (fun _ : κ ↦ Q)
  have hsub : HasSubgaussianMGF Z ((4 * (Fintype.card κ : ℝ≥0))⁻¹) (Measure.pi fun _ : κ ↦ Q) :=
    hasSubgaussianMGF_kolmogorovSmirnovDist_empiricalMeasure Q
  have hcard_ne : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  have hexp : -ε ^ 2 / (2 * (((4 * (Fintype.card κ : ℝ≥0))⁻¹ : ℝ≥0) : ℝ)) =
      -2 * (Fintype.card κ : ℝ) * ε ^ 2 := by
    push_cast
    field_simp
    ring
  have h1 := hsub.measure_ge_le hε
  have h2 := hsub.neg.measure_ge_le hε
  rw [hexp] at h1 h2
  have hset : {x : κ → ℝ | ε ≤ |Z x|} ⊆ {x | ε ≤ Z x} ∪ {x | ε ≤ (-Z) x} := by
    intro x hx
    rcases le_abs.mp (Set.mem_ofPred_eq ▸ hx) with h | h
    · exact Or.inl h
    · exact Or.inr h
  calc
    (Measure.pi fun _ : κ ↦ Q).real {x : κ → ℝ | ε ≤ |Z x|}
      ≤ (Measure.pi fun _ : κ ↦ Q).real ({x | ε ≤ Z x} ∪ {x | ε ≤ (-Z) x}) :=
        measureReal_mono hset
    _ ≤ (Measure.pi fun _ : κ ↦ Q).real {x | ε ≤ Z x} +
          (Measure.pi fun _ : κ ↦ Q).real {x | ε ≤ (-Z) x} :=
        measureReal_union_le _ _
    _ ≤ Real.exp (-2 * (Fintype.card κ : ℝ) * ε ^ 2) +
          Real.exp (-2 * (Fintype.card κ : ℝ) * ε ^ 2) := add_le_add h1 h2
    _ = 2 * Real.exp (-2 * (Fintype.card κ : ℝ) * ε ^ 2) := by ring

end McDiarmidConcentration

/-! ### Quantile Grid Bracketing and the Glivenko–Cantelli Theorem -/

section GlivenkoCantelli

/-- Deterministic quantile-grid bracketing inequality for Kolmogorov–Smirnov distance: for any two
Borel probability measures $P, Q$ on $\mathbb{R}$ and any integer $m \ge 2$, the uniform distance
$D_{\mathrm{KS}}(P, Q)$ is bounded by $m^{-1}$ plus the maximum discrepancy of $P$ and $Q$ across
the closed and open lower rays at the $(m - 1)$ interior quantiles $q_Q(k / m)$ ($1 \le k < m$). -/
theorem kolmogorovSmirnovDist_le_inv_add_sup_quantile (P Q : Measure ℝ)
    [IsProbabilityMeasure P] [IsProbabilityMeasure Q] {m : ℕ} (hm : 2 ≤ m) :
    kolmogorovSmirnovDist P Q ≤
      1 / (m : ℝ) +
        (Finset.Ico 1 m).sup' (Finset.nonempty_Ico.mpr (by omega)) fun k ↦
          max |P.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ)))) -
                Q.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ))))|
              |P.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ)))) -
                Q.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ))))| := by
  have hm_pos : (0 : ℝ) < m := by exact_mod_cast (by omega : 0 < m)
  have hne : (Finset.Ico 1 m).Nonempty := Finset.nonempty_Ico.mpr (by omega)
  set f : ℕ → ℝ := fun k ↦
    max |P.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ)))) -
          Q.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ))))|
        |P.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ)))) -
          Q.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ))))|
  set Δ : ℝ := (Finset.Ico 1 m).sup' hne f
  set q : ℕ → ℝ := fun k ↦ Q.quantile ((k : ℝ) / (m : ℝ))
  have hq_mem : ∀ k, 1 ≤ k → k < m → (k : ℝ) / (m : ℝ) ∈ Set.Ioo (0 : ℝ) 1 := by
    intro k hk1 hkm
    have hk_pos : (0 : ℝ) < k := by exact_mod_cast (by omega : 0 < k)
    have hkm' : (k : ℝ) < m := by exact_mod_cast hkm
    exact ⟨div_pos hk_pos hm_pos, (div_lt_one hm_pos).mpr hkm'⟩
  have hq_Iio : ∀ k, 1 ≤ k → k < m → Q.real (Set.Iio (q k)) ≤ (k : ℝ) / (m : ℝ) :=
    fun k hk1 hkm ↦ Q.measureReal_Iio_quantile_le (hq_mem k hk1 hkm).1
  have hq_Iic : ∀ k, 1 ≤ k → k < m → (k : ℝ) / (m : ℝ) ≤ Q.real (Set.Iic (q k)) := by
    intro k hk1 hkm
    rw [← cdf_eq_real]
    exact Q.le_cdf_quantile (hq_mem k hk1 hkm).2
  have hf_Iic : ∀ k, 1 ≤ k → k < m → |P.real (Set.Iic (q k)) - Q.real (Set.Iic (q k))| ≤ Δ :=
    fun k hk1 hkm ↦ (le_max_left _ _).trans (Finset.le_sup' f (Finset.mem_Ico.mpr ⟨hk1, hkm⟩))
  have hf_Iio : ∀ k, 1 ≤ k → k < m → |P.real (Set.Iio (q k)) - Q.real (Set.Iio (q k))| ≤ Δ :=
    fun k hk1 hkm ↦ (le_max_right _ _).trans (Finset.le_sup' f (Finset.mem_Ico.mpr ⟨hk1, hkm⟩))
  rw [kolmogorovSmirnovDist_le_iff]
  intro t
  rw [cdf_eq_real P, cdf_eq_real Q]
  rcases lt_or_ge t (q 1) with ht1 | ht1
  · have hP_le : P.real (Set.Iic t) ≤ P.real (Set.Iio (q 1)) :=
      measureReal_mono (Set.Iic_subset_Iio.mpr ht1)
    have hq1_le : Q.real (Set.Iio (q 1)) ≤ 1 / (m : ℝ) := by
      simpa using hq_Iio 1 le_rfl (by omega)
    have hQ_le : Q.real (Set.Iic t) ≤ 1 / (m : ℝ) :=
      (measureReal_mono (Set.Iic_subset_Iio.mpr ht1)).trans hq1_le
    have hP_nonneg : 0 ≤ P.real (Set.Iic t) := measureReal_nonneg
    have hQ_nonneg : 0 ≤ Q.real (Set.Iic t) := measureReal_nonneg
    have hdiff1 := abs_le.mp (hf_Iio 1 le_rfl (by omega))
    exact abs_le.mpr ⟨by linarith, by linarith⟩
  · rcases le_or_gt (q (m - 1)) t with htm | htm
    · have hm1_ge : 1 ≤ m - 1 := by omega
      have hm1_lt : m - 1 < m := by omega
      rcases eq_or_lt_of_le htm with hteq | hgt
      · rw [← hteq]
        linarith [hf_Iic (m - 1) hm1_ge hm1_lt, div_nonneg zero_le_one hm_pos.le]
      · have hP_ge : P.real (Set.Iic (q (m - 1))) ≤ P.real (Set.Iic t) :=
          measureReal_mono (Set.Iic_subset_Iic.mpr hgt.le)
        have hQ_ge : ((m - 1 : ℕ) : ℝ) / (m : ℝ) ≤ Q.real (Set.Iic (q (m - 1))) :=
          hq_Iic (m - 1) hm1_ge hm1_lt
        have hQ_t : ((m - 1 : ℕ) : ℝ) / (m : ℝ) ≤ Q.real (Set.Iic t) :=
          hQ_ge.trans (measureReal_mono (Set.Iic_subset_Iic.mpr hgt.le))
        have hP_le1 : P.real (Set.Iic t) ≤ 1 := measureReal_le_one
        have hQ_le1 : Q.real (Set.Iic t) ≤ 1 := measureReal_le_one
        have h1_sub : 1 - ((m - 1 : ℕ) : ℝ) / (m : ℝ) = 1 / (m : ℝ) := by
          have hm1_le_m : 1 ≤ m := by omega
          rw [Nat.cast_sub hm1_le_m, Nat.cast_one]
          field_simp
          ring
        have hdiffm := abs_le.mp (hf_Iic (m - 1) hm1_ge hm1_lt)
        exact abs_le.mpr ⟨by linarith, by linarith⟩
    · have hS_ne : ((Finset.Ico 1 m).filter fun j ↦ q j ≤ t).Nonempty :=
        ⟨1, Finset.mem_filter.mpr ⟨Finset.mem_Ico.mpr ⟨le_rfl, by omega⟩, ht1⟩⟩
      let k := ((Finset.Ico 1 m).filter fun j ↦ q j ≤ t).max' hS_ne
      have hk_mem := Finset.max'_mem _ hS_ne
      rw [Finset.mem_filter, Finset.mem_Ico] at hk_mem
      have hk1 : 1 ≤ k := hk_mem.1.1
      have hkm1 : k < m - 1 := by
        by_contra hge
        have hkeq : k = m - 1 := by omega
        exact not_le_of_gt htm (hkeq ▸ hk_mem.2)
      have htk : q k ≤ t := hk_mem.2
      have htk1 : t < q (k + 1) := by
        by_contra hle
        push Not at hle
        have hk1_mem : k + 1 ∈ (Finset.Ico 1 m).filter fun j ↦ q j ≤ t :=
          Finset.mem_filter.mpr ⟨Finset.mem_Ico.mpr ⟨by omega, by omega⟩, hle⟩
        have hmax := Finset.le_max' _ (k + 1) hk1_mem
        omega
      rcases eq_or_lt_of_le htk with hteq | hgt
      · rw [← hteq]
        linarith [hf_Iic k hk1 (by omega), div_nonneg zero_le_one hm_pos.le]
      · have hP1 : P.real (Set.Iic (q k)) ≤ P.real (Set.Iic t) :=
          measureReal_mono (Set.Iic_subset_Iic.mpr hgt.le)
        have hP2 : P.real (Set.Iic t) ≤ P.real (Set.Iio (q (k + 1))) :=
          measureReal_mono (Set.Iic_subset_Iio.mpr htk1)
        have hQ1 : (k : ℝ) / (m : ℝ) ≤ Q.real (Set.Iic (q k)) := hq_Iic k hk1 (by omega)
        have hQ2 : Q.real (Set.Iio (q (k + 1))) ≤ ((k + 1 : ℕ) : ℝ) / (m : ℝ) :=
          hq_Iio (k + 1) (by omega) (by omega)
        have hQt1 : Q.real (Set.Iic (q k)) ≤ Q.real (Set.Iic t) :=
          measureReal_mono (Set.Iic_subset_Iic.mpr hgt.le)
        have hQt2 : Q.real (Set.Iic t) ≤ Q.real (Set.Iio (q (k + 1))) :=
          measureReal_mono (Set.Iic_subset_Iio.mpr htk1)
        have hstep : ((k + 1 : ℕ) : ℝ) / (m : ℝ) - (k : ℝ) / (m : ℝ) = 1 / (m : ℝ) := by
          push_cast
          field_simp
          ring
        have hd1 := abs_le.mp (hf_Iic k hk1 (by omega))
        have hd2 := abs_le.mp (hf_Iio (k + 1) (by omega) (by omega))
        exact abs_le.mpr ⟨by linarith, by linarith⟩

private lemma tendsto_empiricalMeasure_real_ae {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    [IsProbabilityMeasure μ] {Q : Measure ℝ}
    {X : ℕ → Ω → ℝ} (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ)
    {B : Set ℝ} (hB : MeasurableSet B) :
    ∀ᵐ ω ∂μ, Tendsto
      (fun n : ℕ ↦ (TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real B)
      atTop (𝓝 (Q.real B)) := by
  let Y : ℕ → Ω → ℝ := fun i ↦ B.indicator (1 : ℝ → ℝ) ∘ X i
  have hBm : Measurable (B.indicator (1 : ℝ → ℝ)) := measurable_const.indicator hB
  have hint0 : Integrable (Y 0) μ :=
    (integrable_const (1 : ℝ)).mono' (hBm.comp (hX 0)).aestronglyMeasurable
      (ae_of_all _ fun ω ↦ by by_cases h : X 0 ω ∈ B <;> simp [Y, h])
  have hindY : Pairwise fun i j ↦ IndepFun (Y i) (Y j) μ :=
    fun i j hij ↦ (hindep hij).comp hBm hBm
  have hidentY : ∀ i, IdentDistrib (Y i) (Y 0) μ μ := fun i ↦
    { aemeasurable_fst := (hBm.comp (hX i)).aemeasurable
      aemeasurable_snd := (hBm.comp (hX 0)).aemeasurable
      map_eq := by
        dsimp [Y]
        rw [← Measure.map_map hBm (hX i), ← Measure.map_map hBm (hX 0), hmap i, hmap 0] }
  have hmean : ∫ ω, Y 0 ω ∂μ = Q.real B := by
    have hpre : Y 0 = (X 0 ⁻¹' B).indicator (1 : Ω → ℝ) := by
      ext ω
      by_cases h : X 0 ω ∈ B <;> simp [Y, h]
    rw [hpre, integral_indicator_one (hX 0 hB), ← map_measureReal_apply (hX 0) hB, hmap 0]
  have hsl := strong_law_ae Y hint0 hindY hidentY
  rw [hmean] at hsl
  filter_upwards [hsl] with ω hω
  have hsucc : Tendsto (fun n : ℕ ↦ ((n + 1 : ℕ) : ℝ)⁻¹ • ∑ i ∈ Finset.range (n + 1), Y i ω)
      atTop (𝓝 (Q.real B)) :=
    hω.comp (tendsto_add_atTop_nat 1)
  refine hsucc.congr' (Eventually.of_forall fun n ↦ ?_)
  change ((n + 1 : ℕ) : ℝ)⁻¹ • ∑ i ∈ Finset.range (n + 1), Y i ω =
    (TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real B
  rw [smul_eq_mul, measureReal_def, TauCeti.Probability.empiricalMeasure_apply_toReal hB]
  rfl

/-- **Glivenko–Cantelli Theorem** under pairwise independence: for measurable real random variables
$(X_i)_{i \in \mathbb{N}}$ on a probability space $(\Omega, \mu)$ that are pairwise independent
with common marginal distribution $Q$, the empirical Kolmogorov–Smirnov distance
$D_{\mathrm{KS}}(\hat{P}_{X(\omega), n}, Q)$ converges to $0$ as $n \to \infty$ for $\mu$-almost
every $\omega \in \Omega$. -/
theorem tendsto_kolmogorovSmirnovDist_empiricalMeasure_ae {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {X : ℕ → Ω → ℝ} (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) :
    ∀ᵐ ω ∂μ, Tendsto
      (fun n : ℕ ↦ kolmogorovSmirnovDist
        (TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ) Q)
      atTop (𝓝 0) := by
  have hae_Iic : ∀ m k : ℕ, ∀ᵐ ω ∂μ,
      Tendsto (fun n : ℕ ↦
        |(TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real
            (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ)))) -
          Q.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ))))|) atTop (𝓝 0) := by
    intro m k
    filter_upwards [tendsto_empiricalMeasure_real_ae hX hmap hindep
      (measurableSet_Iic (a := Q.quantile ((k : ℝ) / (m : ℝ))))] with ω hω
    simpa using (hω.sub_const (Q.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ)))))).abs
  have hae_Iio : ∀ m k : ℕ, ∀ᵐ ω ∂μ,
      Tendsto (fun n : ℕ ↦
        |(TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real
            (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ)))) -
          Q.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ))))|) atTop (𝓝 0) := by
    intro m k
    filter_upwards [tendsto_empiricalMeasure_real_ae hX hmap hindep
      (measurableSet_Iio (a := Q.quantile ((k : ℝ) / (m : ℝ))))] with ω hω
    simpa using (hω.sub_const (Q.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ)))))).abs
  filter_upwards [ae_all_iff.mpr fun m ↦ ae_all_iff.mpr (hae_Iic m),
    ae_all_iff.mpr fun m ↦ ae_all_iff.mpr (hae_Iio m)] with ω hω_Iic hω_Iio
  rw [Metric.tendsto_atTop]
  intro ε hε
  obtain ⟨r, hr⟩ := exists_nat_gt (2 / ε)
  let m := max 2 r
  have hm2 : 2 ≤ m := le_max_left 2 r
  have hm_pos : (0 : ℝ) < m := by exact_mod_cast (by omega : 0 < m)
  have hrm : (r : ℝ) ≤ m := by exact_mod_cast le_max_right 2 r
  have h1m : 1 / (m : ℝ) < ε / 2 := by
    have h2ε : 2 / ε < (m : ℝ) := hr.trans_le hrm
    rw [div_lt_iff₀ hε] at h2ε
    rw [div_lt_iff₀ hm_pos]
    linarith
  have hall_ev : ∀ᶠ n : ℕ in atTop, ∀ k ∈ Finset.Ico 1 m,
      max |(TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real
              (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ)))) -
            Q.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ))))|
          |(TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real
              (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ)))) -
            Q.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ))))| < ε / 2 :=
    (Filter.eventually_all_finset (Finset.Ico 1 m)).mpr fun k _ ↦ by
      filter_upwards [(hω_Iic m k).eventually (gt_mem_nhds (half_pos hε)),
        (hω_Iio m k).eventually (gt_mem_nhds (half_pos hε))] with n hn1 hn2
      exact max_lt hn1 hn2
  obtain ⟨N, hN⟩ := eventually_atTop.mp hall_ev
  refine ⟨N, fun n hn ↦ ?_⟩
  have hks_le := kolmogorovSmirnovDist_le_inv_add_sup_quantile
    (TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ) Q hm2
  have hsup_lt : ((Finset.Ico 1 m).sup' (Finset.nonempty_Ico.mpr (by omega)) fun k ↦
      max |(TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real
              (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ)))) -
            Q.real (Set.Iic (Q.quantile ((k : ℝ) / (m : ℝ))))|
          |(TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure ℝ).real
              (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ)))) -
            Q.real (Set.Iio (Q.quantile ((k : ℝ) / (m : ℝ))))|) < ε / 2 := by
    rw [Finset.sup'_lt_iff]
    exact hN n hn
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (kolmogorovSmirnovDist_nonneg _ _)]
  linarith

/-- Uniform distribution-function formulation of the Glivenko–Cantelli theorem: for pairwise
independent measurable random variables $(X_i)_{i \in \mathbb{N}}$ with common marginal law $Q$,
$\sup_{t \in \mathbb{R}} |\hat{F}_{X(\omega), n}(t) - F_Q(t)| \to 0$ almost surely as $n \to
\infty$. -/
theorem tendsto_sSup_abs_empiricalCdf_sub_cdf_ae {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {X : ℕ → Ω → ℝ} (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = Q)
    (hindep : Pairwise fun i j ↦ IndepFun (X i) (X j) μ) :
    ∀ᵐ ω ∂μ, Tendsto
      (fun n : ℕ ↦ sSup (Set.range fun t : ℝ ↦ |empiricalCdf (fun i ↦ X i ω) n t - cdf Q t|))
      atTop (𝓝 0) := by
  simp_rw [empiricalCdf_def, ← kolmogorovSmirnovDist_def]
  exact tendsto_kolmogorovSmirnovDist_empiricalMeasure_ae hX hmap hindep

/-- Canonical countable-product specialization of the Glivenko–Cantelli theorem: for every Borel
probability measure $Q$ on $\mathbb{R}$, $\lim_{n \to \infty} D_{\mathrm{KS}}(\hat{P}_{x, n}, Q) =
0$ for $Q^{\otimes \mathbb{N}}$-almost every sequence $x \in \mathbb{R}^{\mathbb{N}}$. -/
theorem tendsto_kolmogorovSmirnovDist_infinitePi_ae
    (Q : Measure ℝ) [IsProbabilityMeasure Q] :
    ∀ᵐ x ∂(Measure.infinitePi fun _ : ℕ ↦ Q), Tendsto
      (fun n : ℕ ↦ kolmogorovSmirnovDist
        (TauCeti.Probability.empiricalMeasure x n : Measure ℝ) Q)
      atTop (𝓝 0) :=
  tendsto_kolmogorovSmirnovDist_empiricalMeasure_ae
    (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ Q) i).map_eq)
    (fun _ _ hij ↦ (TauCeti.Probability.iIndepFun_eval_infinitePi _).indepFun hij)

end GlivenkoCantelli

end ProbabilityTheory
