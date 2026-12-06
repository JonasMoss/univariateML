module

public import Mathlib.Probability.Distributions.Bernoulli
public import Mathlib.Topology.MetricSpace.Cover
public import TauCeti.Probability.Moments.SubGaussian.Basic

import TauCeti.Analysis.Normed.Group.Cover
import TauCeti.Analysis.Normed.Module.CoveringNumber
import TauCeti.MeasureTheory.Measure.Tail

/-!
# Sub-Gaussian Random Vectors, Finite Maximal Inequalities, and Metric Net Concentration

This module develops non-asymptotic moment bounds, Pisier's finite maximal inequalities, metric
$\varepsilon$-net norm discretization, and Euclidean norm concentration for scalar sub-Gaussian
random variables (`ProbabilityTheory.HasSubgaussianMGF`) and sub-Gaussian random vectors
(`ProbabilityTheory.IsSubgaussianVec`) in real inner product and Euclidean spaces, together with
constructive Rademacher separation witnesses on finite coin spaces.

## Main declarations

- `ProbabilityTheory.HasSubgaussianMGF.mono`, `ProbabilityTheory.HasSubgaussianMGF.integral_sq_le`,
  `ProbabilityTheory.HasSubgaussianMGF.variance_le`,
  `ProbabilityTheory.not_hasSubgaussianMGF_const_of_ne_zero`,
  `ProbabilityTheory.HasSubgaussianMGF.measure_abs_ge_eq_zero_of_zero`,
  `ProbabilityTheory.HasSubgaussianMGF.measure_abs_ge_le`,
  `ProbabilityTheory.HasSubgaussianMGF.measure_abs_gt_sqrt_le`: scalar moment bounds, zero-proxy
  vanishing, two-sided Chernoff tail decay, and division-free confidence thresholds.
- `ProbabilityTheory.measure_sup'_ge_le_of_hasSubgaussianMGF`,
  `ProbabilityTheory.measure_sup'_abs_ge_le_of_hasSubgaussianMGF`,
  `ProbabilityTheory.measure_sup'_abs_gt_sqrt_le_of_hasSubgaussianMGF`,
  `ProbabilityTheory.probReal_sup'_abs_le_sqrt_ge_of_hasSubgaussianMGF`,
  `ProbabilityTheory.integrable_sup'_of_hasSubgaussianMGF`,
  `ProbabilityTheory.integral_sup'_le_sqrt_of_hasSubgaussianMGF`,
  `ProbabilityTheory.integral_sup'_abs_le_sqrt_of_hasSubgaussianMGF`: Pisier's finite maximal
  inequality for tail probabilities and expectations.
- `ProbabilityTheory.IsSubgaussianVec`, `ProbabilityTheory.isSubgaussianVec_iff_forall_norm_le_one`,
  `ProbabilityTheory.IsSubgaussianVec.zero`, `ProbabilityTheory.IsSubgaussianVec.neg`,
  `ProbabilityTheory.IsSubgaussianVec.const_smul`,
  `ProbabilityTheory.IsSubgaussianVec.comp_linearIsometryEquiv`,
  `ProbabilityTheory.IsSubgaussianVec.sum_of_iIndepFun`,
  `ProbabilityTheory.isSubgaussianVec_euclideanSpace_of_iIndepFun`: sub-Gaussian random vectors in
  real inner product spaces and Euclidean coordinate assembly.
- `ProbabilityTheory.one_sub_mul_norm_le_sup'_inner_of_isCover_sphere`,
  `ProbabilityTheory.norm_le_div_sup'_inner_of_isCover_sphere`,
  `ProbabilityTheory.IsSubgaussianVec.measure_norm_ge_le_of_isCover_sphere`,
  `ProbabilityTheory.IsSubgaussianVec.integral_norm_le_of_isCover_sphere`,
  `ProbabilityTheory.exists_finset_isCover_closedBall_card_le`,
  `ProbabilityTheory.IsSubgaussianVec.integrable_norm_euclideanSpace`,
  `ProbabilityTheory.IsSubgaussianVec.integral_norm_le_two_mul_sqrt_euclideanSpace`,
  `ProbabilityTheory.IsSubgaussianVec.measure_norm_ge_le_five_pow_mul_exp`: metric-net norm
  discretization, volumetric covering of Euclidean balls, and sub-Gaussian norm concentration.
- `ProbabilityTheory.rademacherProductMeasure`, `ProbabilityTheory.rademacherEuclideanVec`,
  `ProbabilityTheory.isSubgaussianVec_rademacherEuclideanVec`,
  `ProbabilityTheory.exists_nontrivial_isSubgaussianVec`,
  `ProbabilityTheory.exists_nontrivial_not_isSubgaussianVec`: Rademacher separation witnesses.
-/

@[expose] public section

open MeasureTheory Real
open scoped ENNReal NNReal ProbabilityTheory Topology

namespace ProbabilityTheory

/-! ### 1. Scalar Sub-Gaussian Moments and Two-Sided Tail Decay -/

namespace HasSubgaussianMGF

section GeneralMeasure

variable {Ω : Type*} {mΩ : MeasurableSpace Ω} {μ : Measure Ω} {X : Ω → ℝ} {c c' : ℝ≥0}

/-- Any measure admitting a sub-Gaussian random variable is finite, because $\exp(0 \cdot X) = 1$
is integrable. -/
theorem isFiniteMeasure (h : HasSubgaussianMGF X c μ) : IsFiniteMeasure μ :=
  (integrable_const_iff_isFiniteMeasure (c := (1 : ℝ)) one_ne_zero).mp
    (by simpa using h.integrable_exp_mul 0)

/-- When the variance proxy vanishes ($c = 0$), the strict deviation event $\{|X| > 0\}$ has
measure zero. -/
theorem measure_abs_pos_eq_zero_of_zero (h : HasSubgaussianMGF X 0 μ) :
    μ {ω | 0 < |X ω|} = 0 := by
  rw [measure_eq_zero_iff_ae_notMem]
  filter_upwards [h.ae_eq_zero_of_hasSubgaussianMGF_zero] with ω hω; simp [hω]

/-- Sharp zero-proxy vanishing: if $X$ is $0$-sub-Gaussian under $\mu$, then
$\mu^{\mathrm{real}}\{|X| \ge \varepsilon\} = 0$ for every $\varepsilon > 0$. -/
theorem measure_abs_ge_eq_zero_of_zero (h : HasSubgaussianMGF X 0 μ) {ε : ℝ} (hε : 0 < ε) :
    μ.real {ω | ε ≤ |X ω|} = 0 := by
  have hnull : μ {ω | ε ≤ |X ω|} = 0 :=
    measure_mono_null (fun _ hω ↦ hε.trans_le hω) h.measure_abs_pos_eq_zero_of_zero
  simp [Measure.real, hnull]

/-- One-sided Chernoff tail bound for a $c$-sub-Gaussian function with strictly positive variance
proxy $c > 0$: for every $\varepsilon \ge 0$, $\mu^{\mathrm{real}}\{X \ge \varepsilon\} \le
\exp(-\varepsilon^2 / (2 c))$. -/
theorem measure_ge_le_of_pos (h : HasSubgaussianMGF X c μ) (hc : 0 < c) {ε : ℝ} (hε : 0 ≤ ε) :
    μ.real {ω | ε ≤ X ω} ≤ Real.exp (-ε ^ 2 / (2 * c)) := by
  have hfin := h.isFiniteMeasure; have hc' : (0 : ℝ) < c := mod_cast hc
  calc μ.real {ω | ε ≤ X ω}
    _ ≤ Real.exp (-(ε / c) * ε) * mgf X μ (ε / c) :=
      measure_ge_le_exp_mul_mgf ε (div_nonneg hε hc'.le) (h.integrable_exp_mul (ε / c))
    _ ≤ Real.exp (-(ε / c) * ε) * Real.exp (c * (ε / c) ^ 2 / 2) := by
      gcongr; exact h.mgf_le (ε / c)
    _ = Real.exp (-ε ^ 2 / (2 * c)) := by rw [← Real.exp_add]; congr 1; field_simp [hc'.ne']; ring

/-- Two-sided Chernoff tail bound: if $X$ is $c$-sub-Gaussian under $\mu$ with $c > 0$, then for
every $\varepsilon \ge 0$, $\mu^{\mathrm{real}}\{|X| \ge \varepsilon\} \le 2 \exp(-\varepsilon^2 /
(2 c))$. -/
theorem measure_abs_ge_le (h : HasSubgaussianMGF X c μ) (hc : 0 < c) {ε : ℝ} (hε : 0 ≤ ε) :
    μ.real {ω | ε ≤ |X ω|} ≤ 2 * Real.exp (-ε ^ 2 / (2 * c)) := by
  calc μ.real {ω | ε ≤ |X ω|}
    _ ≤ μ.real {ω | ε ≤ X ω} + μ.real {ω | ε ≤ -X ω} := TauCeti.measureReal_le_abs_le_add
    _ ≤ Real.exp (-ε ^ 2 / (2 * c)) + Real.exp (-ε ^ 2 / (2 * c)) :=
      add_le_add (h.measure_ge_le_of_pos hc hε) (h.neg.measure_ge_le_of_pos hc hε)
    _ = 2 * Real.exp (-ε ^ 2 / (2 * c)) := by ring

/-- Weak-inequality confidence-level tail bound when $c > 0$: for every $\delta \ge 0$,
$\mu^{\mathrm{real}}\{|X| \ge \sqrt{2 c (\log 2 + \delta)}\} \le \exp(-\delta)$. -/
theorem measure_abs_ge_sqrt_le (h : HasSubgaussianMGF X c μ) (hc : 0 < c) {δ : ℝ} (hδ : 0 ≤ δ) :
    μ.real {ω | √(2 * c * (Real.log 2 + δ)) ≤ |X ω|} ≤ Real.exp (-δ) := by
  have hc' : (0 : ℝ) < c := mod_cast hc; let τ : ℝ := √(2 * c * (Real.log 2 + δ))
  have hrad : 0 ≤ 2 * (c : ℝ) * (Real.log 2 + δ) :=
    mul_nonneg (mul_nonneg zero_le_two hc'.le) (add_nonneg (Real.log_nonneg one_le_two) hδ)
  calc μ.real {ω | τ ≤ |X ω|}
    _ ≤ 2 * Real.exp (-τ ^ 2 / (2 * c)) := h.measure_abs_ge_le hc (Real.sqrt_nonneg _)
    _ = 2 * Real.exp (-(Real.log 2 + δ)) := by congr 2; rw [Real.sq_sqrt hrad]; field_simp [hc'.ne']
    _ = Real.exp (-δ) := by rw [neg_add, Real.exp_add, Real.exp_neg, Real.exp_log zero_lt_two]; ring

/-- Division-free confidence-level tail bound valid for every variance proxy $c \ge 0$ and every
$\delta \ge 0$: setting $\tau := \sqrt{2 c (\log 2 + \delta)}$, one has
$\mu^{\mathrm{real}}\{|X| > \tau\} \le \exp(-\delta)$. -/
theorem measure_abs_gt_sqrt_le (h : HasSubgaussianMGF X c μ) {δ : ℝ} (hδ : 0 ≤ δ) :
    μ.real {ω | √(2 * c * (Real.log 2 + δ)) < |X ω|} ≤ Real.exp (-δ) := by
  have hfin : IsFiniteMeasure μ := h.isFiniteMeasure
  rcases eq_zero_or_pos c with rfl | hc
  · have hnull : μ {ω | √(2 * (0 : ℝ≥0) * (Real.log 2 + δ)) < |X ω|} = 0 := by
      simpa using h.measure_abs_pos_eq_zero_of_zero
    simp only [Measure.real, hnull, ENNReal.toReal_zero]; exact (Real.exp_pos _).le
  · have hsub : {ω | √(2 * c * (Real.log 2 + δ)) < |X ω|} ⊆
        {ω | √(2 * c * (Real.log 2 + δ)) ≤ |X ω|} := fun _ (hω : _ < _) ↦ hω.le
    exact (measureReal_mono hsub (measure_ne_top μ _)).trans (h.measure_abs_ge_sqrt_le hc hδ)

end GeneralMeasure

section ProbabilitySpace

variable {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ]
  {X : Ω → ℝ} {c : ℝ≥0}

/-- If $X$ has a $c$-sub-Gaussian moment-generating function on a probability space, then its
variance is at most $c$. -/
theorem variance_le (h : HasSubgaussianMGF X c μ) : Var[X; μ] ≤ c := by
  rw [variance_eq_sub (h.memLp 2), h.integral_eq_zero]; simpa using h.integral_sq_le

end ProbabilitySpace

end HasSubgaussianMGF

section ScalarCorollaries

variable {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ]

/-- No nonzero constant function on a probability space has a $c$-sub-Gaussian moment-generating
function for any variance proxy $c \ge 0$. -/
theorem not_hasSubgaussianMGF_const_of_ne_zero {a : ℝ} (ha : a ≠ 0) (c : ℝ≥0) :
    ¬ HasSubgaussianMGF (fun _ : Ω ↦ a) c μ := by
  intro h; have h0 := h.integral_eq_zero
  simp only [integral_const, probReal_univ, smul_eq_mul, one_mul] at h0; exact ha h0

/-- Hoeffding specialization to $[-1, 1]$: a centered $\mu$-almost-everywhere measurable random
variable bounded in absolute value by $1$ almost surely is $1$-sub-Gaussian. -/
theorem hasSubgaussianMGF_of_abs_le_one_of_integral_eq_zero {X : Ω → ℝ}
    (hm : AEMeasurable X μ) (hb : ∀ᵐ ω ∂μ, |X ω| ≤ 1) (h0 : ∫ ω, X ω ∂μ = 0) :
    HasSubgaussianMGF X 1 μ := by
  have hb' : ∀ᵐ ω ∂μ, X ω ∈ Set.Icc (-1 : ℝ) 1 := by
    filter_upwards [hb] with _ hω using abs_le.mp hω
  have hpar : ((‖(1 : ℝ) - (-1)‖₊ / 2) ^ 2 : ℝ≥0) = 1 := by ext; norm_num
  exact hpar ▸ hasSubgaussianMGF_of_mem_Icc_of_integral_eq_zero hm hb' h0

end ScalarCorollaries

/-! ### 2. Pisier's Finite Sub-Gaussian Maximal Inequality -/

section FiniteMaximal

variable {Ω ι : Type*} {mΩ : MeasurableSpace Ω} {μ : Measure Ω}

private lemma setOf_le_sup'_eq_biUnion {s : Finset ι} (hs : s.Nonempty) (f : ι → Ω → ℝ) (ε : ℝ) :
    {ω | ε ≤ s.sup' hs (fun i ↦ f i ω)} = ⋃ i ∈ s, {ω | ε ≤ f i ω} := by
  ext ω; simp only [Set.mem_ofPred_eq, Set.mem_iUnion, exists_prop]
  refine ⟨fun h ↦ ?_, fun ⟨i, hi, hle⟩ ↦ hle.trans (Finset.le_sup' (fun j ↦ f j ω) hi)⟩
  obtain ⟨i, hi, heq⟩ := Finset.exists_mem_eq_sup' hs (fun j ↦ f j ω); exact ⟨i, hi, heq ▸ h⟩

private lemma setOf_lt_sup'_eq_biUnion {s : Finset ι} (hs : s.Nonempty) (f : ι → Ω → ℝ) (ε : ℝ) :
    {ω | ε < s.sup' hs (fun i ↦ f i ω)} = ⋃ i ∈ s, {ω | ε < f i ω} := by
  ext ω; simp only [Set.mem_ofPred_eq, Finset.lt_sup'_iff, Set.mem_iUnion, exists_prop]

/-- One-sided finite sub-Gaussian maximal tail bound: for a nonempty finite index set $s$ and
$c$-sub-Gaussian variables $(X_i)_{i \in s}$ with $c > 0$, for every $\varepsilon \ge 0$,
$\mu^{\mathrm{real}}\{\max_{i \in s} X_i \ge \varepsilon\} \le |s| \exp(-\varepsilon^2 / (2 c))$. -/
theorem measure_sup'_ge_le_of_hasSubgaussianMGF {s : Finset ι} (hs : s.Nonempty)
    {X : ι → Ω → ℝ} {c : ℝ≥0} (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ)
    (hc : 0 < c) {ε : ℝ} (hε : 0 ≤ ε) :
    μ.real {ω | ε ≤ s.sup' hs (fun i ↦ X i ω)} ≤ s.card * Real.exp (-ε ^ 2 / (2 * c)) := by
  rw [setOf_le_sup'_eq_biUnion hs X ε]
  calc μ.real (⋃ i ∈ s, {ω | ε ≤ X i ω})
    _ ≤ ∑ i ∈ s, μ.real {ω | ε ≤ X i ω} := measureReal_biUnion_finset_le s _
    _ ≤ ∑ _i ∈ s, Real.exp (-ε ^ 2 / (2 * c)) :=
      Finset.sum_le_sum fun i hi ↦ (hX i hi).measure_ge_le_of_pos hc hε
    _ = s.card * Real.exp (-ε ^ 2 / (2 * c)) := by rw [Finset.sum_const, nsmul_eq_mul]

/-- Two-sided finite sub-Gaussian maximal tail bound: for a nonempty finite index set $s$ and
$c$-sub-Gaussian variables $(X_i)_{i \in s}$ with $c > 0$, for every $\varepsilon \ge 0$,
$\mu^{\mathrm{real}}\{\max_{i \in s} |X_i| \ge \varepsilon\} \le 2 |s| \exp(-\varepsilon^2 /
(2 c))$. -/
theorem measure_sup'_abs_ge_le_of_hasSubgaussianMGF {s : Finset ι} (hs : s.Nonempty)
    {X : ι → Ω → ℝ} {c : ℝ≥0} (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ)
    (hc : 0 < c) {ε : ℝ} (hε : 0 ≤ ε) :
    μ.real {ω | ε ≤ s.sup' hs (fun i ↦ |X i ω|)} ≤ 2 * s.card * Real.exp (-ε ^ 2 / (2 * c)) := by
  rw [setOf_le_sup'_eq_biUnion hs (fun i ω ↦ |X i ω|) ε]
  calc μ.real (⋃ i ∈ s, {ω | ε ≤ |X i ω|})
    _ ≤ ∑ i ∈ s, μ.real {ω | ε ≤ |X i ω|} := measureReal_biUnion_finset_le s _
    _ ≤ ∑ _i ∈ s, 2 * Real.exp (-ε ^ 2 / (2 * c)) :=
      Finset.sum_le_sum fun i hi ↦ (hX i hi).measure_abs_ge_le hc hε
    _ = 2 * s.card * Real.exp (-ε ^ 2 / (2 * c)) := by rw [Finset.sum_const, nsmul_eq_mul]; ring

/-- Weak-inequality confidence-level maximal tail bound when $c > 0$: for a nonempty finite set
$s$ and $\delta \ge 0$, setting $\tau := \sqrt{2 c (\log(2 |s|) + \delta)}$, one has
$\mu^{\mathrm{real}}\{\max_{i \in s} |X_i| \ge \tau\} \le \exp(-\delta)$. -/
theorem measure_sup'_abs_ge_sqrt_le_of_hasSubgaussianMGF {s : Finset ι} (hs : s.Nonempty)
    {X : ι → Ω → ℝ} {c : ℝ≥0} (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ)
    (hc : 0 < c) {δ : ℝ} (hδ : 0 ≤ δ) :
    μ.real {ω | √(2 * c * (Real.log (2 * s.card) + δ)) ≤ s.sup' hs (fun i ↦ |X i ω|)} ≤
      Real.exp (-δ) := by
  have hc' : (0 : ℝ) < c := mod_cast hc
  have hcard : (1 : ℝ) ≤ s.card := by exact_mod_cast hs.card_pos
  have h2card_pos : 0 < 2 * (s.card : ℝ) := by linarith
  have hrad : 0 ≤ 2 * (c : ℝ) * (Real.log (2 * s.card) + δ) :=
    mul_nonneg (mul_nonneg zero_le_two hc'.le) (add_nonneg (Real.log_nonneg (by linarith)) hδ)
  let τ : ℝ := √(2 * c * (Real.log (2 * s.card) + δ))
  calc μ.real {ω | τ ≤ s.sup' hs (fun i ↦ |X i ω|)}
    _ ≤ 2 * s.card * Real.exp (-τ ^ 2 / (2 * c)) :=
      measure_sup'_abs_ge_le_of_hasSubgaussianMGF hs hX hc (Real.sqrt_nonneg _)
    _ = 2 * s.card * Real.exp (-(Real.log (2 * s.card) + δ)) := by
      congr 2; rw [Real.sq_sqrt hrad]; field_simp [hc'.ne']
    _ = Real.exp (-δ) := by
      rw [neg_add, Real.exp_add, Real.exp_neg, Real.exp_log h2card_pos]; field_simp [h2card_pos.ne']

/-- Division-free confidence-level maximal tail bound valid for every variance proxy $c \ge 0$ and
every $\delta \ge 0$: setting $\tau := \sqrt{2 c (\log(2 |s|) + \delta)}$, one has
$\mu^{\mathrm{real}}\{\max_{i \in s} |X_i| > \tau\} \le \exp(-\delta)$. -/
theorem measure_sup'_abs_gt_sqrt_le_of_hasSubgaussianMGF {s : Finset ι} (hs : s.Nonempty)
    {X : ι → Ω → ℝ} {c : ℝ≥0} (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ)
    {δ : ℝ} (hδ : 0 ≤ δ) :
    μ.real {ω | √(2 * c * (Real.log (2 * s.card) + δ)) < s.sup' hs (fun i ↦ |X i ω|)} ≤
      Real.exp (-δ) := by
  rcases hs with ⟨i₀, hi₀⟩
  have hs' : s.Nonempty := ⟨i₀, hi₀⟩
  have hfin : IsFiniteMeasure μ := (hX i₀ hi₀).isFiniteMeasure
  rcases eq_zero_or_pos c with rfl | hc
  · have hnull : μ {ω | √(2 * (0 : ℝ≥0) * (Real.log (2 * s.card) + δ)) <
          s.sup' hs' (fun i ↦ |X i ω|)} = 0 := by
      simp only [NNReal.coe_zero, mul_zero, zero_mul, Real.sqrt_zero,
        setOf_lt_sup'_eq_biUnion hs' (fun i ω ↦ |X i ω|) 0]
      exact (measure_biUnion_null_iff s.countable_toSet).mpr fun i hi ↦
        (hX i hi).measure_abs_pos_eq_zero_of_zero
    simp only [Measure.real, hnull, ENNReal.toReal_zero]; exact (Real.exp_pos _).le
  · have hsub : {ω | √(2 * c * (Real.log (2 * s.card) + δ)) < s.sup' hs' (fun i ↦ |X i ω|)} ⊆
        {ω | √(2 * c * (Real.log (2 * s.card) + δ)) ≤ s.sup' hs' (fun i ↦ |X i ω|)} :=
      fun _ (hω : _ < _) ↦ hω.le
    exact (measureReal_mono hsub (measure_ne_top μ _)).trans
      (measure_sup'_abs_ge_sqrt_le_of_hasSubgaussianMGF hs' hX hc hδ)

/-- High-probability noise-control event bound: on a probability space, for every $c \ge 0$ and
$\delta \ge 0$, the event $\{\max_{i \in s} |X_i| \le \sqrt{2 c (\log(2 |s|) + \delta)}\}$ has
probability at least $1 - \exp(-\delta)$. -/
theorem probReal_sup'_abs_le_sqrt_ge_of_hasSubgaussianMGF [IsProbabilityMeasure μ]
    {s : Finset ι} (hs : s.Nonempty) {X : ι → Ω → ℝ} {c : ℝ≥0}
    (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ) {δ : ℝ} (hδ : 0 ≤ δ) :
    1 - Real.exp (-δ) ≤
      μ.real {ω | s.sup' hs (fun i ↦ |X i ω|) ≤ √(2 * c * (Real.log (2 * s.card) + δ))} := by
  let τ : ℝ := √(2 * c * (Real.log (2 * s.card) + δ))
  have hnm : NullMeasurableSet {ω | τ < s.sup' hs (fun i ↦ |X i ω|)} μ := by
    rw [setOf_lt_sup'_eq_biUnion hs (fun i ω ↦ |X i ω|) τ]
    exact NullMeasurableSet.biUnion s.countable_toSet fun i hi ↦
      (hX i hi).aemeasurable.norm.nullMeasurable measurableSet_Ioi
  rw [show {ω | s.sup' hs (fun i ↦ |X i ω|) ≤ τ} = {ω | τ < s.sup' hs (fun i ↦ |X i ω|)}ᶜ by
    ext ω; simp [not_lt], probReal_compl_eq_one_sub₀ hnm]
  linarith [measure_sup'_abs_gt_sqrt_le_of_hasSubgaussianMGF hs hX hδ]

private lemma aestronglyMeasurable_sup' {s : Finset ι} (hs : s.Nonempty) {f : ι → Ω → ℝ}
    (hf : ∀ i ∈ s, AEStronglyMeasurable (f i) μ) :
    AEStronglyMeasurable (fun ω ↦ s.sup' hs (fun i ↦ f i ω)) μ := by
  induction hs using Finset.Nonempty.cons_induction with
  | singleton a => simpa using hf a (Finset.mem_singleton_self a)
  | cons a t hat hne ih =>
    have heq : (fun ω ↦ (Finset.cons a t hat).sup' (Finset.cons_nonempty hat) (fun i ↦ f i ω)) =
        fun ω ↦ f a ω ⊔ t.sup' hne (fun i ↦ f i ω) := funext fun _ ↦ Finset.sup'_cons hne _
    rw [heq]
    exact (hf a (Finset.mem_cons_self a t)).sup (ih fun i hi ↦ hf i (Finset.mem_cons_of_mem hi))

private lemma integrable_sup'_of_integrable {s : Finset ι} (hs : s.Nonempty) {f : ι → Ω → ℝ}
    (hf : ∀ i ∈ s, Integrable (f i) μ) :
    Integrable (fun ω ↦ s.sup' hs (fun i ↦ f i ω)) μ := by
  refine Integrable.mono' (integrable_finsetSum s fun i hi ↦ (hf i hi).norm)
    (aestronglyMeasurable_sup' hs fun i hi ↦ (hf i hi).aestronglyMeasurable)
    (ae_of_all _ fun ω ↦ ?_)
  obtain ⟨i₀, hi₀, heq⟩ := Finset.exists_mem_eq_sup' hs (fun i ↦ f i ω)
  rw [Real.norm_eq_abs, heq]
  exact Finset.single_le_sum (fun i _ ↦ norm_nonneg (f i ω)) hi₀

/-- Pointwise finite maximum $\omega \mapsto \max_{i \in s} X_i(\omega)$ of $c$-sub-Gaussian
variables is $\mu$-integrable. -/
theorem integrable_sup'_of_hasSubgaussianMGF {s : Finset ι} (hs : s.Nonempty)
    {X : ι → Ω → ℝ} {c : ℝ≥0} (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ) :
    Integrable (fun ω ↦ s.sup' hs (fun i ↦ X i ω)) μ :=
  integrable_sup'_of_integrable hs fun i hi ↦ (hX i hi).integrable

/-- Pointwise finite absolute maximum $\omega \mapsto \max_{i \in s} |X_i(\omega)|$ of
$c$-sub-Gaussian variables is $\mu$-integrable. -/
theorem integrable_sup'_abs_of_hasSubgaussianMGF {s : Finset ι} (hs : s.Nonempty)
    {X : ι → Ω → ℝ} {c : ℝ≥0} (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ) :
    Integrable (fun ω ↦ s.sup' hs (fun i ↦ |X i ω|)) μ :=
  integrable_sup'_of_integrable hs fun i hi ↦ (hX i hi).integrable.abs

private lemma exp_mul_integral_le_integral_exp_mul [IsProbabilityMeasure μ] {M : Ω → ℝ}
    (hM : Integrable M μ) (t : ℝ) (hExp : Integrable (fun ω ↦ Real.exp (t * M ω)) μ) :
    Real.exp (t * ∫ ω, M ω ∂μ) ≤ ∫ ω, Real.exp (t * M ω) ∂μ := by
  let m : ℝ := ∫ ω, M ω ∂μ
  have hpt : ∀ ω, 1 + t * (M ω - m) ≤ Real.exp (-t * m) * Real.exp (t * M ω) := fun ω ↦ calc
    1 + t * (M ω - m) = t * (M ω - m) + 1 := add_comm _ _
    _ ≤ Real.exp (t * (M ω - m)) := add_one_le_exp _
    _ = Real.exp (-t * m) * Real.exp (t * M ω) := by rw [← Real.exp_add]; congr 1; ring
  have hint_sub : Integrable (fun ω ↦ M ω - m) μ := hM.sub (integrable_const m)
  have hintL : Integrable (fun ω ↦ 1 + t * (M ω - m)) μ :=
    (integrable_const 1).add (hint_sub.const_mul t)
  have hle := integral_mono hintL (hExp.const_mul (Real.exp (-t * m))) hpt
  have hLHS : ∫ ω, (1 + t * (M ω - m)) ∂μ = 1 := by
    rw [integral_add (integrable_const 1) (hint_sub.const_mul t), integral_const_mul,
      integral_sub hM (integrable_const m), integral_const, integral_const, probReal_univ]; simp [m]
  rw [hLHS, integral_const_mul] at hle
  calc Real.exp (t * m)
    _ ≤ Real.exp (t * m) * (Real.exp (-t * m) * ∫ ω, Real.exp (t * M ω) ∂μ) := by
      simpa using mul_le_mul_of_nonneg_left hle (Real.exp_pos _).le
    _ = Real.exp (t * m + -t * m) * ∫ ω, Real.exp (t * M ω) ∂μ := by rw [Real.exp_add, mul_assoc]
    _ = ∫ ω, Real.exp (t * M ω) ∂μ := by simp

/-- Pisier's one-sided finite maximal expectation bound: on a probability space, if
$(X_i)_{i \in s}$ are $c$-sub-Gaussian over a nonempty finite set $s$, then
$\mathbb{E}[\max_{i \in s} X_i] \le \sqrt{2 c \log |s|}$. -/
theorem integral_sup'_le_sqrt_of_hasSubgaussianMGF [IsProbabilityMeasure μ]
    {s : Finset ι} (hs : s.Nonempty) {X : ι → Ω → ℝ} {c : ℝ≥0}
    (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ) :
    ∫ ω, s.sup' hs (fun i ↦ X i ω) ∂μ ≤ √(2 * c * Real.log s.card) := by
  rcases eq_zero_or_pos c with rfl | hc
  · have hae_all : ∀ᵐ ω ∂μ, ∀ i ∈ s, X i ω = 0 :=
      (ae_ball_iff s.countable_toSet).mpr fun i hi ↦ (hX i hi).ae_eq_zero_of_hasSubgaussianMGF_zero
    have hae : (fun ω ↦ s.sup' hs (fun i ↦ X i ω)) =ᵐ[μ] 0 := by
      filter_upwards [hae_all] with ω hω
      obtain ⟨i₀, hi₀, heq⟩ := Finset.exists_mem_eq_sup' hs (fun i ↦ X i ω); simp [heq, hω i₀ hi₀]
    rw [integral_congr_ae hae]; simp
  rcases eq_or_lt_of_le (Nat.succ_le_of_lt hs.card_pos) with hcard1 | hcard2
  · obtain ⟨a, rfl⟩ := Finset.card_eq_one.mp hcard1.symm
    simpa using (hX a (Finset.mem_singleton_self a)).integral_eq_zero.le
  · have hc' : (0 : ℝ) < c := mod_cast hc
    have hscard_gt_one : (1 : ℝ) < s.card := by exact_mod_cast hcard2
    have hlog_pos : 0 < Real.log s.card := Real.log_pos hscard_gt_one
    let t : ℝ := √(2 * Real.log s.card / c)
    have ht : 0 < t := Real.sqrt_pos.mpr (by positivity)
    let M : Ω → ℝ := fun ω ↦ s.sup' hs (fun i ↦ X i ω)
    have hM_int : Integrable M μ := integrable_sup'_of_hasSubgaussianMGF hs hX
    have hpt_exp : ∀ ω, Real.exp (t * M ω) ≤ ∑ i ∈ s, Real.exp (t * X i ω) := fun ω ↦ by
      obtain ⟨i₀, hi₀, heq⟩ := Finset.exists_mem_eq_sup' hs (fun i ↦ X i ω)
      rw [show M ω = X i₀ ω from heq]
      exact Finset.single_le_sum (f := fun i ↦ Real.exp (t * X i ω))
        (fun i _ ↦ (Real.exp_pos _).le) hi₀
    have hsum_int : Integrable (fun ω ↦ ∑ i ∈ s, Real.exp (t * X i ω)) μ :=
      integrable_finsetSum s fun i hi ↦ (hX i hi).integrable_exp_mul t
    have hM_exp_int : Integrable (fun ω ↦ Real.exp (t * M ω)) μ :=
      Integrable.mono' hsum_int (Real.continuous_exp.comp_aestronglyMeasurable
        (hM_int.aestronglyMeasurable.const_mul t))
        (ae_of_all _ fun ω ↦ (Real.norm_of_nonneg (Real.exp_pos _).le).trans_le (hpt_exp ω))
    have hjensen : Real.exp (t * ∫ ω, M ω ∂μ) ≤ s.card * Real.exp (c * t ^ 2 / 2) := calc
      Real.exp (t * ∫ ω, M ω ∂μ) ≤ ∫ ω, Real.exp (t * M ω) ∂μ :=
        exp_mul_integral_le_integral_exp_mul hM_int t hM_exp_int
      _ ≤ ∫ ω, (∑ i ∈ s, Real.exp (t * X i ω)) ∂μ := integral_mono hM_exp_int hsum_int hpt_exp
      _ = ∑ i ∈ s, mgf (X i) μ t := integral_finsetSum s fun i hi ↦ (hX i hi).integrable_exp_mul t
      _ ≤ ∑ _i ∈ s, Real.exp (c * t ^ 2 / 2) := Finset.sum_le_sum fun i hi ↦ (hX i hi).mgf_le t
      _ = s.card * Real.exp (c * t ^ 2 / 2) := by rw [Finset.sum_const, nsmul_eq_mul]
    have hscard_pos : (0 : ℝ) < s.card := zero_lt_one.trans hscard_gt_one
    have hlog_le : t * ∫ ω, M ω ∂μ ≤ Real.log s.card + c * t ^ 2 / 2 := by
      have := (Real.log_le_log_iff (Real.exp_pos _)
        (mul_pos hscard_pos (Real.exp_pos _))).mpr hjensen
      rwa [Real.log_exp, Real.log_mul hscard_pos.ne' (Real.exp_pos _).ne', Real.log_exp] at this
    have hct : (c : ℝ) * t ^ 2 / 2 = Real.log s.card := by
      rw [Real.sq_sqrt (by positivity)]; field_simp [hc'.ne']
    have hprod : t * √(2 * c * Real.log s.card) = 2 * Real.log s.card := by
      dsimp only [t]; rw [← Real.sqrt_mul (by positivity)]
      rw [show 2 * Real.log s.card / (c : ℝ) * (2 * c * Real.log s.card) =
        (2 * Real.log s.card) ^ 2 by field_simp [hc'.ne'], Real.sqrt_sq (by positivity)]
    exact le_of_mul_le_mul_left (by linarith) ht

/-- Pisier's two-sided finite maximal expectation bound: on a probability space, if
$(X_i)_{i \in s}$ are $c$-sub-Gaussian over a nonempty finite set $s$, then
$\mathbb{E}[\max_{i \in s} |X_i|] \le \sqrt{2 c \log(2 |s|)}$. -/
theorem integral_sup'_abs_le_sqrt_of_hasSubgaussianMGF [IsProbabilityMeasure μ]
    {s : Finset ι} (hs : s.Nonempty) {X : ι → Ω → ℝ} {c : ℝ≥0}
    (hX : ∀ i ∈ s, HasSubgaussianMGF (X i) c μ) :
    ∫ ω, s.sup' hs (fun i ↦ |X i ω|) ∂μ ≤ √(2 * c * Real.log (2 * s.card)) := by
  let J : Finset (ι ⊕ ι) := s.disjSum s
  rcases hs with ⟨i₀, hi₀⟩
  have hs' : s.Nonempty := ⟨i₀, hi₀⟩
  have hJne : J.Nonempty := ⟨Sum.inl i₀, Finset.mem_disjSum.mpr (Or.inl ⟨i₀, hi₀, rfl⟩)⟩
  let Y : ι ⊕ ι → Ω → ℝ := Sum.elim X (fun i ω ↦ -X i ω)
  have hY : ∀ j ∈ J, HasSubgaussianMGF (Y j) c μ := fun j hj ↦ by
    rcases Finset.mem_disjSum.mp hj with ⟨i, hi, rfl⟩ | ⟨i, hi, rfl⟩ <;>
      [exact hX i hi; exact (hX i hi).neg]
  have hsup_eq : ∀ ω, s.sup' hs' (fun i ↦ |X i ω|) = J.sup' hJne (fun j ↦ Y j ω) := fun ω ↦ by
    refine le_antisymm (Finset.sup'_le hs' _ fun i hi ↦ ?_) (Finset.sup'_le hJne _ fun j hj ↦ ?_)
    · rcases le_total 0 (X i ω) with h0 | h0
      · rw [abs_of_nonneg h0]
        exact Finset.le_sup' (f := fun j ↦ Y j ω) (Finset.mem_disjSum.mpr (Or.inl ⟨i, hi, rfl⟩))
      · rw [abs_of_nonpos h0]
        exact Finset.le_sup' (f := fun j ↦ Y j ω) (Finset.mem_disjSum.mpr (Or.inr ⟨i, hi, rfl⟩))
    · rcases Finset.mem_disjSum.mp hj with ⟨i, hi, rfl⟩ | ⟨i, hi, rfl⟩
      · exact (le_abs_self (X i ω)).trans (Finset.le_sup' (f := fun k ↦ |X k ω|) hi)
      · exact (neg_le_abs (X i ω)).trans (Finset.le_sup' (f := fun k ↦ |X k ω|) hi)
  have hcard : (J.card : ℝ) = 2 * s.card := by simp [J, Nat.cast_add]; ring
  simp_rw [hsup_eq]
  simpa only [hcard] using integral_sup'_le_sqrt_of_hasSubgaussianMGF hJne hY

end FiniteMaximal

/-! ### 3. Sub-Gaussian Random Vectors and Functorial Calculus -/

section SubgaussianVector

variable {Ω E F : Type*} {mΩ : MeasurableSpace Ω}
  [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [NormedAddCommGroup F] [InnerProductSpace ℝ F]

/-- A random vector $Z : \Omega \to E$ in a real inner product space $E$ is $c$-sub-Gaussian with
respect to $\mu$ if every scalar projection $\omega \mapsto \langle u, Z(\omega) \rangle$ has a
$(\|u\|^2 c)$-sub-Gaussian moment-generating function under $\mu$. -/
def IsSubgaussianVec (Z : Ω → E) (c : ℝ≥0) (μ : Measure Ω := by volume_tac) : Prop :=
  ∀ u : E, HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) (‖u‖₊ ^ 2 * c) μ

/-- Definitional equality for `IsSubgaussianVec`. -/
lemma isSubgaussianVec_def (Z : Ω → E) (c : ℝ≥0) (μ : Measure Ω) :
    IsSubgaussianVec Z c μ =
      ∀ u : E, HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) (‖u‖₊ ^ 2 * c) μ := rfl

/-- Logical equivalence characterizing `IsSubgaussianVec` via scalar inner-product projections. -/
@[simp, grind =] lemma isSubgaussianVec_iff {Z : Ω → E} {c : ℝ≥0} {μ : Measure Ω} :
    IsSubgaussianVec Z c μ ↔
      ∀ u : E, HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) (‖u‖₊ ^ 2 * c) μ := Iff.rfl

namespace IsSubgaussianVec

variable {μ : Measure Ω} {Z W : Ω → E} {c c' : ℝ≥0}

/-- Projection of a $c$-sub-Gaussian random vector along an arbitrary vector $u \in E$. -/
theorem hasSubgaussianMGF_inner (hZ : IsSubgaussianVec Z c μ) (u : E) :
    HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) (‖u‖₊ ^ 2 * c) μ := hZ u

/-- Projection of a $c$-sub-Gaussian random vector along any unit-ball vector $\|u\| \le 1$ is
$c$-sub-Gaussian. -/
theorem hasSubgaussianMGF_inner_of_norm_le_one (hZ : IsSubgaussianVec Z c μ)
    {u : E} (hu : ‖u‖ ≤ 1) : HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) c μ := by
  have hu_nn : ‖u‖₊ ≤ 1 := hu
  have hsq : ‖u‖₊ ^ 2 ≤ 1 := by simpa using pow_le_pow_left' hu_nn 2
  exact (hZ u).mono (by simpa using mul_le_mul_of_nonneg_right hsq (zero_le : (0 : ℝ≥0) ≤ c))

/-- Variance-proxy monotonicity for sub-Gaussian random vectors. -/
theorem mono (hZ : IsSubgaussianVec Z c μ) (hle : c ≤ c') : IsSubgaussianVec Z c' μ :=
  fun u ↦ (hZ u).mono (mul_le_mul_of_nonneg_left hle (zero_le : (0 : ℝ≥0) ≤ ‖u‖₊ ^ 2))

/-- Almost-everywhere congruence stability for `IsSubgaussianVec`. -/
theorem congr (hZ : IsSubgaussianVec Z c μ) (hZW : Z =ᵐ[μ] W) : IsSubgaussianVec W c μ :=
  fun u ↦ (hZ u).congr (by filter_upwards [hZW] with _ hω; rw [hω])

/-- Constant zero map is $0$-sub-Gaussian under any zero or probability measure. -/
theorem fun_zero [IsZeroOrProbabilityMeasure μ] :
    IsSubgaussianVec (fun _ : Ω ↦ (0 : E)) 0 μ := fun u ↦ by
  simpa only [inner_zero_right, mul_zero] using (HasSubgaussianMGF.fun_zero (Ω := Ω) (μ := μ))

/-- Zero vector function $0 : \Omega \to E$ is $0$-sub-Gaussian under any zero or probability
measure. -/
theorem zero [IsZeroOrProbabilityMeasure μ] : IsSubgaussianVec (0 : Ω → E) 0 μ := fun_zero

/-- Every map is $c$-sub-Gaussian with respect to the zero measure. -/
theorem zero_measure : IsSubgaussianVec Z c (0 : Measure Ω) :=
  fun _ ↦ ⟨by simp, by simp [Real.exp_nonneg]⟩

/-- Negation preserves $c$-sub-Gaussianity of random vectors. -/
theorem neg (hZ : IsSubgaussianVec Z c μ) : IsSubgaussianVec (-Z) c μ := fun u ↦ by
  have hu := hZ (-u); rw [nnNorm_neg] at hu
  exact hu.congr (ae_of_all _ fun _ ↦ by simp [inner_neg_left, inner_neg_right])

/-- Scalar multiplication scales the sub-Gaussian variance proxy by $r^2$. -/
theorem const_smul (hZ : IsSubgaussianVec Z c μ) (r : ℝ) :
    IsSubgaussianVec (fun ω ↦ r • Z ω) (‖r‖₊ ^ 2 * c) μ := fun u ↦ by
  have hr2 : NNReal.mk (r ^ 2) (sq_nonneg r) = ‖r‖₊ ^ 2 := by ext; simp [Real.norm_eq_abs, sq_abs]
  have hproxy : NNReal.mk (r ^ 2) (sq_nonneg r) * (‖u‖₊ ^ 2 * c) = ‖u‖₊ ^ 2 * (‖r‖₊ ^ 2 * c) := by
    rw [hr2]; ring
  exact (hproxy ▸ (hZ u).const_mul r).congr
    (ae_of_all _ fun ω ↦ (real_inner_smul_right u (Z ω) r).symm)

/-- Pointwise scalar-multiple form `r • Z` of `IsSubgaussianVec.const_smul`. -/
theorem const_smul' (hZ : IsSubgaussianVec Z c μ) (r : ℝ) :
    IsSubgaussianVec (r • Z) (‖r‖₊ ^ 2 * c) μ := hZ.const_smul r

/-- Composition with a linear isometric equivalence preserves the sub-Gaussian variance proxy. -/
theorem comp_linearIsometryEquiv (hZ : IsSubgaussianVec Z c μ) (U : E ≃ₗᵢ[ℝ] F) :
    IsSubgaussianVec (U ∘ Z) c μ := fun v ↦ by
  have hv := hZ (U.symm v)
  rw [show ‖U.symm v‖₊ = ‖v‖₊ from NNReal.coe_injective (U.symm.norm_map v)] at hv
  exact hv.congr (ae_of_all _ fun ω ↦ by simpa using (U.inner_map_map (U.symm v) (Z ω)).symm)

end IsSubgaussianVec

/-- Congruence equivalence for `IsSubgaussianVec` under almost-everywhere equality. -/
theorem isSubgaussianVec_congr {μ : Measure Ω} {Z W : Ω → E} {c : ℝ≥0} (h : Z =ᵐ[μ] W) :
    IsSubgaussianVec Z c μ ↔ IsSubgaussianVec W c μ :=
  ⟨fun hZ ↦ hZ.congr h, fun hW ↦ hW.congr h.symm⟩

/-- Unit-ball characterization of sub-Gaussian random vectors: when $\mu$ is either the zero
measure or a probability measure, $Z$ is $c$-sub-Gaussian if and only if $\langle u, Z \rangle$ is
$c$-sub-Gaussian for every $u \in E$ with $\|u\| \le 1$. -/
theorem isSubgaussianVec_iff_forall_norm_le_one {μ : Measure Ω} [IsZeroOrProbabilityMeasure μ]
    {Z : Ω → E} {c : ℝ≥0} :
    IsSubgaussianVec Z c μ ↔
      ∀ u : E, ‖u‖ ≤ 1 → HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) c μ := by
  refine ⟨fun hZ u hu ↦ hZ.hasSubgaussianMGF_inner_of_norm_le_one hu, fun h u ↦ ?_⟩
  by_cases hu0 : u = 0
  · subst hu0
    simpa only [inner_zero_left, nnNorm_zero, ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true,
      zero_pow, zero_mul] using (HasSubgaussianMGF.fun_zero (Ω := Ω) (μ := μ))
  · have hpos : 0 < ‖u‖ := norm_pos_iff.mpr hu0
    have hv_norm : ‖‖u‖⁻¹ • u‖ ≤ 1 := by
      rw [norm_smul, norm_inv, Real.norm_of_nonneg hpos.le, inv_mul_cancel₀ hpos.ne']
    have hu2 : NNReal.mk (‖u‖ ^ 2) (sq_nonneg ‖u‖) = ‖u‖₊ ^ 2 := by ext; simp
    have hv_sub : HasSubgaussianMGF (fun ω ↦ ‖u‖ * inner ℝ (‖u‖⁻¹ • u) (Z ω)) (‖u‖₊ ^ 2 * c) μ :=
      hu2 ▸ (h _ hv_norm).const_mul ‖u‖
    exact hv_sub.congr (ae_of_all _ fun ω ↦ by
      dsimp only; rw [real_inner_smul_left, ← mul_assoc, mul_inv_cancel₀ hpos.ne', one_mul])

section IndependentVectorSums

variable {ι : Type*} [MeasurableSpace E] [OpensMeasurableSpace E]

/-- Sum of two independent sub-Gaussian random vectors adds their variance proxies. -/
theorem IsSubgaussianVec.add_of_indepFun {μ : Measure Ω} {Z₁ Z₂ : Ω → E} {c₁ c₂ : ℝ≥0}
    (hZ₁ : IsSubgaussianVec Z₁ c₁ μ) (hZ₂ : IsSubgaussianVec Z₂ c₂ μ) (hindep : Z₁ ⟂ᵢ[μ] Z₂) :
    IsSubgaussianVec (fun ω ↦ Z₁ ω + Z₂ ω) (c₁ + c₂) μ := fun u ↦ by
  have hmeas : Measurable (fun z : E ↦ inner ℝ u z) :=
    (continuous_const.inner continuous_id).measurable
  have hsum := (hZ₁ u).add_of_indepFun (hZ₂ u) (hindep.comp hmeas hmeas)
  rw [← mul_add] at hsum
  exact hsum.congr (ae_of_all _ fun ω ↦ (inner_add_right u (Z₁ ω) (Z₂ ω)).symm)

/-- Finite sum of mutually independent sub-Gaussian random vectors adds their variance proxies. -/
theorem IsSubgaussianVec.sum_of_iIndepFun {μ : Measure Ω} {Z : ι → Ω → E} {c : ι → ℝ≥0}
    (hindep : iIndepFun Z μ) {s : Finset ι} (hZ : ∀ i ∈ s, IsSubgaussianVec (Z i) (c i) μ) :
    IsSubgaussianVec (fun ω ↦ ∑ i ∈ s, Z i ω) (∑ i ∈ s, c i) μ := fun u ↦ by
  have hindep_u : iIndepFun (fun i ω ↦ inner ℝ u (Z i ω)) μ :=
    hindep.comp (fun _ z ↦ inner ℝ u z) fun _ ↦ (continuous_const.inner continuous_id).measurable
  have hsum := HasSubgaussianMGF.sum_of_iIndepFun hindep_u
    (c := fun i ↦ ‖u‖₊ ^ 2 * c i) (s := s) (fun i hi ↦ hZ i hi u)
  rw [← Finset.mul_sum] at hsum
  exact hsum.congr (ae_of_all _ fun ω ↦ (inner_sum s (fun i ↦ Z i ω) u).symm)

end IndependentVectorSums

section EuclideanCoordinates

variable {J : Type*} [Fintype J] {μ : Measure Ω}

/-- Assembling mutually independent $c$-sub-Gaussian coordinates $(X_j)_{j \in J}$ into a vector
in `EuclideanSpace ℝ J` produces a $c$-sub-Gaussian random vector. -/
theorem isSubgaussianVec_euclideanSpace_of_iIndepFun {X : J → Ω → ℝ} {c : ℝ≥0}
    (hindep : iIndepFun X μ) (hX : ∀ j, HasSubgaussianMGF (X j) c μ) :
    IsSubgaussianVec (fun ω ↦ WithLp.toLp 2 (fun j ↦ X j ω)) c μ := fun u ↦ by
  have hindep_u : iIndepFun (fun j ω ↦ u j * X j ω) μ :=
    hindep.comp (fun j x ↦ u j * x) fun _ ↦ measurable_const.mul measurable_id
  have hsum := HasSubgaussianMGF.sum_of_iIndepFun hindep_u
    (c := fun j ↦ NNReal.mk ((u j) ^ 2) (sq_nonneg (u j)) * c)
    (s := Finset.univ) fun j _ ↦ (hX j).const_mul (u j)
  have hproxy : (∑ j : J, NNReal.mk ((u j) ^ 2) (sq_nonneg (u j)) * c) = ‖u‖₊ ^ 2 * c :=
    NNReal.coe_injective <| by simp only [NNReal.coe_sum, NNReal.coe_mul, NNReal.coe_mk,
      ← Finset.sum_mul, NNReal.coe_pow, coe_nnNorm, EuclideanSpace.real_norm_sq_eq]
  rw [hproxy] at hsum
  exact hsum.congr (ae_of_all _ fun _ ↦ by
    simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, mul_comm])

/-- Mutually independent centered coordinates bounded in $[-1, 1]$ almost surely assemble into a
$1$-sub-Gaussian vector in `EuclideanSpace ℝ J`. -/
theorem isSubgaussianVec_euclideanSpace_of_iIndepFun_abs_le_one [IsProbabilityMeasure μ]
    {X : J → Ω → ℝ} (hindep : iIndepFun X μ) (hmeas : ∀ j, AEMeasurable (X j) μ)
    (habs : ∀ j, ∀ᵐ ω ∂μ, |X j ω| ≤ 1) (hmean : ∀ j, ∫ ω, X j ω ∂μ = 0) :
    IsSubgaussianVec (fun ω ↦ WithLp.toLp 2 (fun j ↦ X j ω)) 1 μ :=
  isSubgaussianVec_euclideanSpace_of_iIndepFun hindep fun j ↦
    hasSubgaussianMGF_of_abs_le_one_of_integral_eq_zero (hmeas j) (habs j) (hmean j)

end EuclideanCoordinates

end SubgaussianVector

/-! ### 4. Unit-Ball Metric Net Discretization and Sub-Gaussian Norm Concentration -/

section MetricNetConcentration

variable {Ω E : Type*} {mΩ : MeasurableSpace Ω} {μ : Measure Ω}
  [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- Deterministic unit-sphere $\varepsilon$-net discretization: if $N$ is a nonempty finite
$\varepsilon$-cover of the unit sphere $S_E(0, 1)$, then $(1 - \varepsilon)\|z\| \le \max_{u \in N}
\langle u, z \rangle$ for every $z \in E$. -/
theorem one_sub_mul_norm_le_sup'_inner_of_isCover_sphere {N : Finset E} (hN : N.Nonempty)
    {ε : ℝ≥0} (hcover : Metric.IsCover ε (Metric.sphere (0 : E) 1) (N : Set E)) (z : E) :
    (1 - (ε : ℝ)) * ‖z‖ ≤ N.sup' hN (fun u ↦ inner ℝ u z) := by
  by_cases hz : z = 0
  · subst hz; obtain ⟨u₀, hu₀⟩ := hN
    simpa only [norm_zero, mul_zero, inner_zero_right] using
      Finset.le_sup' (fun _ : E ↦ (0 : ℝ)) hu₀
  · have hpos : 0 < ‖z‖ := norm_pos_iff.mpr hz
    let v : E := ‖z‖⁻¹ • z
    have hv_mem : v ∈ Metric.sphere (0 : E) 1 := by
      rw [Metric.mem_sphere, dist_zero_right, norm_smul, norm_inv,
        Real.norm_of_nonneg hpos.le, inv_mul_cancel₀ hpos.ne']
    obtain ⟨u₀, hu₀_set, hvu₀⟩ := hcover.exists_norm_sub_le hv_mem
    have hvz : inner ℝ v z = ‖z‖ := by
      rw [real_inner_smul_left, real_inner_self_eq_norm_sq, sq, ← mul_assoc,
        inv_mul_cancel₀ hpos.ne', one_mul]
    have hdiff : ‖z‖ - inner ℝ u₀ z ≤ (ε : ℝ) * ‖z‖ := calc
      ‖z‖ - inner ℝ u₀ z = inner ℝ (v - u₀) z := by rw [inner_sub_left, hvz]
      _ ≤ (ε : ℝ) * ‖z‖ := (real_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right hvu₀ hpos.le)
    exact (show (1 - (ε : ℝ)) * ‖z‖ ≤ inner ℝ u₀ z by linarith).trans
      (Finset.le_sup' (fun u ↦ inner ℝ u z) (Finset.mem_coe.mp hu₀_set))

/-- Divided form of unit-sphere $\varepsilon$-net discretization when $\varepsilon < 1$:
$\|z\| \le (1 - \varepsilon)^{-1} \max_{u \in N} \langle u, z \rangle$ for every $z \in E$. -/
theorem norm_le_div_sup'_inner_of_isCover_sphere {N : Finset E} (hN : N.Nonempty)
    {ε : ℝ≥0} (hε : ε < 1) (hcover : Metric.IsCover ε (Metric.sphere (0 : E) 1) (N : Set E))
    (z : E) :
    ‖z‖ ≤ N.sup' hN (fun u ↦ inner ℝ u z) / (1 - (ε : ℝ)) :=
  (le_div_iff₀' (sub_pos.mpr (mod_cast hε))).mpr
    (one_sub_mul_norm_le_sup'_inner_of_isCover_sphere hN hcover z)

/-- Closed-unit-ball specialization of `one_sub_mul_norm_le_sup'_inner_of_isCover_sphere`. -/
theorem one_sub_mul_norm_le_sup'_inner_of_isCover_closedBall {N : Finset E} (hN : N.Nonempty)
    {ε : ℝ≥0} (hcover : Metric.IsCover ε (Metric.closedBall (0 : E) 1) (N : Set E)) (z : E) :
    (1 - (ε : ℝ)) * ‖z‖ ≤ N.sup' hN (fun u ↦ inner ℝ u z) :=
  one_sub_mul_norm_le_sup'_inner_of_isCover_sphere hN
    (hcover.anti Metric.sphere_subset_closedBall) z

/-- Closed-unit-ball specialization of `norm_le_div_sup'_inner_of_isCover_sphere`. -/
theorem norm_le_div_sup'_inner_of_isCover_closedBall {N : Finset E} (hN : N.Nonempty)
    {ε : ℝ≥0} (hε : ε < 1)
    (hcover : Metric.IsCover ε (Metric.closedBall (0 : E) 1) (N : Set E)) (z : E) :
    ‖z‖ ≤ N.sup' hN (fun u ↦ inner ℝ u z) / (1 - (ε : ℝ)) :=
  norm_le_div_sup'_inner_of_isCover_sphere hN hε
    (hcover.anti Metric.sphere_subset_closedBall) z

/-- Abstract $\varepsilon$-net norm tail bound for a $c$-sub-Gaussian random vector $Z : \Omega \to
E$: if $N \subseteq \overline{B}_E(0, 1)$ is a nonempty finite $\varepsilon$-cover of $S_E(0, 1)$
with $\varepsilon < 1$ and $c > 0$, then for every $t \ge 0$,
$\mu^{\mathrm{real}}\{\|Z\| \ge t\} \le |N| \exp(-(1 - \varepsilon)^2 t^2 / (2 c))$. -/
theorem IsSubgaussianVec.measure_norm_ge_le_of_isCover_sphere {Z : Ω → E} {c : ℝ≥0}
    (hZ : IsSubgaussianVec Z c μ) {N : Finset E} (hN : N.Nonempty)
    (hNsub : (N : Set E) ⊆ Metric.closedBall 0 1) {ε : ℝ≥0} (hε : ε < 1)
    (hcover : Metric.IsCover ε (Metric.sphere (0 : E) 1) (N : Set E))
    (hc : 0 < c) {t : ℝ} (ht : 0 ≤ t) :
    μ.real {ω | t ≤ ‖Z ω‖} ≤ N.card * Real.exp (-((1 - (ε : ℝ)) * t) ^ 2 / (2 * c)) := by
  rcases hN with ⟨u₀, hu₀⟩
  have hN' : N.Nonempty := ⟨u₀, hu₀⟩
  have hfin : IsFiniteMeasure μ := (hZ.hasSubgaussianMGF_inner_of_norm_le_one
    (mem_closedBall_zero_iff.mp (hNsub (Finset.mem_coe.mpr hu₀)))).isFiniteMeasure
  have h1 : 0 < 1 - (ε : ℝ) := sub_pos.mpr (mod_cast hε)
  have hN_subG : ∀ u ∈ N, HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) c μ := fun u hu ↦
    hZ.hasSubgaussianMGF_inner_of_norm_le_one
      (mem_closedBall_zero_iff.mp (hNsub (Finset.mem_coe.mpr hu)))
  have hsub_event : {ω | t ≤ ‖Z ω‖} ⊆
      {ω | (1 - (ε : ℝ)) * t ≤ N.sup' hN' (fun u ↦ inner ℝ u (Z ω))} := fun ω (hω : t ≤ ‖Z ω‖) ↦
    (mul_le_mul_of_nonneg_left hω h1.le).trans
      (one_sub_mul_norm_le_sup'_inner_of_isCover_sphere hN' hcover (Z ω))
  exact (measureReal_mono hsub_event (measure_ne_top μ _)).trans
    (measure_sup'_ge_le_of_hasSubgaussianMGF hN' hN_subG hc (mul_nonneg h1.le ht))

/-- Abstract $\varepsilon$-net norm expectation bound for a $c$-sub-Gaussian random vector on a
probability space: whenever $\|Z\|$ is integrable and $N \subseteq \overline{B}_E(0, 1)$ is a
nonempty finite $\varepsilon$-cover of $S_E(0, 1)$ with $\varepsilon < 1$,
$\mathbb{E}[\|Z\|] \le (1 - \varepsilon)^{-1} \sqrt{2 c \log |N|}$. -/
theorem IsSubgaussianVec.integral_norm_le_of_isCover_sphere [IsProbabilityMeasure μ]
    {Z : Ω → E} {c : ℝ≥0} (hZ : IsSubgaussianVec Z c μ) {N : Finset E} (hN : N.Nonempty)
    (hNsub : (N : Set E) ⊆ Metric.closedBall 0 1) {ε : ℝ≥0} (hε : ε < 1)
    (hcover : Metric.IsCover ε (Metric.sphere (0 : E) 1) (N : Set E))
    (hInt : Integrable (fun ω ↦ ‖Z ω‖) μ) :
    ∫ ω, ‖Z ω‖ ∂μ ≤ √(2 * c * Real.log N.card) / (1 - (ε : ℝ)) := by
  have h1 : 0 < 1 - (ε : ℝ) := sub_pos.mpr (mod_cast hε)
  have hN_subG : ∀ u ∈ N, HasSubgaussianMGF (fun ω ↦ inner ℝ u (Z ω)) c μ :=
    fun u hu ↦ hZ.hasSubgaussianMGF_inner_of_norm_le_one
      (mem_closedBall_zero_iff.mp (hNsub (Finset.mem_coe.mpr hu)))
  rw [le_div_iff₀' h1, ← integral_const_mul]
  exact (integral_mono (hInt.const_mul _) (integrable_sup'_of_hasSubgaussianMGF hN hN_subG) fun ω ↦
    one_sub_mul_norm_le_sup'_inner_of_isCover_sphere hN hcover (Z ω)).trans
    (integral_sup'_le_sqrt_of_hasSubgaussianMGF hN hN_subG)

/-- Volumetric covering bound on the Euclidean closed unit ball: for every $d \in \mathbb{N}$ and
$\varepsilon > 0$, $\overline{B}_{\mathbb{R}^d}(0, 1)$ admits a nonempty finite $\varepsilon$-cover
$N \subseteq \overline{B}_{\mathbb{R}^d}(0, 1)$ of cardinality at most
$(1 + 2 / \varepsilon)^d$. -/
theorem exists_finset_isCover_closedBall_card_le (d : ℕ) {ε : ℝ≥0} (hε : ε ≠ 0) :
    ∃ N : Finset (EuclideanSpace ℝ (Fin d)),
      N.Nonempty ∧
      (N : Set (EuclideanSpace ℝ (Fin d))) ⊆ Metric.closedBall 0 1 ∧
      Metric.IsCover ε (Metric.closedBall 0 1) (N : Set (EuclideanSpace ℝ (Fin d))) ∧
      (N.card : ℝ) ≤ (1 + 2 / (ε : ℝ)) ^ d := by
  obtain ⟨N, hNsub, hcover, hcard⟩ := TauCeti.exists_finset_isCover_of_subset_closedBall
    (E := EuclideanSpace ℝ (Fin d)) (x := 0) (r := 1) hε subset_rfl
  exact ⟨N, Finset.coe_nonempty.mp (hcover.nonempty ⟨0, Metric.mem_closedBall_self zero_le_one⟩),
    hNsub, hcover, by simpa [finrank_euclideanSpace_fin] using hcard⟩

/-- Every coordinate $Z_j$ of a $c$-sub-Gaussian vector $Z : \Omega \to \mathbb{R}^J$ in
`EuclideanSpace ℝ J` is $c$-sub-Gaussian. -/
theorem IsSubgaussianVec.hasSubgaussianMGF_coord_euclideanSpace {J : Type*} [Fintype J]
    {Z : Ω → EuclideanSpace ℝ J} {c : ℝ≥0} (hZ : IsSubgaussianVec Z c μ) (j : J) :
    HasSubgaussianMGF (fun ω ↦ Z ω j) c μ := by
  classical
  let e : EuclideanSpace ℝ J := EuclideanSpace.single j 1
  exact (hZ.hasSubgaussianMGF_inner_of_norm_le_one (show ‖e‖ ≤ 1 by simp [e])).congr
    (ae_of_all _ fun _ ↦ by simp [e, EuclideanSpace.inner_single_left])

/-- The Euclidean $\ell_2$ norm $\|Z\|_2$ of any $c$-sub-Gaussian random vector
$Z : \Omega \to \mathbb{R}^J$ (`[Fintype J]`) is $\mu$-integrable. -/
theorem IsSubgaussianVec.integrable_norm_euclideanSpace {J : Type*} [Fintype J]
    {Z : Ω → EuclideanSpace ℝ J} {c : ℝ≥0} (hZ : IsSubgaussianVec Z c μ) :
    Integrable (fun ω ↦ ‖Z ω‖) μ := by
  have hcoord := hZ.hasSubgaussianMGF_coord_euclideanSpace
  have hsum_meas : AEMeasurable (fun ω ↦ ∑ j : J, (Z ω j) ^ 2) μ :=
    Finset.aemeasurable_fun_sum Finset.univ fun j _ ↦ (hcoord j).aemeasurable.pow_const 2
  have hnorm_meas : AEStronglyMeasurable (fun ω ↦ ‖Z ω‖) μ := by
    rw [show (fun ω ↦ ‖Z ω‖) = fun ω ↦ √(∑ j : J, (Z ω j) ^ 2) by
      ext ω; rw [EuclideanSpace.norm_eq]; simp [Real.norm_eq_abs, sq_abs]]
    exact (continuous_sqrt.measurable.comp_aemeasurable hsum_meas).aestronglyMeasurable
  refine Integrable.mono' (integrable_finsetSum Finset.univ fun j _ ↦ (hcoord j).integrable.abs)
    hnorm_meas (ae_of_all _ fun ω ↦ ?_)
  rw [Real.norm_of_nonneg (norm_nonneg (Z ω)),
    ← Real.sqrt_sq (Finset.sum_nonneg fun j _ ↦ abs_nonneg (Z ω j)), EuclideanSpace.norm_eq]
  refine Real.sqrt_le_sqrt <| calc
    (∑ j : J, ‖Z ω j‖ ^ 2) = ∑ j : J, |Z ω j| * |Z ω j| := by simp [Real.norm_eq_abs, sq]
    _ ≤ ∑ j : J, |Z ω j| * (∑ k : J, |Z ω k|) :=
      Finset.sum_le_sum fun j _ ↦ mul_le_mul_of_nonneg_left
        (Finset.single_le_sum (fun k _ ↦ abs_nonneg (Z ω k)) (Finset.mem_univ j)) (abs_nonneg _)
    _ = (∑ j : J, |Z ω j|) ^ 2 := by rw [← Finset.sum_mul, sq]

/-- Dimension-sharp Euclidean norm expectation bound: for every $d \in \mathbb{N}$, $c \ge 0$, and
every $c$-sub-Gaussian random vector $Z : \Omega \to \mathbb{R}^d$ on a probability space,
$\mathbb{E}[\|Z\|_2] \le 2 \sqrt{2 c d \log 5}$. -/
theorem IsSubgaussianVec.integral_norm_le_two_mul_sqrt_euclideanSpace [IsProbabilityMeasure μ]
    {d : ℕ} {Z : Ω → EuclideanSpace ℝ (Fin d)} {c : ℝ≥0} (hZ : IsSubgaussianVec Z c μ) :
    ∫ ω, ‖Z ω‖ ∂μ ≤ 2 * √(2 * c * d * Real.log 5) := by
  obtain ⟨N, hNne, hNsub, hcover, hcard⟩ :=
    exists_finset_isCover_closedBall_card_le d (ε := (1 / 2 : ℝ≥0)) (by norm_num)
  have hcard5 : (N.card : ℝ) ≤ 5 ^ d := by
    rwa [show (1 + 2 / ((1 / 2 : ℝ≥0) : ℝ)) = 5 by norm_num] at hcard
  have hlog : Real.log N.card ≤ d * Real.log 5 :=
    (Real.log_le_log (by exact_mod_cast hNne.card_pos) hcard5).trans_eq (Real.log_pow 5 d)
  calc ∫ ω, ‖Z ω‖ ∂μ
    _ ≤ √(2 * c * Real.log N.card) / (1 - ((1 / 2 : ℝ≥0) : ℝ)) :=
      hZ.integral_norm_le_of_isCover_sphere hNne hNsub (by norm_num)
        (hcover.anti Metric.sphere_subset_closedBall) hZ.integrable_norm_euclideanSpace
    _ = 2 * √(2 * c * Real.log N.card) := by norm_num; ring
    _ ≤ 2 * √(2 * c * d * Real.log 5) :=
      mul_le_mul_of_nonneg_left (Real.sqrt_le_sqrt (by nlinarith [c.coe_nonneg])) zero_le_two

/-- Dimension-sharp Euclidean norm tail bound: for every $d \in \mathbb{N}$, $c > 0$, every
$c$-sub-Gaussian random vector $Z : \Omega \to \mathbb{R}^d$, and every $t \ge 0$,
$\mu^{\mathrm{real}}\{\|Z\|_2 \ge t\} \le 5^d \exp(-t^2 / (8 c))$. -/
theorem IsSubgaussianVec.measure_norm_ge_le_five_pow_mul_exp
    {d : ℕ} {Z : Ω → EuclideanSpace ℝ (Fin d)} {c : ℝ≥0}
    (hZ : IsSubgaussianVec Z c μ) (hc : 0 < c) {t : ℝ} (ht : 0 ≤ t) :
    μ.real {ω | t ≤ ‖Z ω‖} ≤ 5 ^ d * Real.exp (-t ^ 2 / (8 * c)) := by
  obtain ⟨N, hNne, hNsub, hcover, hcard⟩ :=
    exists_finset_isCover_closedBall_card_le d (ε := (1 / 2 : ℝ≥0)) (by norm_num)
  have hcard5 : (N.card : ℝ) ≤ 5 ^ d := by
    rwa [show (1 + 2 / ((1 / 2 : ℝ≥0) : ℝ)) = 5 by norm_num] at hcard
  calc μ.real {ω | t ≤ ‖Z ω‖}
    _ ≤ N.card * Real.exp (-((1 - ((1 / 2 : ℝ≥0) : ℝ)) * t) ^ 2 / (2 * c)) :=
      hZ.measure_norm_ge_le_of_isCover_sphere hNne hNsub (by norm_num)
        (hcover.anti Metric.sphere_subset_closedBall) hc ht
    _ = N.card * Real.exp (-t ^ 2 / (8 * c)) := by congr 2; push_cast; ring
    _ ≤ 5 ^ d * Real.exp (-t ^ 2 / (8 * c)) :=
      mul_le_mul_of_nonneg_right hcard5 (Real.exp_pos _).le

end MetricNetConcentration

/-! ### 5. Constructive Rademacher Witnesses and Non-Vacuity -/

section RademacherWitnesses

/-- Finite product of fair-coin Bernoulli measures on `J → Bool`, modeling independent uniform
binary draws. -/
noncomputable def rademacherProductMeasure (J : Type*) [Fintype J] : Measure (J → Bool) :=
  Measure.pi fun _ : J ↦ bernoulliMeasure true false ⟨1 / 2, by constructor <;> norm_num⟩

/-- Definitional equality for `rademacherProductMeasure`. -/
lemma rademacherProductMeasure_def (J : Type*) [Fintype J] :
    rademacherProductMeasure J = Measure.pi fun _ : J ↦
      bernoulliMeasure true false ⟨1 / 2, by constructor <;> norm_num⟩ := rfl

/-- `rademacherProductMeasure J` is a probability measure for every finite index type `J`. -/
scoped instance instIsProbabilityMeasureRademacherProductMeasure (J : Type*) [Fintype J] :
    IsProbabilityMeasure (rademacherProductMeasure J) := by
  rw [rademacherProductMeasure_def]; infer_instance

/-- Canonical Euclidean Rademacher sign vector $\omega \mapsto (\pm 1)_{j \in J} \in \mathbb{R}^J$
on `J → Bool`. -/
noncomputable def rademacherEuclideanVec (J : Type*) (ω : J → Bool) : EuclideanSpace ℝ J :=
  WithLp.toLp 2 fun j ↦ if ω j then (1 : ℝ) else -1

/-- Definitional equality for `rademacherEuclideanVec`. -/
lemma rademacherEuclideanVec_def (J : Type*) :
    rademacherEuclideanVec J =
      fun ω : J → Bool ↦ WithLp.toLp 2 fun j ↦ if ω j then (1 : ℝ) else -1 := rfl

/-- Coordinate evaluation of `rademacherEuclideanVec`. -/
@[simp, grind =] lemma rademacherEuclideanVec_apply (J : Type*) (ω : J → Bool) (j : J) :
    rademacherEuclideanVec J ω j = if ω j then 1 else -1 := rfl

/-- Every sample point $\omega \in J \to \mathrm{Bool}$ of `rademacherEuclideanVec J` has Euclidean
norm $\sqrt{|J|}$. -/
@[simp] theorem norm_rademacherEuclideanVec (J : Type*) [Fintype J] (ω : J → Bool) :
    ‖rademacherEuclideanVec J ω‖ = √(Fintype.card J) := by
  rw [EuclideanSpace.norm_eq]
  have hsq : ∀ j : J, ‖rademacherEuclideanVec J ω j‖ ^ 2 = 1 := fun j ↦ by
    rw [rademacherEuclideanVec_apply]; cases ω j <;> norm_num
  simp_rw [hsq]; simp

/-- A vector of mutually independent symmetric Rademacher signs in $\{-1, +1\}^J$ is
$1$-sub-Gaussian in `EuclideanSpace ℝ J` under `rademacherProductMeasure J`. -/
theorem isSubgaussianVec_rademacherEuclideanVec (J : Type*) [Fintype J] :
    IsSubgaussianVec (rademacherEuclideanVec J) 1 (rademacherProductMeasure J) := by
  let μ₀ : Measure Bool := bernoulliMeasure true false ⟨1 / 2, by constructor <;> norm_num⟩
  let φ : Bool → ℝ := fun b ↦ if b then 1 else -1
  have hφ : Measurable φ := Measurable.of_discrete
  have hindep : iIndepFun (fun (j : J) (ω : J → Bool) ↦ φ (ω j)) (rademacherProductMeasure J) := by
    rw [rademacherProductMeasure_def]; exact iIndepFun_pi fun _ ↦ hφ.aemeasurable
  have hmeas : ∀ j : J, AEMeasurable (fun ω : J → Bool ↦ φ (ω j)) (rademacherProductMeasure J) :=
    fun j ↦ (hφ.comp (measurable_pi_apply j)).aemeasurable
  have habs : ∀ j : J, ∀ᵐ ω ∂rademacherProductMeasure J, |φ (ω j)| ≤ 1 :=
    fun j ↦ ae_of_all _ fun ω ↦ by dsimp only [φ]; cases ω j <;> norm_num
  have hmean : ∀ j : J, ∫ ω, φ (ω j) ∂rademacherProductMeasure J = 0 := fun j ↦ by
    rw [rademacherProductMeasure_def]
    have hint : ∫ ω : J → Bool, φ (ω j) ∂Measure.pi (fun _ : J ↦ μ₀) = ∫ b, φ b ∂μ₀ := by
      conv_rhs => rw [← (measurePreserving_eval (fun _ : J ↦ μ₀) j).map_eq]
      exact (integral_map (measurable_pi_apply j).aemeasurable hφ.aestronglyMeasurable).symm
    rw [hint]; dsimp only [μ₀, φ]; rw [integral_bernoulliMeasure]; norm_num
  exact isSubgaussianVec_euclideanSpace_of_iIndepFun_abs_le_one hindep hmeas habs hmean

/-- The two-coordinate Rademacher vector on `Fin 2 → Bool` does not vanish almost surely under
`rademacherProductMeasure (Fin 2)`. -/
theorem not_ae_eq_zero_rademacherEuclideanVec_fin_two :
    ¬ rademacherEuclideanVec (Fin 2) =ᵐ[rademacherProductMeasure (Fin 2)] 0 := by
  intro hae
  have hfalse : ∀ᵐ _ω ∂rademacherProductMeasure (Fin 2), False := by
    filter_upwards [hae] with ω hω
    have h0 : ‖rademacherEuclideanVec (Fin 2) ω‖ = 0 := by simp [hω]
    rw [norm_rademacherEuclideanVec] at h0
    linarith [show (0 : ℝ) < √(Fintype.card (Fin 2)) by norm_num]
  rw [ae_iff] at hfalse; simp at hfalse

/-- Non-vacuity witness on the nontrivial probability space `Fin 2 → Bool` and nontrivial Hilbert
space `EuclideanSpace ℝ (Fin 2)`: there exists a $1$-sub-Gaussian random vector that is not
almost-everywhere zero. -/
theorem exists_nontrivial_isSubgaussianVec :
    Nontrivial (Fin 2 → Bool) ∧ Nontrivial (EuclideanSpace ℝ (Fin 2)) ∧
      ∃ Z : (Fin 2 → Bool) → EuclideanSpace ℝ (Fin 2),
        IsSubgaussianVec Z 1 (rademacherProductMeasure (Fin 2)) ∧
        ¬ Z =ᵐ[rademacherProductMeasure (Fin 2)] 0 :=
  ⟨inferInstance, inferInstance, rademacherEuclideanVec (Fin 2),
    isSubgaussianVec_rademacherEuclideanVec (Fin 2), not_ae_eq_zero_rademacherEuclideanVec_fin_two⟩

/-- Negative witness on `Fin 2 → Bool`: the constant unit basis vector $e_0 \in \mathbb{R}^2$ is
not $c$-sub-Gaussian for any variance proxy $c \ge 0$. -/
theorem not_isSubgaussianVec_const_single_fin_two (c : ℝ≥0) :
    ¬ IsSubgaussianVec
        (fun _ : Fin 2 → Bool ↦ EuclideanSpace.single (0 : Fin 2) (1 : ℝ))
        c (rademacherProductMeasure (Fin 2)) := by
  intro hZ
  have hproj := hZ (EuclideanSpace.single (0 : Fin 2) (1 : ℝ))
  rw [show (fun _ : Fin 2 → Bool ↦ inner ℝ (EuclideanSpace.single (0 : Fin 2) (1 : ℝ))
      (EuclideanSpace.single (0 : Fin 2) (1 : ℝ))) = fun _ ↦ (1 : ℝ) by ext _; simp] at hproj
  exact not_hasSubgaussianMGF_const_of_ne_zero (μ := rademacherProductMeasure (Fin 2))
    one_ne_zero _ hproj

/-- Non-tautology witness on `Fin 2 → Bool`: for every variance proxy $c \ge 0$, there exists a
random vector in `EuclideanSpace ℝ (Fin 2)` failing `IsSubgaussianVec Z c P`. -/
theorem exists_nontrivial_not_isSubgaussianVec (c : ℝ≥0) :
    Nontrivial (Fin 2 → Bool) ∧ Nontrivial (EuclideanSpace ℝ (Fin 2)) ∧
      ∃ Z : (Fin 2 → Bool) → EuclideanSpace ℝ (Fin 2),
        ¬ IsSubgaussianVec Z c (rademacherProductMeasure (Fin 2)) :=
  ⟨inferInstance, inferInstance, fun _ ↦ EuclideanSpace.single (0 : Fin 2) (1 : ℝ),
    not_isSubgaussianVec_const_single_fin_two c⟩

end RademacherWitnesses

end ProbabilityTheory
