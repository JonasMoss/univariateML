module

public import PaperLib.Probability.Concentration.EmpiricalDensityBernstein
public import PaperLib.Probability.FunctionalLimit.PathConvergence
public import Mathlib.Probability.Distributions.Gaussian.Multivariate
public import Mathlib.Topology.ContinuousMap.Bounded.Normed
public import TauCeti.Probability.Moments.Covariance

import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import TauCeti.MeasureTheory.Function.TendstoInDistribution

/-!
# Empirical Processes on Bounded Functions, $P$-Donsker Classes, and Supremum Rates

This module develops the foundational empirical process framework on classes of bounded continuous
functions `ℱ : Set (α →ᵇ ℝ)`, the canonical $P$-Donsker definition on the compact metric quotient
`ProbabilityTheory.EmpQuot ℱ`, and supremum-norm convergence with $O_{\mathbb{P}}(n^{-1/2})$
discrepancy rates:

1. **Empirical Process Quotient and Continuous Realizations**:
   - Separation quotient `ProbabilityTheory.EmpQuot ℱ` of the uniform closure `closure ℱ` with
     canonical projection `ProbabilityTheory.toEmpQuot`, compactness under total boundedness
     (`ProbabilityTheory.compactSpace_empQuot`), and density of the image of `ℱ`
     (`ProbabilityTheory.dense_range_toEmpQuot`).
   - Normalized empirical process functional `ProbabilityTheory.empProcFun`, linearity and uniform
     Lipschitz estimates, continuous realization `ProbabilityTheory.empProcContinuous` in
     `C(EmpQuot ℱ, ℝ)`, supremum-norm identification
     `ProbabilityTheory.norm_empProcContinuous_eq_sSup`, and Borel measurability
     `ProbabilityTheory.measurable_empProcContinuous`.
2. **$P$-Donsker Classes and Supremum Convergence Rates**:
   - Canonical $P$-Donsker predicate `ProbabilityTheory.IsPDonsker` and uniqueness of the limiting
     centered Gaussian bridge law `ProbabilityTheory.existsUnique_limitLaw_of_isPDonsker`.
   - Continuous-mapping convergence in distribution of `‖empProcContinuous · P X ℱ‖` and
     `sSup ((fun g ↦ |empProcFun n P X ω g|) '' ℱ)` to `‖·‖` under `G`.
   - Uniform $O_{\mathbb{P}}(n^{-1/2})$ discrepancy rate
     `ProbabilityTheory.isBigOInProbability_empiricalSupDiscrepancy_of_isPDonsker` and its
     `ℕ+` counterpart
     `ProbabilityTheory.isBigOInProbability_pnat_empiricalSupDiscrepancy_of_isPDonsker`.

## Main declarations

- `ProbabilityTheory.EmpQuot`, `ProbabilityTheory.toEmpQuot`, `ProbabilityTheory.toEmpQuot_def`,
  `ProbabilityTheory.dist_toEmpQuot`, `ProbabilityTheory.compactSpace_empQuot`,
  `ProbabilityTheory.dense_range_toEmpQuot`.
- `ProbabilityTheory.integrable_coe_bounded`, `ProbabilityTheory.measurable_of_mem_closure`.
- `ProbabilityTheory.empProcFun`, `ProbabilityTheory.empProcFun_def`,
  `ProbabilityTheory.empProcFun_zero_left`, `ProbabilityTheory.empProcFun_zero_right`,
  `ProbabilityTheory.empProcFun_neg`, `ProbabilityTheory.empProcFun_smul`,
  `ProbabilityTheory.empProcFun_add`, `ProbabilityTheory.empProcFun_sub`,
  `ProbabilityTheory.abs_empProcFun_sub_le`.
- `ProbabilityTheory.empProcContinuous`, `ProbabilityTheory.empProcContinuous_apply`,
  `ProbabilityTheory.empProcContinuous_zero_left`,
  `ProbabilityTheory.dist_empProcContinuous_apply_le`,
  `ProbabilityTheory.norm_empProcContinuous_eq_sSup`,
  `ProbabilityTheory.measurable_empProcContinuous`.
- `ProbabilityTheory.IsPDonsker`, `ProbabilityTheory.isPDonsker_def`,
  `ProbabilityTheory.isPDonsker_iff`, `ProbabilityTheory.IsPDonsker.measurable_mem`,
  `ProbabilityTheory.IsPDonsker.totallyBounded`,
  `ProbabilityTheory.IsPDonsker.isProbabilityMeasure`,
  `ProbabilityTheory.IsPDonsker.exists_limitLaw`,
  `ProbabilityTheory.existsUnique_limitLaw_of_isPDonsker`.
- `ProbabilityTheory.tendstoInDistribution_norm_empProcContinuous_of_isPDonsker`,
  `ProbabilityTheory.tendstoInDistribution_sSup_abs_empProcFun_of_isPDonsker`,
  `ProbabilityTheory.isBigOInProbability_empiricalSupDiscrepancy_of_isPDonsker`,
  `ProbabilityTheory.isBigOInProbability_pnat_empiricalSupDiscrepancy_of_isPDonsker`.
-/

@[expose] public section

noncomputable section

open BoundedContinuousFunction Filter MeasureTheory Metric Set TopologicalSpace
open scoped BigOperators ENNReal NNReal ProbabilityTheory Topology

namespace ProbabilityTheory

/-! ### 1. Empirical Processes on Bounded Functions and $P$-Donsker Classes -/

section EmpiricalProcessQuotient

variable {α : Type*} [TopologicalSpace α]

/-- Separation quotient of the uniform closure `closure ℱ` in `α →ᵇ ℝ`, providing the compact
metric domain for continuous empirical processes when `ℱ` is totally bounded. -/
abbrev EmpQuot (ℱ : Set (α →ᵇ ℝ)) : Type _ := SeparationQuotient (closure ℱ)

/-- Canonical projection from `closure ℱ` into `EmpQuot ℱ`. -/
def toEmpQuot (ℱ : Set (α →ᵇ ℝ)) {g : α →ᵇ ℝ} (hg : g ∈ closure ℱ) : EmpQuot ℱ :=
  SeparationQuotient.mk ⟨g, hg⟩

lemma toEmpQuot_def (ℱ : Set (α →ᵇ ℝ)) {g : α →ᵇ ℝ} (hg : g ∈ closure ℱ) :
    toEmpQuot ℱ hg = SeparationQuotient.mk ⟨g, hg⟩ := rfl

@[simp, grind =]
lemma dist_toEmpQuot (ℱ : Set (α →ᵇ ℝ)) {g₁ g₂ : α →ᵇ ℝ} (hg₁ : g₁ ∈ closure ℱ)
    (hg₂ : g₂ ∈ closure ℱ) :
    dist (toEmpQuot ℱ hg₁) (toEmpQuot ℱ hg₂) = dist g₁ g₂ := rfl

/-- When `ℱ` is totally bounded in `α →ᵇ ℝ`, `EmpQuot ℱ` is a compact metric space. -/
lemma compactSpace_empQuot {ℱ : Set (α →ᵇ ℝ)} (hℱ : TotallyBounded ℱ) :
    CompactSpace (EmpQuot ℱ) := by
  have hcomp : IsCompact (closure ℱ) :=
    isCompact_iff_totallyBounded_isComplete.mpr ⟨hℱ.closure, isClosed_closure.isComplete⟩
  have : CompactSpace (closure ℱ) := isCompact_iff_compactSpace.mp hcomp
  have hsurj : Function.Surjective (SeparationQuotient.mk : closure ℱ → EmpQuot ℱ) :=
    SeparationQuotient.surjective_mk
  exact isCompact_univ_iff.mp
    (Set.range_eq_univ.mpr hsurj ▸ isCompact_range SeparationQuotient.continuous_mk)

/-- The canonical image of `ℱ` in `EmpQuot ℱ` is dense in `EmpQuot ℱ`. -/
lemma dense_range_toEmpQuot (ℱ : Set (α →ᵇ ℝ)) :
    Dense (Set.range fun g : ℱ ↦ toEmpQuot ℱ (subset_closure g.2)) := by
  rw [Metric.dense_iff]
  intro q r hr
  obtain ⟨⟨h, hh⟩, hq⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q
  subst hq
  obtain ⟨g, hg, hgh⟩ := Metric.mem_closure_iff.mp hh r hr
  let q₁ : EmpQuot ℱ := toEmpQuot ℱ (subset_closure hg)
  let q₂ : EmpQuot ℱ := SeparationQuotient.mk (X := closure ℱ) ⟨h, hh⟩
  have hd : dist q₁ q₂ < r := by
    change dist (SeparationQuotient.mk (X := closure ℱ) ⟨g, subset_closure hg⟩)
      (SeparationQuotient.mk (X := closure ℱ) ⟨h, hh⟩) < r
    rw [SeparationQuotient.dist_mk, Subtype.dist_eq, dist_comm]
    exact hgh
  exact ⟨q₁, hd, ⟨⟨g, hg⟩, rfl⟩⟩

end EmpiricalProcessQuotient

section EmpiricalProcessMaps

variable {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α]

/-- Normalized empirical process functional
`g ↦ √n * (n⁻¹ * ∑ i ∈ Finset.range n, g (X i ω) - ∫ x, g x ∂P)` on `α →ᵇ ℝ`
(evaluating to `0` when `n = 0`). -/
def empProcFun (n : ℕ) (P : Measure α) (X : ℕ → Ω → α)
    (ω : Ω) (g : α →ᵇ ℝ) : ℝ :=
  √(n : ℝ) * ((n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, g (X i ω) - ∫ x, g x ∂P)

lemma empProcFun_def (n : ℕ) (P : Measure α) (X : ℕ → Ω → α)
    (ω : Ω) (g : α →ᵇ ℝ) :
    empProcFun n P X ω g =
      √(n : ℝ) * ((n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, g (X i ω) - ∫ x, g x ∂P) := rfl

@[simp, grind =]
theorem empProcFun_zero_left (P : Measure α) (X : ℕ → Ω → α)
    (ω : Ω) (g : α →ᵇ ℝ) :
    empProcFun 0 P X ω g = 0 := by
  simp [empProcFun]

@[simp, grind =]
theorem empProcFun_zero_right (n : ℕ) (P : Measure α) (X : ℕ → Ω → α)
    (ω : Ω) :
    empProcFun n P X ω 0 = 0 := by
  simp [empProcFun]

/-- Negation linearity of `empProcFun`. -/
theorem empProcFun_neg (n : ℕ) (P : Measure α) (X : ℕ → Ω → α)
    (ω : Ω) (g : α →ᵇ ℝ) :
    empProcFun n P X ω (-g) = -empProcFun n P X ω g := by
  rw [empProcFun_def, empProcFun_def]
  simp only [neg_apply, Finset.sum_neg_distrib, integral_neg]
  ring

/-- Scalar-multiplication homogeneity of `empProcFun`. -/
theorem empProcFun_smul (n : ℕ) (P : Measure α) (X : ℕ → Ω → α)
    (ω : Ω) (c : ℝ) (g : α →ᵇ ℝ) :
    empProcFun n P X ω (c • g) = c * empProcFun n P X ω g := by
  rw [empProcFun_def, empProcFun_def]
  simp only [smul_apply, smul_eq_mul, ← Finset.mul_sum, integral_const_mul]
  ring

/-- Every measurable bounded continuous function is integrable against any finite measure. -/
lemma integrable_coe_bounded (P : Measure α) [IsFiniteMeasure P]
    {g : α →ᵇ ℝ} (hg : Measurable (g : α → ℝ)) :
    Integrable (g : α → ℝ) P :=
  Integrable.of_bound hg.aestronglyMeasurable ‖g‖ (ae_of_all P fun x ↦ g.norm_coe_le_norm x)

/-- Measurability of functions in the uniform closure of a measurable class `ℱ : Set (α →ᵇ ℝ)`. -/
lemma measurable_of_mem_closure {ℱ : Set (α →ᵇ ℝ)}
    (hℱ : ∀ g ∈ ℱ, Measurable (g : α → ℝ)) {g : α →ᵇ ℝ} (hg : g ∈ closure ℱ) :
    Measurable (g : α → ℝ) := by
  obtain ⟨u, hu_mem, hu_lim⟩ := mem_closure_iff_seq_limit.mp hg
  refine measurable_of_tendsto_metrizable (fun k ↦ hℱ (u k) (hu_mem k))
    (tendsto_pi_nhds.mpr fun x ↦ ?_)
  exact ((BoundedContinuousFunction.evalCLM ℝ x).continuous.tendsto g).comp hu_lim

/-- Additivity of `empProcFun` for measurable bounded continuous functions under a finite
measure. -/
theorem empProcFun_add (n : ℕ) (P : Measure α) [IsFiniteMeasure P]
    (X : ℕ → Ω → α) (ω : Ω) {g₁ g₂ : α →ᵇ ℝ}
    (hg₁ : Measurable (g₁ : α → ℝ)) (hg₂ : Measurable (g₂ : α → ℝ)) :
    empProcFun n P X ω (g₁ + g₂) = empProcFun n P X ω g₁ + empProcFun n P X ω g₂ := by
  rw [empProcFun_def, empProcFun_def, empProcFun_def]
  simp only [add_apply, Finset.sum_add_distrib]
  rw [integral_add (integrable_coe_bounded P hg₁) (integrable_coe_bounded P hg₂)]
  ring

/-- Subtraction linearity of `empProcFun` for measurable bounded continuous functions under a
finite measure. -/
theorem empProcFun_sub (n : ℕ) (P : Measure α) [IsFiniteMeasure P]
    (X : ℕ → Ω → α) (ω : Ω) {g₁ g₂ : α →ᵇ ℝ}
    (hg₁ : Measurable (g₁ : α → ℝ)) (hg₂ : Measurable (g₂ : α → ℝ)) :
    empProcFun n P X ω (g₁ - g₂) = empProcFun n P X ω g₁ - empProcFun n P X ω g₂ := by
  rw [sub_eq_add_neg, empProcFun_add n P X ω hg₁ hg₂.neg, empProcFun_neg, sub_eq_add_neg]

/-- Uniform Lipschitz bound on `empProcFun n P X ω`: for any two measurable bounded continuous
functions `g₁, g₂ : α →ᵇ ℝ`,
`|empProcFun n P X ω g₁ - empProcFun n P X ω g₂| ≤ 2 * √n * dist g₁ g₂`. -/
theorem abs_empProcFun_sub_le (P : Measure α) [IsProbabilityMeasure P]
    (X : ℕ → Ω → α) (n : ℕ) (ω : Ω) {g₁ g₂ : α →ᵇ ℝ}
    (hg₁ : Measurable (g₁ : α → ℝ)) (hg₂ : Measurable (g₂ : α → ℝ)) :
    |empProcFun n P X ω g₁ - empProcFun n P X ω g₂| ≤ 2 * √(n : ℝ) * dist g₁ g₂ := by
  rw [← empProcFun_sub n P X ω hg₁ hg₂, empProcFun_def, abs_mul,
    abs_of_nonneg (Real.sqrt_nonneg _)]
  have hint : |∫ x, (g₁ - g₂) x ∂P| ≤ dist g₁ g₂ := by
    calc |∫ x, (g₁ - g₂) x ∂P|
      _ = ‖∫ x, (g₁ - g₂) x ∂P‖ := (Real.norm_eq_abs _).symm
      _ ≤ ∫ x, ‖(g₁ - g₂) x‖ ∂P := norm_integral_le_integral_norm _
      _ ≤ ∫ _x : α, dist g₁ g₂ ∂P := by
          refine integral_mono (integrable_coe_bounded P (hg₁.sub hg₂)).norm
            (integrable_const _) fun x ↦ ?_
          simpa [Real.norm_eq_abs, dist_eq_norm] using (g₁ - g₂).norm_coe_le_norm x
      _ = dist g₁ g₂ := by simp
  have hemp : |(n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, (g₁ - g₂) (X i ω)| ≤ dist g₁ g₂ := by
    rcases Nat.eq_zero_or_pos n with rfl | hn
    · simp [dist_nonneg]
    · have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
      rw [abs_mul, abs_of_nonneg (inv_nonneg.mpr hn_pos.le)]
      calc (n : ℝ)⁻¹ * |∑ i ∈ Finset.range n, (g₁ - g₂) (X i ω)|
        _ ≤ (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, |(g₁ - g₂) (X i ω)| :=
            mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) (inv_nonneg.mpr hn_pos.le)
        _ ≤ (n : ℝ)⁻¹ * ∑ _i ∈ Finset.range n, dist g₁ g₂ := by
            refine mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ ?_)
              (inv_nonneg.mpr hn_pos.le)
            simpa [Real.norm_eq_abs, dist_eq_norm] using (g₁ - g₂).norm_coe_le_norm (X i ω)
        _ = dist g₁ g₂ := by
            simp [hn_pos.ne']
  have hdiff : |(n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, (g₁ - g₂) (X i ω) - ∫ x, (g₁ - g₂) x ∂P| ≤
      2 * dist g₁ g₂ := by
    linarith [abs_sub ((n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, (g₁ - g₂) (X i ω))
      (∫ x, (g₁ - g₂) x ∂P)]
  calc √(n : ℝ) * |(n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, (g₁ - g₂) (X i ω) - ∫ x, (g₁ - g₂) x ∂P|
    _ ≤ √(n : ℝ) * (2 * dist g₁ g₂) := mul_le_mul_of_nonneg_left hdiff (Real.sqrt_nonneg _)
    _ = 2 * √(n : ℝ) * dist g₁ g₂ := by ring

/-- Continuous sample-path realization of the empirical process on `EmpQuot ℱ` for measurable
classes `ℱ` under a probability measure `P` (defaulting to `0` outside that domain). -/
def empProcContinuous (n : ℕ) (P : Measure α) (X : ℕ → Ω → α)
    (ℱ : Set (α →ᵇ ℝ)) (ω : Ω) : C(EmpQuot ℱ, ℝ) := by
  classical
  exact if h : IsProbabilityMeasure P ∧ ∀ g ∈ ℱ, Measurable (g : α → ℝ) then
    let _ := h.1
    let f : ↥(closure ℱ) → ℝ := fun u ↦ empProcFun n P X ω u.1
    have hlip : LipschitzWith (Real.toNNReal (2 * √(n : ℝ))) f :=
      LipschitzWith.of_dist_le_mul fun u v ↦ by
        rw [Real.coe_toNNReal _ (by positivity), Real.dist_eq]
        exact abs_empProcFun_sub_le P X n ω
          (measurable_of_mem_closure h.2 u.2) (measurable_of_mem_closure h.2 v.2)
    ⟨SeparationQuotient.lift f fun u v huv ↦ by
        have hdist : dist u v = 0 := Metric.inseparable_iff.mp huv
        have h0 := hlip.dist_le_mul u v
        rw [hdist, mul_zero, dist_le_zero] at h0
        exact h0,
      SeparationQuotient.continuous_lift hlip.continuous⟩
  else 0

theorem empProcContinuous_apply {P : Measure α} [IsProbabilityMeasure P]
    {X : ℕ → Ω → α} {ℱ : Set (α →ᵇ ℝ)} (hℱ : ∀ g ∈ ℱ, Measurable (g : α → ℝ))
    (n : ℕ) (ω : Ω) {g : α →ᵇ ℝ} (hg : g ∈ closure ℱ) :
    empProcContinuous n P X ℱ ω (toEmpQuot ℱ hg) = empProcFun n P X ω g := by
  classical
  have hcond : IsProbabilityMeasure P ∧ ∀ g ∈ ℱ, Measurable (g : α → ℝ) := ⟨‹_›, hℱ⟩
  rw [empProcContinuous, dite_eq_left hcond]
  rfl

@[simp, grind =]
theorem empProcContinuous_zero_left (P : Measure α) (X : ℕ → Ω → α)
    (ℱ : Set (α →ᵇ ℝ)) (ω : Ω) :
    empProcContinuous 0 P X ℱ ω = 0 := by
  classical
  by_cases hcond : IsProbabilityMeasure P ∧ ∀ g ∈ ℱ, Measurable (g : α → ℝ)
  · ext q
    obtain ⟨⟨g, hg⟩, hq⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q
    subst hq
    have := hcond.1
    change empProcContinuous 0 P X ℱ ω (toEmpQuot ℱ hg) = 0
    rw [empProcContinuous_apply hcond.2 0 ω hg, empProcFun_zero_left]
  · simp [empProcContinuous, hcond]

/-- Lipschitz modulus bound for `empProcContinuous` on `EmpQuot ℱ`. -/
theorem dist_empProcContinuous_apply_le {P : Measure α}
    [IsProbabilityMeasure P] {X : ℕ → Ω → α} {ℱ : Set (α →ᵇ ℝ)}
    (hℱ : ∀ g ∈ ℱ, Measurable (g : α → ℝ)) (n : ℕ) (ω : Ω) (q₁ q₂ : EmpQuot ℱ) :
    dist (empProcContinuous n P X ℱ ω q₁) (empProcContinuous n P X ℱ ω q₂) ≤
      2 * √(n : ℝ) * dist q₁ q₂ := by
  obtain ⟨⟨g₁, hg₁⟩, hq₁⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q₁
  obtain ⟨⟨g₂, hg₂⟩, hq₂⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q₂
  subst hq₁ hq₂
  change dist (empProcContinuous n P X ℱ ω (toEmpQuot ℱ hg₁))
    (empProcContinuous n P X ℱ ω (toEmpQuot ℱ hg₂)) ≤
    2 * √(n : ℝ) * dist (toEmpQuot ℱ hg₁) (toEmpQuot ℱ hg₂)
  rw [empProcContinuous_apply hℱ n ω hg₁, empProcContinuous_apply hℱ n ω hg₂, dist_toEmpQuot,
    Real.dist_eq]
  exact abs_empProcFun_sub_le P X n ω
    (measurable_of_mem_closure hℱ hg₁) (measurable_of_mem_closure hℱ hg₂)

/- On `C(EmpQuot ℱ, ℝ)` equipped with any `CompactSpace (EmpQuot ℱ)` instance, the supremum norm
of `empProcContinuous n P X ℱ ω` equals `sSup ((fun g ↦ |empProcFun n P X ω g|) '' ℱ)`. -/
private theorem norm_empProcContinuous_eq_sSup_of_compactSpace {P : Measure α}
    [IsProbabilityMeasure P] {X : ℕ → Ω → α} {ℱ : Set (α →ᵇ ℝ)}
    [CompactSpace (EmpQuot ℱ)] (hℱ : ∀ g ∈ ℱ, Measurable (g : α → ℝ))
    (n : ℕ) (ω : Ω) :
    ‖empProcContinuous n P X ℱ ω‖ =
      sSup ((fun g : α →ᵇ ℝ ↦ |empProcFun n P X ω g|) '' ℱ) := by
  rw [ContinuousMap.norm_eq_iSup_norm]
  rcases ℱ.eq_empty_or_nonempty with rfl | hℱ_ne
  · have hemp : IsEmpty (EmpQuot (∅ : Set (α →ᵇ ℝ))) := by
      refine ⟨fun q ↦ ?_⟩
      obtain ⟨⟨g, hg⟩, _⟩ := SeparationQuotient.surjective_mk (X := closure ∅) q
      rw [closure_empty] at hg
      exact hg
    simp
  · obtain ⟨g₀, hg₀⟩ := hℱ_ne
    have : Nonempty (EmpQuot ℱ) := ⟨toEmpQuot ℱ (subset_closure hg₀)⟩
    have : Nonempty ℱ := ⟨⟨g₀, hg₀⟩⟩
    let γ := empProcContinuous n P X ℱ ω
    have hcont : Continuous (fun q : EmpQuot ℱ ↦ ‖γ q‖) := continuous_norm.comp γ.continuous
    have hbdd : BddAbove (Set.range fun q : EmpQuot ℱ ↦ ‖γ q‖) :=
      (isCompact_range hcont).bddAbove
    have hdense := dense_range_toEmpQuot ℱ
    have hbdd_sub : BddAbove (Set.range fun g : ℱ ↦ ‖γ (toEmpQuot ℱ (subset_closure g.2))‖) :=
      let ⟨M, hM⟩ := hbdd; ⟨M, fun _ ⟨g, hg⟩ ↦ hg ▸ hM ⟨_, rfl⟩⟩
    have hciSup : (⨆ q : EmpQuot ℱ, ‖γ q‖) =
        ⨆ g : ℱ, ‖γ (toEmpQuot ℱ (subset_closure g.2))‖ := by
      refine le_antisymm (ciSup_le fun q ↦ isClosed_Iic.closure_subset_iff.mpr
        (by rintro _ ⟨_, ⟨g, rfl⟩, rfl⟩; exact le_ciSup hbdd_sub g)
        (hcont.continuousOn.image_closure (Set.mem_image_of_mem _ (hdense q))))
        (ciSup_le fun g ↦ le_ciSup hbdd _)
    have himg : Set.range (fun g : ℱ ↦ ‖γ (toEmpQuot ℱ (subset_closure g.2))‖) =
        (fun g : α →ᵇ ℝ ↦ |empProcFun n P X ω g|) '' ℱ := by
      ext r
      simp only [Set.mem_range, Subtype.exists, Set.mem_image, Real.norm_eq_abs]
      constructor
      · rintro ⟨g, hg, rfl⟩
        exact ⟨g, hg, by rw [empProcContinuous_apply hℱ n ω (subset_closure hg)]⟩
      · rintro ⟨g, hg, rfl⟩
        exact ⟨g, hg, by rw [empProcContinuous_apply hℱ n ω (subset_closure hg)]⟩
    rw [hciSup, ← sSup_range, himg]

/-- Supremum-norm identification
`‖empProcContinuous n P X ℱ ω‖ = sSup ((|empProcFun n P X ω ·|) '' ℱ)` under
`TotallyBounded ℱ`. -/
theorem norm_empProcContinuous_eq_sSup {P : Measure α}
    [IsProbabilityMeasure P] {X : ℕ → Ω → α} {ℱ : Set (α →ᵇ ℝ)}
    (hℱ_meas : ∀ g ∈ ℱ, Measurable (g : α → ℝ)) (hℱ_tb : TotallyBounded ℱ)
    (n : ℕ) (ω : Ω) :
    let _ := compactSpace_empQuot hℱ_tb
    ‖empProcContinuous n P X ℱ ω‖ =
      sSup ((fun g : α →ᵇ ℝ ↦ |empProcFun n P X ω g|) '' ℱ) := by
  let _ := compactSpace_empQuot hℱ_tb
  exact norm_empProcContinuous_eq_sSup_of_compactSpace hℱ_meas n ω

/-- Borel measurability of `ω ↦ empProcContinuous n P X ℱ ω` into `C(EmpQuot ℱ, ℝ)` when `ℱ` is
totally bounded and consists of measurable functions. -/
theorem measurable_empProcContinuous [MeasurableSpace Ω]
    {P : Measure α} [IsProbabilityMeasure P] {X : ℕ → Ω → α}
    (hX : ∀ i, Measurable (X i)) {ℱ : Set (α →ᵇ ℝ)}
    (hℱ_meas : ∀ g ∈ ℱ, Measurable (g : α → ℝ)) (hℱ_tb : TotallyBounded ℱ) (n : ℕ) :
    Measurable (empProcContinuous n P X ℱ) := by
  let _ := compactSpace_empQuot hℱ_tb
  rw [ContinuousMap.measurable_iff_eval_of_dense (dense_range_toEmpQuot ℱ)]
  rintro _ ⟨⟨g, hg⟩, rfl⟩
  have heq : (fun ω ↦ empProcContinuous n P X ℱ ω (toEmpQuot ℱ (subset_closure hg))) =
      fun ω ↦ empProcFun n P X ω g :=
    funext fun ω ↦ empProcContinuous_apply hℱ_meas n ω (subset_closure hg)
  rw [heq]
  simp_rw [empProcFun_def]
  exact measurable_const.mul ((measurable_const.mul
    (Finset.measurable_sum _ fun i _ ↦ (hℱ_meas g hg).comp (hX i))).sub measurable_const)

end EmpiricalProcessMaps

section PDonskerDefinition

/-- A class `ℱ : Set (α →ᵇ ℝ)` is **$P$-Donsker** along an i.i.d. sequence `X : ℕ → Ω → α` on
`(Ω, μ)` if:
1. every `g ∈ ℱ` is measurable as a map `α → ℝ`,
2. `ℱ` is totally bounded in the uniform norm of `α →ᵇ ℝ`, and
3. `μ` is a probability measure and there exists a Borel probability measure `G` on
   `C(EmpQuot ℱ, ℝ)` such that `empProcContinuous · P X ℱ` converges in distribution to `id`
   under `G`, and every finite projection `(γ ↦ (γ (toEmpQuot ℱ (subset_closure j.1.2)))_{j ∈ J})`
   (`J : Finset ℱ`) has centered multivariate Gaussian law with covariance matrix
   `(Cov_P(i, j))_{i, j ∈ J}`. -/
def IsPDonsker {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α] [MeasurableSpace Ω]
    (P : Measure α) (X : ℕ → Ω → α) (μ : Measure Ω) (ℱ : Set (α →ᵇ ℝ)) : Prop :=
  (∀ g ∈ ℱ, Measurable (g : α → ℝ)) ∧
    TotallyBounded ℱ ∧
    ∃ (_ : IsProbabilityMeasure μ) (G : ProbabilityMeasure C(EmpQuot ℱ, ℝ)),
      TendstoInDistribution (empProcContinuous · P X ℱ) atTop id (fun _ ↦ μ)
        (G : Measure C(EmpQuot ℱ, ℝ)) ∧
      ∀ J : Finset ℱ,
        let _ := Classical.decEq ℱ
        HasLaw
          (fun γ : C(EmpQuot ℱ, ℝ) ↦
            WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
          (multivariateGaussian 0
            (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
          (G : Measure C(EmpQuot ℱ, ℝ))

theorem isPDonsker_def {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α] [MeasurableSpace Ω]
    (P : Measure α) (X : ℕ → Ω → α) (μ : Measure Ω) (ℱ : Set (α →ᵇ ℝ)) :
    IsPDonsker P X μ ℱ =
      ((∀ g ∈ ℱ, Measurable (g : α → ℝ)) ∧
        TotallyBounded ℱ ∧
        ∃ (_ : IsProbabilityMeasure μ) (G : ProbabilityMeasure C(EmpQuot ℱ, ℝ)),
          TendstoInDistribution (empProcContinuous · P X ℱ) atTop id (fun _ ↦ μ)
            (G : Measure C(EmpQuot ℱ, ℝ)) ∧
          ∀ J : Finset ℱ,
            let _ := Classical.decEq ℱ
            HasLaw
              (fun γ : C(EmpQuot ℱ, ℝ) ↦
                WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
              (multivariateGaussian 0
                (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
              (G : Measure C(EmpQuot ℱ, ℝ))) := rfl

@[simp, grind =]
theorem isPDonsker_iff {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α] [MeasurableSpace Ω]
    {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω} {ℱ : Set (α →ᵇ ℝ)} :
    IsPDonsker P X μ ℱ ↔
      (∀ g ∈ ℱ, Measurable (g : α → ℝ)) ∧
        TotallyBounded ℱ ∧
        ∃ (_ : IsProbabilityMeasure μ) (G : ProbabilityMeasure C(EmpQuot ℱ, ℝ)),
          TendstoInDistribution (empProcContinuous · P X ℱ) atTop id (fun _ ↦ μ)
            (G : Measure C(EmpQuot ℱ, ℝ)) ∧
          ∀ J : Finset ℱ,
            let _ := Classical.decEq ℱ
            HasLaw
              (fun γ : C(EmpQuot ℱ, ℝ) ↦
                WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
              (multivariateGaussian 0
                (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
              (G : Measure C(EmpQuot ℱ, ℝ)) := Iff.rfl

/-- Every function in a $P$-Donsker class is measurable. -/
theorem IsPDonsker.measurable_mem {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α]
    [MeasurableSpace Ω] {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω}
    {ℱ : Set (α →ᵇ ℝ)} (h : IsPDonsker P X μ ℱ) :
    ∀ g ∈ ℱ, Measurable (g : α → ℝ) := h.1

/-- Every $P$-Donsker class is totally bounded in the uniform norm. -/
theorem IsPDonsker.totallyBounded {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α]
    [MeasurableSpace Ω] {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω}
    {ℱ : Set (α →ᵇ ℝ)} (h : IsPDonsker P X μ ℱ) :
    TotallyBounded ℱ := h.2.1

/-- The underlying sample measure `μ` of a $P$-Donsker tuple is a probability measure. -/
theorem IsPDonsker.isProbabilityMeasure {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α]
    [MeasurableSpace Ω] {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω}
    {ℱ : Set (α →ᵇ ℝ)} (h : IsPDonsker P X μ ℱ) :
    IsProbabilityMeasure μ := h.2.2.choose

/-- Existence of a limiting Gaussian bridge law `G` on `C(EmpQuot ℱ, ℝ)` from `IsPDonsker`. -/
theorem IsPDonsker.exists_limitLaw {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α]
    [MeasurableSpace Ω] {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω}
    {ℱ : Set (α →ᵇ ℝ)} (h : IsPDonsker P X μ ℱ) :
    let _ := h.isProbabilityMeasure
    ∃ G : ProbabilityMeasure C(EmpQuot ℱ, ℝ),
      TendstoInDistribution (empProcContinuous · P X ℱ) atTop id (fun _ ↦ μ)
        (G : Measure C(EmpQuot ℱ, ℝ)) ∧
      ∀ J : Finset ℱ,
        let _ := Classical.decEq ℱ
        HasLaw
          (fun γ : C(EmpQuot ℱ, ℝ) ↦
            WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
          (multivariateGaussian 0
            (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
          (G : Measure C(EmpQuot ℱ, ℝ)) := h.2.2.choose_spec

/-- Uniqueness of the limiting Gaussian bridge probability measure `G` on `C(EmpQuot ℱ, ℝ)`
witnessing `IsPDonsker P X μ ℱ`. -/
theorem existsUnique_limitLaw_of_isPDonsker {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α]
    [MeasurableSpace Ω] {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω}
    {ℱ : Set (α →ᵇ ℝ)} (h : IsPDonsker P X μ ℱ) :
    let _ := h.isProbabilityMeasure
    ∃! G : ProbabilityMeasure C(EmpQuot ℱ, ℝ),
      TendstoInDistribution (empProcContinuous · P X ℱ) atTop id (fun _ ↦ μ)
        (G : Measure C(EmpQuot ℱ, ℝ)) ∧
      ∀ J : Finset ℱ,
        let _ := Classical.decEq ℱ
        HasLaw
          (fun γ : C(EmpQuot ℱ, ℝ) ↦
            WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
          (multivariateGaussian 0
            (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
          (G : Measure C(EmpQuot ℱ, ℝ)) := by
  let _ := h.isProbabilityMeasure
  let _ := compactSpace_empQuot h.totallyBounded
  obtain ⟨G, hG_conv, hG_fdd⟩ := h.exists_limitLaw
  refine ⟨G, ⟨hG_conv, hG_fdd⟩, fun G' ⟨hG'_conv, _⟩ ↦ ?_⟩
  have hid' : (⟨(G' : Measure C(EmpQuot ℱ, ℝ)).map id,
      (Measure.isProbabilityMeasure_map_iff measurable_id.aemeasurable).mpr inferInstance⟩ :
      ProbabilityMeasure C(EmpQuot ℱ, ℝ)) = G' := by
    ext1
    simp
  have hid : (⟨(G : Measure C(EmpQuot ℱ, ℝ)).map id,
      (Measure.isProbabilityMeasure_map_iff measurable_id.aemeasurable).mpr inferInstance⟩ :
      ProbabilityMeasure C(EmpQuot ℱ, ℝ)) = G := by
    ext1
    simp
  have h1 := hG'_conv.tendsto
  have h2 := hG_conv.tendsto
  rw [hid'] at h1
  rw [hid] at h2
  exact tendsto_nhds_unique h1 h2

end PDonskerDefinition

/-! ### 2. Supremum Norm Convergence and $O_{\mathbb{P}}(n^{-1/2})$ Rate -/

section SupremumNormAndRate

variable {α Ω : Type*} [MeasurableSpace α] [TopologicalSpace α] [MeasurableSpace Ω]

/-- Whenever `IsPDonsker P X μ ℱ` holds, the supremum norm `‖empProcContinuous n P X ℱ ω‖`
converges in distribution to `γ ↦ ‖γ‖` under the limiting Gaussian bridge law `G`. -/
theorem tendstoInDistribution_norm_empProcContinuous_of_isPDonsker
    {P : Measure α} {X : ℕ → Ω → α} {μ : Measure Ω} {ℱ : Set (α →ᵇ ℝ)}
    (hDonsker : IsPDonsker P X μ ℱ) :
    let _ := hDonsker.isProbabilityMeasure
    let _ := compactSpace_empQuot hDonsker.totallyBounded
    ∃ G : ProbabilityMeasure C(EmpQuot ℱ, ℝ),
      TendstoInDistribution (fun n ω ↦ ‖empProcContinuous n P X ℱ ω‖) atTop
        (fun γ : C(EmpQuot ℱ, ℝ) ↦ ‖γ‖) (fun _ ↦ μ) (G : Measure C(EmpQuot ℱ, ℝ)) := by
  let _ := hDonsker.isProbabilityMeasure
  let _ := compactSpace_empQuot hDonsker.totallyBounded
  obtain ⟨G, hG_conv, _⟩ := hDonsker.exists_limitLaw
  exact ⟨G, hG_conv.continuous_comp continuous_norm⟩

/-- Whenever `IsPDonsker P X μ ℱ` holds under a probability measure `P`, the empirical process
supremum `sSup ((fun g ↦ |empProcFun n P X ω g|) '' ℱ)` converges in distribution to `γ ↦ ‖γ‖`
under the limiting Gaussian bridge law `G`. -/
theorem tendstoInDistribution_sSup_abs_empProcFun_of_isPDonsker
    {P : Measure α} [IsProbabilityMeasure P] {X : ℕ → Ω → α} {μ : Measure Ω}
    {ℱ : Set (α →ᵇ ℝ)} (hDonsker : IsPDonsker P X μ ℱ) :
    let _ := hDonsker.isProbabilityMeasure
    let _ := compactSpace_empQuot hDonsker.totallyBounded
    ∃ G : ProbabilityMeasure C(EmpQuot ℱ, ℝ),
      TendstoInDistribution (fun n ω ↦ sSup ((fun g : α →ᵇ ℝ ↦ |empProcFun n P X ω g|) '' ℱ))
        atTop (fun γ : C(EmpQuot ℱ, ℝ) ↦ ‖γ‖) (fun _ ↦ μ) (G : Measure C(EmpQuot ℱ, ℝ)) := by
  let _ := hDonsker.isProbabilityMeasure
  let _ := compactSpace_empQuot hDonsker.totallyBounded
  obtain ⟨G, hG_conv⟩ := tendstoInDistribution_norm_empProcContinuous_of_isPDonsker hDonsker
  have heq : (fun n ω ↦ sSup ((fun g : α →ᵇ ℝ ↦ |empProcFun n P X ω g|) '' ℱ)) =
      fun n ω ↦ ‖empProcContinuous n P X ℱ ω‖ := by
    ext n ω
    exact (norm_empProcContinuous_eq_sSup_of_compactSpace hDonsker.measurable_mem n ω).symm
  dsimp only
  rw [heq]
  exact ⟨G, hG_conv⟩

private lemma real_sSup_mul_of_nonneg {c : ℝ} (hc : 0 ≤ c) (s : Set ℝ) :
    sSup ((fun x : ℝ ↦ c * x) '' s) = c * sSup s := by
  rcases eq_or_lt_of_le hc with rfl | hc_pos
  · rcases s.eq_empty_or_nonempty with rfl | ⟨x₀, hx₀⟩
    · simp
    · have himg : (fun x : ℝ ↦ (0 : ℝ) * x) '' s = {0} := by
        ext y
        simp only [Set.mem_image, Set.mem_singleton_iff, zero_mul]
        exact ⟨by rintro ⟨_, _, rfl⟩; rfl, by rintro rfl; exact ⟨x₀, hx₀, rfl⟩⟩
      rw [himg, csSup_singleton, zero_mul]
  · rcases s.eq_empty_or_nonempty with rfl | ⟨x₀, hx₀⟩
    · simp
    · by_cases hbdd : BddAbove s
      · obtain ⟨B, hB⟩ := hbdd
        have hbdd' : BddAbove ((fun x : ℝ ↦ c * x) '' s) :=
          ⟨c * B, by rintro _ ⟨x, hx, rfl⟩; exact mul_le_mul_of_nonneg_left (hB hx) hc⟩
        refine le_antisymm
          (csSup_le ⟨_, ⟨x₀, hx₀, rfl⟩⟩ (by
            rintro _ ⟨x, hx, rfl⟩
            exact mul_le_mul_of_nonneg_left (le_csSup ⟨B, hB⟩ hx) hc))
          ((le_div_iff₀' hc_pos).mp (csSup_le ⟨x₀, hx₀⟩ fun x hx ↦
            (le_div_iff₀' hc_pos).mpr (le_csSup hbdd' ⟨x, hx, rfl⟩)))
      · have hbdd' : ¬ BddAbove ((fun x : ℝ ↦ c * x) '' s) := by
          rintro ⟨B', hB'⟩
          refine hbdd ⟨B' / c, fun x hx ↦ (le_div_iff₀' hc_pos).mpr (hB' ⟨x, hx, rfl⟩)⟩
        rw [Real.sSup_of_not_bddAbove hbdd, Real.sSup_of_not_bddAbove hbdd', mul_zero]

omit [MeasurableSpace Ω] in
private lemma sSup_abs_empProcFun_succ_eq {P : Measure α} (X : ℕ → Ω → α)
    (ℱ : Set (α →ᵇ ℝ)) (n : ℕ) (ω : Ω) :
    sSup ((fun g : α →ᵇ ℝ ↦ |empProcFun (n + 1) P X ω g|) '' ℱ) =
      √((n + 1 : ℕ) : ℝ) *
        sSup ((fun g : α →ᵇ ℝ ↦
          |((n + 1 : ℕ) : ℝ)⁻¹ * ∑ i ∈ Finset.range (n + 1), g (X i ω) - ∫ x, g x ∂P|) '' ℱ) := by
  have hsqrt : 0 ≤ √((n + 1 : ℕ) : ℝ) := Real.sqrt_nonneg _
  have himg : (fun g : α →ᵇ ℝ ↦ |empProcFun (n + 1) P X ω g|) '' ℱ =
      (fun r : ℝ ↦ √((n + 1 : ℕ) : ℝ) * r) ''
        ((fun g : α →ᵇ ℝ ↦
          |((n + 1 : ℕ) : ℝ)⁻¹ * ∑ i ∈ Finset.range (n + 1), g (X i ω) - ∫ x, g x ∂P|) '' ℱ) := by
    ext y
    simp only [Set.mem_image]
    constructor
    · rintro ⟨g, hg, rfl⟩
      refine ⟨_, ⟨g, hg, rfl⟩, ?_⟩
      rw [empProcFun_def, abs_mul, abs_of_nonneg hsqrt]
    · rintro ⟨_, ⟨g, hg, rfl⟩, rfl⟩
      refine ⟨g, hg, ?_⟩
      rw [empProcFun_def, abs_mul, abs_of_nonneg hsqrt]
  rw [himg, real_sSup_mul_of_nonneg hsqrt]

private lemma sSup_nonneg_of_nonneg_image {β : Type*} (f : β → ℝ) (hf : ∀ x, 0 ≤ f x)
    (s : Set β) : 0 ≤ sSup (f '' s) := by
  rcases s.eq_empty_or_nonempty with rfl | ⟨x₀, hx₀⟩
  · simp
  · by_cases hbdd : BddAbove (f '' s)
    · exact (hf x₀).trans (le_csSup hbdd ⟨x₀, hx₀, rfl⟩)
    · simp [Real.sSup_of_not_bddAbove hbdd]

/-- **Uniform $O_{\mathbb{P}}(n^{-1/2})$ empirical discrepancy rate**: whenever
`IsPDonsker P X μ ℱ`, the empirical supremum discrepancy over `ℱ` at sample size `n + 1` is
$O_{\mathbb{P}}((n + 1)^{-1/2})$ under `μ`. -/
theorem isBigOInProbability_empiricalSupDiscrepancy_of_isPDonsker
    {P : Measure α} [IsProbabilityMeasure P] {X : ℕ → Ω → α} {μ : Measure Ω}
    [IsProbabilityMeasure μ] {ℱ : Set (α →ᵇ ℝ)} (hDonsker : IsPDonsker P X μ ℱ) :
    IsBigOInProbability (fun _ : ℕ ↦ μ)
      (fun n ω ↦ sSup ((fun g : α →ᵇ ℝ ↦
        |((n + 1 : ℕ) : ℝ)⁻¹ * ∑ i ∈ Finset.range (n + 1), g (X i ω) - ∫ x, g x ∂P|) '' ℱ))
      (fun n : ℕ ↦ ((n + 1 : ℕ) : ℝ) ^ (-(1 / 2 : ℝ))) := by
  let _ := compactSpace_empQuot hDonsker.totallyBounded
  obtain ⟨G, hconv⟩ := tendstoInDistribution_norm_empProcContinuous_of_isPDonsker hDonsker
  let Z : ℕ → Ω → ℝ := fun n ω ↦ ‖empProcContinuous (n + 1) P X ℱ ω‖
  have hconv_succ : TendstoInDistribution Z atTop (fun γ : C(EmpQuot ℱ, ℝ) ↦ ‖γ‖)
      (fun _ ↦ μ) (G : Measure C(EmpQuot ℱ, ℝ)) :=
    ⟨fun n ↦ hconv.forall_aemeasurable (n + 1), hconv.aemeasurable_limit,
      hconv.tendsto.comp (tendsto_add_atTop_nat 1)⟩
  obtain ⟨B₀, hB₀⟩ := hDonsker.totallyBounded.isBounded.exists_norm_le
  let B : ℝ := max B₀ 0
  have hB_nn : 0 ≤ B := le_max_right _ _
  have hB : ∀ g ∈ ℱ, ‖g‖ ≤ B := fun g hg ↦ (hB₀ g hg).trans (le_max_left _ _)
  rw [isBigOInProbability_def]
  intro ε hε
  let μG : ProbabilityMeasure ℝ :=
    ⟨(G : Measure C(EmpQuot ℱ, ℝ)).map (fun γ : C(EmpQuot ℱ, ℝ) ↦ ‖γ‖),
      (Measure.isProbabilityMeasure_map_iff continuous_norm.aemeasurable).mpr inferInstance⟩
  let Cset : ℕ → Set ℝ := fun k ↦ {t : ℝ | ((k : ℝ) + 1) ≤ t}
  have hC_closed (k : ℕ) : IsClosed (Cset k) := isClosed_le continuous_const continuous_id
  have hC_anti : Antitone Cset := fun a b hab t ht ↦ by
    change (a : ℝ) + 1 ≤ t
    have hbt : (b : ℝ) + 1 ≤ t := ht
    have hab' : (a : ℝ) ≤ (b : ℝ) := Nat.cast_le.mpr hab
    linarith
  have hC_inter : (⋂ k : ℕ, Cset k) = ∅ := by
    ext t
    simp only [Set.mem_iInter, Set.mem_empty_iff_false, iff_false, not_forall, Cset,
      Set.mem_ofPred_eq, not_le]
    obtain ⟨k, hk⟩ := exists_nat_gt t
    exact ⟨k, by linarith⟩
  have htend_C : Tendsto (fun k : ℕ ↦ (μG : Measure ℝ) (Cset k)) atTop (𝓝 0) := by
    simpa only [Function.comp_def, hC_inter, measure_empty] using
      tendsto_measure_iInter_atTop (fun k ↦ (hC_closed k).nullMeasurableSet) hC_anti
        ⟨0, measure_ne_top (μG : Measure ℝ) _⟩
  obtain ⟨k₀, hk₀⟩ :=
    (htend_C.eventually (gt_mem_nhds (ENNReal.ofReal_pos.mpr (half_pos hε)))).exists
  let M₀ : ℝ := (k₀ : ℝ) + 1
  have hlimsup :
      (atTop.limsup fun n ↦ ((⟨μ.map (Z n),
        (Measure.isProbabilityMeasure_map_iff
          (hconv_succ.forall_aemeasurable n)).mpr inferInstance⟩ :
        ProbabilityMeasure ℝ) : Measure ℝ) (Cset k₀)) ≤ (μG : Measure ℝ) (Cset k₀) :=
    ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hconv_succ.tendsto (hC_closed k₀)
  have hlt_lim : (atTop.limsup fun n ↦ (μ.map (Z n)) (Cset k₀)) < ENNReal.ofReal ε :=
    hlimsup.trans_lt (hk₀.trans ((ENNReal.ofReal_lt_ofReal_iff hε).mpr (half_lt_self hε)))
  obtain ⟨N, hN⟩ := eventually_atTop.mp (eventually_lt_of_limsup_lt hlt_lim)
  let M : ℝ := max M₀ (2 * √(N : ℝ) * B + 1)
  have hM_pos : 0 < M := by positivity
  refine ⟨M, hM_pos, fun n ↦ ?_⟩
  have hrate_eq : ((n + 1 : ℕ) : ℝ) ^ (-(1 / 2 : ℝ)) = (√((n + 1 : ℕ) : ℝ))⁻¹ := by
    rw [Real.sqrt_eq_rpow, ← Real.rpow_neg (Nat.cast_nonneg (n + 1))]
  have hset_eq : {ω : Ω | M * |((n + 1 : ℕ) : ℝ) ^ (-(1 / 2 : ℝ))| <
        |sSup ((fun g : α →ᵇ ℝ ↦
          |((n + 1 : ℕ) : ℝ)⁻¹ * ∑ i ∈ Finset.range (n + 1), g (X i ω) - ∫ x, g x ∂P|) '' ℱ)|} =
      {ω : Ω | M < Z n ω} := by
    ext ω
    have hsqrt_pos : (0 : ℝ) < √((n + 1 : ℕ) : ℝ) := by positivity
    have hD_ω_nn : 0 ≤ sSup ((fun g : α →ᵇ ℝ ↦
        |((n + 1 : ℕ) : ℝ)⁻¹ * ∑ i ∈ Finset.range (n + 1), g (X i ω) - ∫ x, g x ∂P|) '' ℱ) :=
      sSup_nonneg_of_nonneg_image _ (fun _ ↦ abs_nonneg _) ℱ
    simp only [Set.mem_ofPred_eq, Z, norm_empProcContinuous_eq_sSup_of_compactSpace
      hDonsker.measurable_mem (n + 1) ω, sSup_abs_empProcFun_succ_eq,
      abs_of_nonneg hD_ω_nn, hrate_eq, abs_of_pos (inv_pos.mpr hsqrt_pos)]
    rw [mul_inv_lt_iff₀ hsqrt_pos, mul_comm]
  rw [hset_eq]
  rcases le_or_gt N n with hn_ge | hn_lt
  · have hmap : (μ.map (Z n)) (Cset k₀) = μ {ω | M₀ ≤ Z n ω} :=
      Measure.map_apply_of_aemeasurable (hconv_succ.forall_aemeasurable n)
        (hC_closed k₀).measurableSet
    have hlt_n : μ {ω | M₀ ≤ Z n ω} < ENNReal.ofReal ε := hmap ▸ hN n hn_ge
    have hsub : {ω : Ω | M < Z n ω} ⊆ {ω : Ω | M₀ ≤ Z n ω} := fun ω hω ↦
      (le_max_left M₀ _).trans hω.le
    exact (measureReal_mono hsub).trans (ENNReal.toReal_lt_of_lt_ofReal hlt_n).le
  · have hemp : {ω : Ω | M < Z n ω} = ∅ := by
      refine Set.eq_empty_of_forall_notMem fun ω hω ↦ ?_
      have hZ_le : Z n ω ≤ 2 * √(N : ℝ) * B := by
        dsimp only [Z]
        rw [norm_empProcContinuous_eq_sSup_of_compactSpace hDonsker.measurable_mem (n + 1) ω]
        rcases ℱ.eq_empty_or_nonempty with rfl | ⟨g₀, hg₀⟩
        · simp only [Set.image_empty, Real.sSup_empty]
          positivity
        · refine csSup_le ⟨_, ⟨g₀, hg₀, rfl⟩⟩ ?_
          rintro _ ⟨g, hg, rfl⟩
          have hm0 : Measurable ((0 : α →ᵇ ℝ) : α → ℝ) := measurable_zero
          have hsub0 := abs_empProcFun_sub_le P X (n + 1) ω (hDonsker.measurable_mem g hg) hm0
          rw [empProcFun_zero_right, sub_zero, dist_zero_right] at hsub0
          have hsqrt_le : √((n + 1 : ℕ) : ℝ) ≤ √(N : ℝ) :=
            Real.sqrt_le_sqrt (by exact_mod_cast hn_lt)
          calc |empProcFun (n + 1) P X ω g|
            _ ≤ 2 * √((n + 1 : ℕ) : ℝ) * ‖g‖ := hsub0
            _ ≤ 2 * √(N : ℝ) * B := by
                gcongr
                exact hB g hg
      exact hω.not_ge (hZ_le.trans (by linarith [le_max_right M₀ (2 * √(N : ℝ) * B + 1)]))
    rw [hemp, measureReal_empty]
    exact hε.le

/-- Positive-integer (`ℕ+`) indexed version of
`isBigOInProbability_empiricalSupDiscrepancy_of_isPDonsker`. -/
theorem isBigOInProbability_pnat_empiricalSupDiscrepancy_of_isPDonsker
    {P : Measure α} [IsProbabilityMeasure P] {X : ℕ → Ω → α} {μ : Measure Ω}
    [IsProbabilityMeasure μ] {ℱ : Set (α →ᵇ ℝ)} (hDonsker : IsPDonsker P X μ ℱ) :
    IsBigOInProbability (fun _ : ℕ+ ↦ μ)
      (fun n ω ↦ sSup ((fun g : α →ᵇ ℝ ↦
        |(n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, g (X i ω) - ∫ x, g x ∂P|) '' ℱ))
      (fun n : ℕ+ ↦ (n : ℝ) ^ (-(1 / 2 : ℝ))) := by
  have hbig := isBigOInProbability_empiricalSupDiscrepancy_of_isPDonsker hDonsker
  rw [isBigOInProbability_def] at hbig ⊢
  intro ε hε
  obtain ⟨M, hM_pos, hM⟩ := hbig ε hε
  refine ⟨M, hM_pos, fun n ↦ ?_⟩
  have h1 : n.1 - 1 + 1 = n.1 := Nat.sub_add_cancel n.2
  have h := hM (n.1 - 1)
  simp only [h1] at h
  exact h

end SupremumNormAndRate

end ProbabilityTheory
