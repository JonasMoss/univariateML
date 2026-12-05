module

public import Mathlib.Probability.Distributions.Pareto
public import Mathlib.Probability.Moments.SubGaussian
public import TauCeti.Probability.Distributions.Rademacher.Basic
public import TauCeti.Probability.Process.EmpiricalMeasure

import TauCeti.Probability.Distributions.Pareto.Basic
import TauCeti.Probability.McDiarmid.Basic

/-!
# Empirical Expectations, Normalized Empirical Processes, and McDiarmid Concentration

Finite-sample empirical process theory on general measurable spaces: empirical expectations,
normalized empirical processes, one- and two-sided supremum discrepancies, exact second-order
moments under pairwise independence, and McDiarmid sub-Gaussian concentration.

## Main declarations

- `ProbabilityTheory.empiricalExpectation`, `ProbabilityTheory.empiricalProcessOfFintype`,
  `ProbabilityTheory.empiricalProcess`, `ProbabilityTheory.empiricalSupExcess`,
  `ProbabilityTheory.empiricalSupDiscrepancy`: sample average, normalized empirical process, and
  one- and two-sided supremum discrepancies over $\mathcal{F} \subseteq (\alpha \to \mathbb{R})$.
- `ProbabilityTheory.integral_empiricalExpectation`,
  `ProbabilityTheory.integral_empiricalProcessOfFintype`,
  `ProbabilityTheory.covariance_empiricalExpectation`,
  `ProbabilityTheory.variance_empiricalExpectation`,
  `ProbabilityTheory.covariance_empiricalProcessOfFintype`,
  `ProbabilityTheory.variance_empiricalProcessOfFintype`: unbiasedness, centering, and exact $L^2$
  covariance and variance under pairwise independence (plus `Measure.pi` specializations).
- `ProbabilityTheory.abs_empiricalSupDiscrepancy_sub_le_of_osc`,
  `ProbabilityTheory.abs_empiricalSupExcess_sub_le_of_osc`,
  `ProbabilityTheory.measurable_empiricalSupDiscrepancy`,
  `ProbabilityTheory.measurable_empiricalSupExcess`,
  `ProbabilityTheory.hasSubgaussianMGF_empiricalSupDiscrepancy_of_osc`,
  `ProbabilityTheory.hasSubgaussianMGF_empiricalSupExcess_of_osc`,
  `ProbabilityTheory.measureReal_abs_empiricalSupDiscrepancy_sub_ge_le_of_osc`,
  `ProbabilityTheory.measureReal_abs_empiricalSupDiscrepancy_sub_ge_le_of_bdd`: coordinate Lipschitz
  stability, countable-class Borel measurability, and McDiarmid sub-Gaussian concentration.
- `ProbabilityTheory.exists_rademacher_mcdiarmid_jump_witness`,
  `ProbabilityTheory.not_integrable_exp_paretoMeasure_witness`,
  `ProbabilityTheory.exists_empiricalProcess_rademacher_witness`: `[Nontrivial]` Rademacher
  sharpness, heavy-tailed Pareto exponential divergence, and separation witnesses on `ℝ`.
-/

@[expose] public section
noncomputable section

open MeasureTheory Set
open scoped ENNReal NNReal ProbabilityTheory

namespace ProbabilityTheory

/-! ### Empirical Expectation, Normalized Empirical Process, and Supremum Discrepancies -/

section EmpiricalExpectation
variable {α κ κ' : Type*} [Fintype κ] [Fintype κ']

/-- The empirical expectation $|\kappa|^{-1} \sum_{i \in \kappa} f(x_i)$ of $f : \alpha \to
\mathbb{R}$ over a finite sample $x : \kappa \to \alpha$ ($0$ when $\kappa$ is empty). -/
def empiricalExpectation (x : κ → α) (f : α → ℝ) : ℝ :=
  ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, f (x i)
/-- Definitional expansion of `empiricalExpectation`. -/
lemma empiricalExpectation_def (x : κ → α) (f : α → ℝ) :
    empiricalExpectation x f = ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, f (x i) := rfl
/-- The empirical expectation of the zero function vanishes. -/
@[simp, grind =] theorem empiricalExpectation_zero (x : κ → α) :
    empiricalExpectation x (0 : α → ℝ) = 0 := by simp [empiricalExpectation_def]
/-- On a nonempty finite index type, the empirical expectation of a constant function is that
constant. -/
@[simp] theorem empiricalExpectation_const [Nonempty κ] (x : κ → α) (c : ℝ) :
    empiricalExpectation x (fun _ ↦ c) = c := by
  rw [empiricalExpectation_def, Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  exact inv_mul_cancel_left₀ (Nat.cast_ne_zero.mpr Fintype.card_ne_zero) c
/-- On a nonempty finite index type, the empirical expectation over a constant sample `fun _ ↦ a`
evaluates `f` at `a`. -/
@[simp] theorem empiricalExpectation_const_sample [Nonempty κ] (a : α) (f : α → ℝ) :
    empiricalExpectation (fun _ : κ ↦ a) f = f a := by
  rw [empiricalExpectation_def, Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  exact inv_mul_cancel_left₀ (Nat.cast_ne_zero.mpr Fintype.card_ne_zero) (f a)
/-- On an empty index type, `empiricalExpectation` equals `0`. -/
@[simp, grind =] theorem empiricalExpectation_of_isEmpty [IsEmpty κ] (x : κ → α) (f : α → ℝ) :
    empiricalExpectation x f = 0 := by simp [empiricalExpectation_def]
/-- Reindexing a sample along an equivalence `e : κ' ≃ κ` preserves `empiricalExpectation`. -/
@[simp, grind =] theorem empiricalExpectation_comp_equiv (e : κ' ≃ κ) (x : κ → α) (f : α → ℝ) :
    empiricalExpectation (x ∘ e) f = empiricalExpectation x f := by
  rw [empiricalExpectation_def, empiricalExpectation_def, Fintype.card_congr e]
  exact congrArg _ (e.sum_comp fun i ↦ f (x i))
/-- Additivity of `empiricalExpectation` in the test function. -/
@[simp] theorem empiricalExpectation_add (x : κ → α) (f g : α → ℝ) :
    empiricalExpectation x (fun a ↦ f a + g a) =
      empiricalExpectation x f + empiricalExpectation x g := by
  rw [empiricalExpectation_def, empiricalExpectation_def, empiricalExpectation_def,
    Finset.sum_add_distrib, mul_add]
/-- Negation linearity of `empiricalExpectation` in the test function. -/
@[simp] theorem empiricalExpectation_neg (x : κ → α) (f : α → ℝ) :
    empiricalExpectation x (fun a ↦ -f a) = -empiricalExpectation x f := by
  rw [empiricalExpectation_def, empiricalExpectation_def, Finset.sum_neg_distrib, mul_neg]
/-- Subtractivity of `empiricalExpectation` in the test function. -/
@[simp] theorem empiricalExpectation_sub (x : κ → α) (f g : α → ℝ) :
    empiricalExpectation x (fun a ↦ f a - g a) =
      empiricalExpectation x f - empiricalExpectation x g := by
  rw [empiricalExpectation_def, empiricalExpectation_def, empiricalExpectation_def,
    Finset.sum_sub_distrib, mul_sub]
/-- Scalar homogeneity of `empiricalExpectation` in the test function. -/
@[simp] theorem empiricalExpectation_const_mul (x : κ → α) (c : ℝ) (f : α → ℝ) :
    empiricalExpectation x (fun a ↦ c * f a) = c * empiricalExpectation x f := by
  rw [empiricalExpectation_def, empiricalExpectation_def, ← Finset.mul_sum, mul_left_comm]
/-- Pointwise monotonicity of `empiricalExpectation` on the sampled values. -/
theorem empiricalExpectation_mono {x : κ → α} {f g : α → ℝ} (hfg : ∀ i, f (x i) ≤ g (x i)) :
    empiricalExpectation x f ≤ empiricalExpectation x g :=
  mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hfg i) (inv_nonneg.mpr (Nat.cast_nonneg _))
/-- Borel measurability of $x \mapsto \mathrm{empiricalExpectation}\,x\,f$ for measurable $f$. -/
theorem measurable_empiricalExpectation [MeasurableSpace α] {f : α → ℝ} (hf : Measurable f) :
    Measurable (fun x : κ → α ↦ empiricalExpectation x f) :=
  measurable_const.mul (Finset.measurable_sum Finset.univ fun i _ ↦ hf.comp (measurable_pi_apply i))
/-- Integrating a strongly measurable $f$ against `TauCeti.Probability.empiricalFiniteMeasure x`
equals `empiricalExpectation x f`. -/
theorem integral_empiricalFiniteMeasure_eq_empiricalExpectation [MeasurableSpace α]
    {x : κ → α} {f : α → ℝ} (hf : StronglyMeasurable f) :
    ∫ a, f a ∂(TauCeti.Probability.empiricalFiniteMeasure x : Measure α) =
      empiricalExpectation x f := by
  rw [TauCeti.Probability.integral_empiricalFiniteMeasure hf, smul_eq_mul, empiricalExpectation_def]
/-- Integrating a strongly measurable $f$ against `TauCeti.Probability.empiricalMeasureOfFintype x`
equals `empiricalExpectation x f`. -/
theorem integral_empiricalMeasureOfFintype_eq_empiricalExpectation [MeasurableSpace α] [Nonempty κ]
    {x : κ → α} {f : α → ℝ} (hf : StronglyMeasurable f) :
    ∫ a, f a ∂(TauCeti.Probability.empiricalMeasureOfFintype x : Measure α) =
      empiricalExpectation x f := by
  rw [TauCeti.Probability.integral_empiricalMeasureOfFintype hf, smul_eq_mul,
    empiricalExpectation_def]
/-- Integrating a strongly measurable $f$ against `TauCeti.Probability.empiricalMeasure x n` equals
the `Fin (n + 1)` empirical expectation. -/
theorem integral_empiricalMeasure_eq_empiricalExpectation [MeasurableSpace α]
    {x : ℕ → α} {n : ℕ} {f : α → ℝ} (hf : StronglyMeasurable f) :
    ∫ a, f a ∂(TauCeti.Probability.empiricalMeasure x n : Measure α) =
      empiricalExpectation (fun i : Fin (n + 1) ↦ x i) f := by
  rw [TauCeti.Probability.integral_empiricalMeasure hf, smul_eq_mul, empiricalExpectation_def,
    Fintype.card_fin, Fin.sum_univ_eq_sum_range (fun i ↦ f (x i))]
end EmpiricalExpectation

section EmpiricalProcess
variable {α κ κ' : Type*} [MeasurableSpace α] [Fintype κ] [Fintype κ']

/-- The normalized empirical process
$\mathbb{G}_x f := \sqrt{|\kappa|}\,(\hat{P}_x f - \int f\,\mathrm{d}P)$ of $x : \kappa \to \alpha$
relative to $P$. -/
def empiricalProcessOfFintype (P : Measure α) (x : κ → α) (f : α → ℝ) : ℝ :=
  √(Fintype.card κ : ℝ) * (empiricalExpectation x f - ∫ a, f a ∂P)
/-- Definitional expansion of `empiricalProcessOfFintype`. -/
lemma empiricalProcessOfFintype_def (P : Measure α) (x : κ → α) (f : α → ℝ) :
    empiricalProcessOfFintype P x f =
      √(Fintype.card κ : ℝ) * (empiricalExpectation x f - ∫ a, f a ∂P) := rfl

/-- The normalized empirical process $\mathbb{G}_n f$ of the initial $(n + 1)$-prefix of
$x : \mathbb{N} \to \alpha$ relative to $P$. -/
def empiricalProcess (P : Measure α) (x : ℕ → α) (n : ℕ) (f : α → ℝ) : ℝ :=
  empiricalProcessOfFintype P (fun i : Fin (n + 1) ↦ x i) f
/-- Definitional expansion of `empiricalProcess`. -/
lemma empiricalProcess_def (P : Measure α) (x : ℕ → α) (n : ℕ) (f : α → ℝ) :
    empiricalProcess P x n f = empiricalProcessOfFintype P (fun i : Fin (n + 1) ↦ x i) f := rfl
/-- Explicit sum formula for `empiricalProcess` over `Finset.range (n + 1)`. -/
@[simp, grind =] theorem empiricalProcess_apply (P : Measure α) (x : ℕ → α) (n : ℕ) (f : α → ℝ) :
    empiricalProcess P x n f = √((n + 1 : ℕ) : ℝ) *
      (((n + 1 : ℕ) : ℝ)⁻¹ * (∑ i ∈ Finset.range (n + 1), f (x i)) - ∫ a, f a ∂P) := by
  rw [empiricalProcess_def, empiricalProcessOfFintype_def, empiricalExpectation_def,
    Fintype.card_fin, Fin.sum_univ_eq_sum_range (fun i ↦ f (x i))]
/-- The normalized empirical process vanishes on the zero function. -/
@[simp, grind =] theorem empiricalProcessOfFintype_zero (P : Measure α) (x : κ → α) :
    empiricalProcessOfFintype P x (0 : α → ℝ) = 0 := by simp [empiricalProcessOfFintype_def]
/-- For a probability measure `P` and nonempty finite index type, `empiricalProcessOfFintype`
vanishes on constant functions. -/
@[simp] theorem empiricalProcessOfFintype_const [Nonempty κ] (P : Measure α)
    [IsProbabilityMeasure P] (x : κ → α) (c : ℝ) :
    empiricalProcessOfFintype P x (fun _ ↦ c) = 0 := by simp [empiricalProcessOfFintype_def]
/-- On an empty index type, `empiricalProcessOfFintype` equals `0`. -/
@[simp, grind =] theorem empiricalProcessOfFintype_of_isEmpty [IsEmpty κ] (P : Measure α)
    (x : κ → α) (f : α → ℝ) : empiricalProcessOfFintype P x f = 0 := by
  simp [empiricalProcessOfFintype_def]
/-- Reindexing a sample along an equivalence `e : κ' ≃ κ` preserves
`empiricalProcessOfFintype`. -/
@[simp, grind =] theorem empiricalProcessOfFintype_comp_equiv (P : Measure α) (e : κ' ≃ κ)
    (x : κ → α) (f : α → ℝ) :
    empiricalProcessOfFintype P (x ∘ e) f = empiricalProcessOfFintype P x f := by
  rw [empiricalProcessOfFintype_def, empiricalProcessOfFintype_def, Fintype.card_congr e,
    empiricalExpectation_comp_equiv]
/-- Additivity of `empiricalProcessOfFintype` on `P`-integrable functions. -/
@[simp] theorem empiricalProcessOfFintype_add {P : Measure α} (x : κ → α) {f g : α → ℝ}
    (hf : Integrable f P) (hg : Integrable g P) :
    empiricalProcessOfFintype P x (fun a ↦ f a + g a) =
      empiricalProcessOfFintype P x f + empiricalProcessOfFintype P x g := by
  rw [empiricalProcessOfFintype_def, empiricalProcessOfFintype_def, empiricalProcessOfFintype_def,
    empiricalExpectation_add, integral_add hf hg]; ring
/-- Negation linearity of `empiricalProcessOfFintype` in the test function. -/
@[simp] theorem empiricalProcessOfFintype_neg (P : Measure α) (x : κ → α) (f : α → ℝ) :
    empiricalProcessOfFintype P x (fun a ↦ -f a) = -empiricalProcessOfFintype P x f := by
  rw [empiricalProcessOfFintype_def, empiricalProcessOfFintype_def, empiricalExpectation_neg,
    integral_neg]; ring
/-- Scalar homogeneity of `empiricalProcessOfFintype` in the test function. -/
@[simp] theorem empiricalProcessOfFintype_const_mul (P : Measure α) (x : κ → α) (c : ℝ)
    (f : α → ℝ) :
    empiricalProcessOfFintype P x (fun a ↦ c * f a) = c * empiricalProcessOfFintype P x f := by
  rw [empiricalProcessOfFintype_def, empiricalProcessOfFintype_def, empiricalExpectation_const_mul,
    integral_const_mul]; ring
/-- Subtractivity of `empiricalProcessOfFintype` on `P`-integrable functions. -/
@[simp] theorem empiricalProcessOfFintype_sub {P : Measure α} (x : κ → α) {f g : α → ℝ}
    (hf : Integrable f P) (hg : Integrable g P) :
    empiricalProcessOfFintype P x (fun a ↦ f a - g a) =
      empiricalProcessOfFintype P x f - empiricalProcessOfFintype P x g := by
  rw [empiricalProcessOfFintype_def, empiricalProcessOfFintype_def, empiricalProcessOfFintype_def,
    empiricalExpectation_sub, integral_sub hf hg]; ring
/-- Borel measurability of $x \mapsto \mathrm{empiricalProcessOfFintype}\,P\,x\,f$ for measurable
$f$. -/
theorem measurable_empiricalProcessOfFintype (P : Measure α) {f : α → ℝ} (hf : Measurable f) :
    Measurable (fun x : κ → α ↦ empiricalProcessOfFintype P x f) :=
  measurable_const.mul ((measurable_empiricalExpectation hf).sub measurable_const)
end EmpiricalProcess

section EmpiricalSupDiscrepancy
variable {α κ κ' : Type*} [MeasurableSpace α] [Fintype κ] [Fintype κ']

/-- The one-sided empirical supremum excess
$\sup_{f \in \mathcal{F}} (\hat{P}_x f - \int f\,\mathrm{d}P)$ over $\mathcal{F}$. -/
def empiricalSupExcess (P : Measure α) (ℱ : Set (α → ℝ)) (x : κ → α) : ℝ :=
  sSup ((fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) '' ℱ)
/-- Definitional expansion of `empiricalSupExcess`. -/
lemma empiricalSupExcess_def (P : Measure α) (ℱ : Set (α → ℝ)) (x : κ → α) :
    empiricalSupExcess P ℱ x = sSup ((fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) '' ℱ) := rfl

/-- The two-sided empirical supremum discrepancy
$\|\hat{P}_x - P\|_{\mathcal{F}} := \sup_{f \in \mathcal{F}} |\hat{P}_x f - \int f\,\mathrm{d}P|$
over $\mathcal{F}$. -/
def empiricalSupDiscrepancy (P : Measure α) (ℱ : Set (α → ℝ)) (x : κ → α) : ℝ :=
  sSup ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' ℱ)
/-- Definitional expansion of `empiricalSupDiscrepancy`. -/
lemma empiricalSupDiscrepancy_def (P : Measure α) (ℱ : Set (α → ℝ)) (x : κ → α) :
    empiricalSupDiscrepancy P ℱ x =
      sSup ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' ℱ) := rfl
/-- The one-sided empirical supremum excess over the empty class is `0`. -/
@[simp, grind =] theorem empiricalSupExcess_empty (P : Measure α) (x : κ → α) :
    empiricalSupExcess P ∅ x = 0 := by simp [empiricalSupExcess_def]
/-- On a singleton class `{f}`, `empiricalSupExcess` equals the single centered empirical mean. -/
@[simp, grind =] theorem empiricalSupExcess_singleton (P : Measure α) (f : α → ℝ) (x : κ → α) :
    empiricalSupExcess P {f} x = empiricalExpectation x f - ∫ a, f a ∂P := by
  simp [empiricalSupExcess_def]
/-- The two-sided empirical supremum discrepancy over the empty class is `0`. -/
@[simp, grind =] theorem empiricalSupDiscrepancy_empty (P : Measure α) (x : κ → α) :
    empiricalSupDiscrepancy P ∅ x = 0 := by simp [empiricalSupDiscrepancy_def]
/-- On a singleton class `{f}`, `empiricalSupDiscrepancy` equals the absolute centered empirical
mean of `f`. -/
@[simp, grind =] theorem empiricalSupDiscrepancy_singleton (P : Measure α) (f : α → ℝ) (x : κ → α) :
    empiricalSupDiscrepancy P {f} x = |empiricalExpectation x f - ∫ a, f a ∂P| := by
  simp [empiricalSupDiscrepancy_def]
/-- `empiricalSupDiscrepancy P ℱ x` is unconditionally nonnegative. -/
theorem empiricalSupDiscrepancy_nonneg (P : Measure α) (ℱ : Set (α → ℝ)) (x : κ → α) :
    0 ≤ empiricalSupDiscrepancy P ℱ x := Real.sSup_nonneg fun _ ⟨_, _, h⟩ ↦ h ▸ abs_nonneg _
/-- Under `BddAbove`, every $f \in \mathcal{F}$ is bounded above by `empiricalSupExcess P ℱ x`. -/
theorem le_empiricalSupExcess {P : Measure α} {ℱ : Set (α → ℝ)} {x : κ → α}
    (hbdd : BddAbove ((fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) '' ℱ)) {f : α → ℝ}
    (hf : f ∈ ℱ) : empiricalExpectation x f - ∫ a, f a ∂P ≤ empiricalSupExcess P ℱ x :=
  le_csSup hbdd ⟨f, hf, rfl⟩
/-- Under `BddAbove`, every $f \in \mathcal{F}$ is bounded above in magnitude by
`empiricalSupDiscrepancy P ℱ x`. -/
theorem abs_sub_le_empiricalSupDiscrepancy {P : Measure α} {ℱ : Set (α → ℝ)} {x : κ → α}
    (hbdd : BddAbove ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' ℱ)) {f : α → ℝ}
    (hf : f ∈ ℱ) : |empiricalExpectation x f - ∫ a, f a ∂P| ≤ empiricalSupDiscrepancy P ℱ x :=
  le_csSup hbdd ⟨f, hf, rfl⟩
/-- Least-upper-bound characterization of `empiricalSupDiscrepancy` against $B \ge 0$ under
`BddAbove` (valid for empty and nonempty $\mathcal{F}$). -/
theorem empiricalSupDiscrepancy_le_iff {P : Measure α} {ℱ : Set (α → ℝ)} {x : κ → α} {B : ℝ}
    (hB : 0 ≤ B) (hbdd : BddAbove ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' ℱ)) :
    empiricalSupDiscrepancy P ℱ x ≤ B ↔
      ∀ f ∈ ℱ, |empiricalExpectation x f - ∫ a, f a ∂P| ≤ B := by
  refine ⟨fun h _ hg ↦ (abs_sub_le_empiricalSupDiscrepancy hbdd hg).trans h, fun h ↦ ?_⟩
  rcases ℱ.eq_empty_or_nonempty with rfl | hne
  · simpa using hB
  · exact csSup_le (hne.image _) fun _ ⟨g, hg, hEq⟩ ↦ hEq ▸ h g hg
/-- Least-upper-bound characterization of `empiricalSupExcess` for nonempty $\mathcal{F}$ under
`BddAbove`. -/
theorem empiricalSupExcess_le_iff {P : Measure α} {ℱ : Set (α → ℝ)} {x : κ → α} {B : ℝ}
    (hne : ℱ.Nonempty) (hbdd : BddAbove ((fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) '' ℱ)) :
    empiricalSupExcess P ℱ x ≤ B ↔ ∀ f ∈ ℱ, empiricalExpectation x f - ∫ a, f a ∂P ≤ B :=
  ⟨fun h _ hg ↦ (le_empiricalSupExcess hbdd hg).trans h,
   fun h ↦ csSup_le (hne.image _) fun _ ⟨g, hg, hEq⟩ ↦ hEq ▸ h g hg⟩
/-- Monotonicity of `empiricalSupDiscrepancy` under $\mathcal{F} \subseteq \mathcal{G}$ when the
larger class has bounded absolute empirical deviations. -/
theorem empiricalSupDiscrepancy_mono {P : Measure α} {ℱ 𝒢 : Set (α → ℝ)} {x : κ → α} (hsub : ℱ ⊆ 𝒢)
    (hbdd : BddAbove ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' 𝒢)) :
    empiricalSupDiscrepancy P ℱ x ≤ empiricalSupDiscrepancy P 𝒢 x := by
  rcases ℱ.eq_empty_or_nonempty with rfl | hne
  · simp [empiricalSupDiscrepancy_nonneg]
  · exact csSup_le_csSup hbdd (hne.image _) (Set.image_mono hsub)
/-- Monotonicity of `empiricalSupExcess` under $\mathcal{F} \subseteq \mathcal{G}$ for nonempty
$\mathcal{F}$ when the larger class has bounded centered empirical evaluations. -/
theorem empiricalSupExcess_mono {P : Measure α} {ℱ 𝒢 : Set (α → ℝ)} {x : κ → α} (hne : ℱ.Nonempty)
    (hsub : ℱ ⊆ 𝒢) (hbdd : BddAbove ((fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) '' 𝒢)) :
    empiricalSupExcess P ℱ x ≤ empiricalSupExcess P 𝒢 x :=
  csSup_le_csSup hbdd (hne.image _) (Set.image_mono hsub)
/-- For nonempty $\mathcal{F}$ with bounded absolute empirical deviations, `empiricalSupExcess` is
bounded above by `empiricalSupDiscrepancy`. -/
theorem empiricalSupExcess_le_empiricalSupDiscrepancy {P : Measure α} {ℱ : Set (α → ℝ)} {x : κ → α}
    (hne : ℱ.Nonempty) (hbdd : BddAbove ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' ℱ)) :
    empiricalSupExcess P ℱ x ≤ empiricalSupDiscrepancy P ℱ x :=
  csSup_le (hne.image _) fun _ ⟨_, hf, hEq⟩ ↦
    hEq ▸ (le_abs_self _).trans (abs_sub_le_empiricalSupDiscrepancy hbdd hf)
/-- Reindexing a sample along an equivalence `e : κ' ≃ κ` preserves `empiricalSupDiscrepancy`. -/
@[simp, grind =] theorem empiricalSupDiscrepancy_comp_equiv (P : Measure α) (ℱ : Set (α → ℝ))
    (e : κ' ≃ κ) (x : κ → α) :
    empiricalSupDiscrepancy P ℱ (x ∘ e) = empiricalSupDiscrepancy P ℱ x := by
  simp_rw [empiricalSupDiscrepancy_def, empiricalExpectation_comp_equiv]
/-- Reindexing a sample along an equivalence `e : κ' ≃ κ` preserves `empiricalSupExcess`. -/
@[simp, grind =] theorem empiricalSupExcess_comp_equiv (P : Measure α) (ℱ : Set (α → ℝ))
    (e : κ' ≃ κ) (x : κ → α) : empiricalSupExcess P ℱ (x ∘ e) = empiricalSupExcess P ℱ x := by
  simp_rw [empiricalSupExcess_def, empiricalExpectation_comp_equiv]
/-- Over a nonempty `Finset` of functions, `empiricalSupDiscrepancy` agrees with `Finset.sup'`. -/
theorem empiricalSupDiscrepancy_coe_finset_eq_sup' (P : Measure α) {s : Finset (α → ℝ)}
    (hs : s.Nonempty) (x : κ → α) : empiricalSupDiscrepancy P (s : Set (α → ℝ)) x =
      s.sup' hs (fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) :=
  (Finset.sup'_eq_csSup_image s hs _).symm
/-- Over a nonempty `Finset` of functions, `empiricalSupExcess` agrees with `Finset.sup'`. -/
theorem empiricalSupExcess_coe_finset_eq_sup' (P : Measure α) {s : Finset (α → ℝ)}
    (hs : s.Nonempty) (x : κ → α) : empiricalSupExcess P (s : Set (α → ℝ)) x =
      s.sup' hs (fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) :=
  (Finset.sup'_eq_csSup_image s hs _).symm
end EmpiricalSupDiscrepancy

/-! ### Exact Finite-Sample Moments, Covariance, and Variance -/

section EmpiricalMoments
private lemma covariance_congr_ae {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    {X₁ X₂ Y₁ Y₂ : Ω → ℝ} (hX : X₁ =ᵐ[μ] X₂) (hY : Y₁ =ᵐ[μ] Y₂) :
    cov[X₁, Y₁; μ] = cov[X₂, Y₂; μ] := by
  rw [covariance, covariance, integral_congr_ae hX, integral_congr_ae hY]
  exact integral_congr_ae (hX.mp (hY.mono fun _ hωY hωX ↦ by dsimp only; rw [hωX, hωY]))
private lemma memLp_comp_coord {Ω α κ : Type*} [MeasurableSpace Ω] [MeasurableSpace α]
    {μ : Measure Ω} {P : Measure α} {X : κ → Ω → α} (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) {p : ℝ≥0∞} {f : α → ℝ} (hf : MemLp f p P) (i : κ) :
    MemLp (fun ω ↦ f (X i ω)) p μ :=
  MemLp.comp_of_map ((hmap i).symm ▸ hf) (hX i).aemeasurable
private lemma covariance_comp_coord_eq_zero_of_indep {Ω α : Type*} [MeasurableSpace Ω]
    [MeasurableSpace α] {μ : Measure Ω} {P : Measure α} {Y₁ Y₂ : Ω → α} (hY₁ : Measurable Y₁)
    (hY₂ : Measurable Y₂) (hmap₁ : μ.map Y₁ = P) (hmap₂ : μ.map Y₂ = P) (hind : Y₁ ⟂ᵢ[μ] Y₂)
    {f g : α → ℝ} (hf : MemLp f 2 P) (hg : MemLp g 2 P) :
    cov[fun ω ↦ f (Y₁ ω), fun ω ↦ g (Y₂ ω); μ] = 0 := by
  have hfY : (fun ω ↦ f (Y₁ ω)) =ᵐ[μ] fun ω ↦ hf.aestronglyMeasurable.mk f (Y₁ ω) :=
    ae_eq_comp hY₁.aemeasurable (hmap₁.symm ▸ hf.aestronglyMeasurable.ae_eq_mk)
  have hgY : (fun ω ↦ g (Y₂ ω)) =ᵐ[μ] fun ω ↦ hg.aestronglyMeasurable.mk g (Y₂ ω) :=
    ae_eq_comp hY₂.aemeasurable (hmap₂.symm ▸ hg.aestronglyMeasurable.ae_eq_mk)
  rw [covariance_congr_ae hfY hgY]
  exact (hind.comp hf.aestronglyMeasurable.measurable_mk
    hg.aestronglyMeasurable.measurable_mk).covariance_eq_zero
    ((MemLp.comp_of_map (hmap₁.symm ▸ hf) hY₁.aemeasurable).ae_eq hfY)
    ((MemLp.comp_of_map (hmap₂.symm ▸ hg) hY₂.aemeasurable).ae_eq hgY)

variable {Ω α κ : Type*} [MeasurableSpace Ω] [MeasurableSpace α]
  {μ : Measure Ω} {P : Measure α} [Fintype κ] {X : κ → Ω → α}
/-- If each $X_i$ is measurable with law $P$ and $f \in L^p(P)$, then $\hat{P}_X f \in L^p(\mu)$. -/
theorem memLp_empiricalExpectation (hX : ∀ i, Measurable (X i)) (hmap : ∀ i, μ.map (X i) = P)
    {p : ℝ≥0∞} {f : α → ℝ} (hf : MemLp f p P) :
    MemLp (fun ω ↦ empiricalExpectation (fun i ↦ X i ω) f) p μ :=
  (memLp_finsetSum Finset.univ fun i _ ↦ memLp_comp_coord hX hmap hf i).const_mul _
/-- If each $X_i$ is measurable with law $P$ and $f \in L^1(P)$, then $\hat{P}_X f \in L^1(\mu)$. -/
theorem integrable_empiricalExpectation (hX : ∀ i, Measurable (X i)) (hmap : ∀ i, μ.map (X i) = P)
    {f : α → ℝ} (hf : Integrable f P) :
    Integrable (fun ω ↦ empiricalExpectation (fun i ↦ X i ω) f) μ :=
  memLp_one_iff_integrable.mp (memLp_empiricalExpectation hX hmap (memLp_one_iff_integrable.mpr hf))
/-- Under finite $\mu$, if each $X_i$ has law $P$ and $f \in L^p(P)$, then
$\mathbb{G}_X f \in L^p(\mu)$. -/
theorem memLp_empiricalProcessOfFintype [IsFiniteMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) {p : ℝ≥0∞} {f : α → ℝ} (hf : MemLp f p P) :
    MemLp (fun ω ↦ empiricalProcessOfFintype P (fun i ↦ X i ω) f) p μ :=
  ((memLp_empiricalExpectation hX hmap hf).sub (memLp_const _)).const_mul _
/-- Under finite $\mu$, if each $X_i$ has law $P$ and $f \in L^1(P)$, then
$\mathbb{G}_X f \in L^1(\mu)$. -/
theorem integrable_empiricalProcessOfFintype [IsFiniteMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) {f : α → ℝ} (hf : Integrable f P) :
    Integrable (fun ω ↦ empiricalProcessOfFintype P (fun i ↦ X i ω) f) μ :=
  memLp_one_iff_integrable.mp
    (memLp_empiricalProcessOfFintype hX hmap (memLp_one_iff_integrable.mpr hf))

variable [Nonempty κ]
/-- Unbiasedness of `empiricalExpectation`: $\mathbb{E}_\mu[\hat{P}_X f] = \int f\,\mathrm{d}P$. -/
theorem integral_empiricalExpectation (hX : ∀ i, Measurable (X i)) (hmap : ∀ i, μ.map (X i) = P)
    {f : α → ℝ} (hf : Integrable f P) :
    ∫ ω, empiricalExpectation (fun i ↦ X i ω) f ∂μ = ∫ a, f a ∂P := by
  simp_rw [empiricalExpectation_def]
  rw [integral_const_mul, integral_finsetSum Finset.univ fun i _ ↦
    memLp_one_iff_integrable.mp (memLp_comp_coord hX hmap (memLp_one_iff_integrable.mpr hf) i)]
  have hcoord : ∀ i : κ, ∫ ω, f (X i ω) ∂μ = ∫ a, f a ∂P := fun i ↦ by
    rw [← integral_map (hX i).aemeasurable ((hmap i).symm ▸ hf.aestronglyMeasurable), hmap i]
  simp_rw [hcoord, Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  exact inv_mul_cancel_left₀ (Nat.cast_ne_zero.mpr Fintype.card_ne_zero) _
/-- Centering of `empiricalProcessOfFintype`: $\mathbb{E}_\mu[\mathbb{G}_X f] = 0$. -/
theorem integral_empiricalProcessOfFintype [IsProbabilityMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) {f : α → ℝ} (hf : Integrable f P) :
    ∫ ω, empiricalProcessOfFintype P (fun i ↦ X i ω) f ∂μ = 0 := by
  simp_rw [empiricalProcessOfFintype_def]
  rw [integral_const_mul, integral_sub (integrable_empiricalExpectation hX hmap hf)
    (integrable_const _), integral_empiricalExpectation hX hmap hf, integral_const,
    probReal_univ, one_smul, sub_self, mul_zero]
/-- Exact covariance of `empiricalExpectation` under pairwise independence:
$\mathrm{Cov}_\mu(\hat{P}_X f, \hat{P}_X g) = \mathrm{Cov}_P(f, g) / |\kappa|$. -/
theorem covariance_empiricalExpectation [IsProbabilityMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) (hindep : Pairwise fun i j ↦ X i ⟂ᵢ[μ] X j) {f g : α → ℝ}
    (hf : MemLp f 2 P) (hg : MemLp g 2 P) :
    cov[fun ω ↦ empiricalExpectation (fun i ↦ X i ω) f,
        fun ω ↦ empiricalExpectation (fun i ↦ X i ω) g; μ] =
      cov[f, g; P] / (Fintype.card κ : ℝ) := by
  classical
  simp_rw [empiricalExpectation_def]
  rw [covariance_const_mul_left, covariance_const_mul_right,
    covariance_fun_sum_fun_sum (fun i ↦ memLp_comp_coord hX hmap hf i)
      (fun j ↦ memLp_comp_coord hX hmap hg j)]
  have hdiag : ∀ i : κ,
      (∑ j : κ, cov[fun ω ↦ f (X i ω), fun ω ↦ g (X j ω); μ]) = cov[f, g; P] := fun i ↦ by
    rw [Finset.sum_eq_single i]
    · rw [← covariance_map_fun ((hmap i).symm ▸ hf.aestronglyMeasurable)
        ((hmap i).symm ▸ hg.aestronglyMeasurable) (hX i).aemeasurable, hmap i]
    · exact fun j _ hji ↦ covariance_comp_coord_eq_zero_of_indep (hX i) (hX j) (hmap i) (hmap j)
        (hindep hji.symm) hf hg
    · simp
  simp_rw [hdiag, Finset.sum_const, Finset.card_univ, nsmul_eq_mul]
  have hcard_ne : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  field_simp
/-- Exact variance of `empiricalExpectation` under pairwise independence:
$\mathrm{Var}_\mu(\hat{P}_X f) = \mathrm{Var}_P(f) / |\kappa|$. -/
theorem variance_empiricalExpectation [IsProbabilityMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) (hindep : Pairwise fun i j ↦ X i ⟂ᵢ[μ] X j) {f : α → ℝ}
    (hf : MemLp f 2 P) : Var[fun ω ↦ empiricalExpectation (fun i ↦ X i ω) f; μ] =
      Var[f; P] / (Fintype.card κ : ℝ) := by
  rw [← covariance_self (memLp_empiricalExpectation hX hmap hf).aemeasurable,
    covariance_empiricalExpectation hX hmap hindep hf hf, covariance_self hf.aemeasurable]
/-- Exact mean squared error of `empiricalExpectation` under pairwise independence. -/
theorem integral_sq_empiricalExpectation_sub [IsProbabilityMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) (hindep : Pairwise fun i j ↦ X i ⟂ᵢ[μ] X j) {f : α → ℝ}
    (hf : MemLp f 2 P) : ∫ ω, (empiricalExpectation (fun i ↦ X i ω) f - ∫ a, f a ∂P) ^ 2 ∂μ =
      Var[f; P] / (Fintype.card κ : ℝ) := by
  let i₀ := Classical.arbitrary κ
  have : IsProbabilityMeasure P := ⟨by
    rw [← hmap i₀, Measure.map_apply (hX i₀) MeasurableSet.univ, Set.preimage_univ, measure_univ]⟩
  rw [← integral_empiricalExpectation hX hmap (hf.integrable one_le_two),
    ← variance_eq_integral (memLp_empiricalExpectation hX hmap hf).aemeasurable,
    variance_empiricalExpectation hX hmap hindep hf]
/-- Exact covariance kernel of `empiricalProcessOfFintype` under pairwise independence:
$\mathrm{Cov}_\mu(\mathbb{G}_X f, \mathbb{G}_X g) = \mathrm{Cov}_P(f, g)$. -/
theorem covariance_empiricalProcessOfFintype [IsProbabilityMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) (hindep : Pairwise fun i j ↦ X i ⟂ᵢ[μ] X j) {f g : α → ℝ}
    (hf : MemLp f 2 P) (hg : MemLp g 2 P) :
    cov[fun ω ↦ empiricalProcessOfFintype P (fun i ↦ X i ω) f,
        fun ω ↦ empiricalProcessOfFintype P (fun i ↦ X i ω) g; μ] = cov[f, g; P] := by
  let i₀ := Classical.arbitrary κ
  have : IsProbabilityMeasure P := ⟨by
    rw [← hmap i₀, Measure.map_apply (hX i₀) MeasurableSet.univ, Set.preimage_univ, measure_univ]⟩
  simp_rw [empiricalProcessOfFintype_def]
  rw [covariance_const_mul_left, covariance_const_mul_right,
    covariance_sub_const_left (integrable_empiricalExpectation hX hmap (hf.integrable one_le_two)),
    covariance_sub_const_right (integrable_empiricalExpectation hX hmap (hg.integrable one_le_two)),
    covariance_empiricalExpectation hX hmap hindep hf hg]
  have hpos : (0 : ℝ) < Fintype.card κ := mod_cast Fintype.card_pos
  rw [← mul_assoc, ← Real.sqrt_mul hpos.le, Real.sqrt_mul_self hpos.le]
  exact mul_div_cancel₀ _ hpos.ne'
/-- Exact variance of `empiricalProcessOfFintype` under pairwise independence:
$\mathrm{Var}_\mu(\mathbb{G}_X f) = \mathrm{Var}_P(f)$. -/
theorem variance_empiricalProcessOfFintype [IsProbabilityMeasure μ] (hX : ∀ i, Measurable (X i))
    (hmap : ∀ i, μ.map (X i) = P) (hindep : Pairwise fun i j ↦ X i ⟂ᵢ[μ] X j) {f : α → ℝ}
    (hf : MemLp f 2 P) :
    Var[fun ω ↦ empiricalProcessOfFintype P (fun i ↦ X i ω) f; μ] = Var[f; P] := by
  rw [← covariance_self (memLp_empiricalProcessOfFintype hX hmap hf).aemeasurable,
    covariance_empiricalProcessOfFintype hX hmap hindep hf hf, covariance_self hf.aemeasurable]
/-- Product-measure specialization of `integral_empiricalExpectation` on $P^{\otimes \kappa}$. -/
theorem integral_empiricalExpectation_pi [IsProbabilityMeasure P] {f : α → ℝ}
    (hf : Integrable f P) :
    ∫ x, empiricalExpectation x f ∂Measure.pi (fun _ : κ ↦ P) = ∫ a, f a ∂P :=
  integral_empiricalExpectation (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq) hf
/-- Product-measure specialization of `integral_empiricalProcessOfFintype` on
$P^{\otimes \kappa}$. -/
theorem integral_empiricalProcessOfFintype_pi [IsProbabilityMeasure P] {f : α → ℝ}
    (hf : Integrable f P) :
    ∫ x, empiricalProcessOfFintype P x f ∂Measure.pi (fun _ : κ ↦ P) = 0 :=
  integral_empiricalProcessOfFintype (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq) hf
/-- Product-measure specialization of `covariance_empiricalExpectation` on $P^{\otimes \kappa}$. -/
theorem covariance_empiricalExpectation_pi [IsProbabilityMeasure P] {f g : α → ℝ} (hf : MemLp f 2 P)
    (hg : MemLp g 2 P) : cov[fun x : κ → α ↦ empiricalExpectation x f,
      fun x : κ → α ↦ empiricalExpectation x g; Measure.pi (fun _ : κ ↦ P)] =
        cov[f, g; P] / (Fintype.card κ : ℝ) :=
  covariance_empiricalExpectation (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq)
    (fun _ _ hij ↦ (iIndepFun_pi (μ := fun _ : κ ↦ P) fun _ ↦ aemeasurable_id).indepFun hij) hf hg
/-- Product-measure specialization of `variance_empiricalExpectation` on $P^{\otimes \kappa}$. -/
theorem variance_empiricalExpectation_pi [IsProbabilityMeasure P] {f : α → ℝ} (hf : MemLp f 2 P) :
    Var[fun x : κ → α ↦ empiricalExpectation x f; Measure.pi (fun _ : κ ↦ P)] =
      Var[f; P] / (Fintype.card κ : ℝ) :=
  variance_empiricalExpectation (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq)
    (fun _ _ hij ↦ (iIndepFun_pi (μ := fun _ : κ ↦ P) fun _ ↦ aemeasurable_id).indepFun hij) hf
/-- Product-measure specialization of `covariance_empiricalProcessOfFintype` on
$P^{\otimes \kappa}$. -/
theorem covariance_empiricalProcessOfFintype_pi [IsProbabilityMeasure P] {f g : α → ℝ}
    (hf : MemLp f 2 P) (hg : MemLp g 2 P) :
    cov[fun x : κ → α ↦ empiricalProcessOfFintype P x f,
        fun x : κ → α ↦ empiricalProcessOfFintype P x g; Measure.pi (fun _ : κ ↦ P)] =
      cov[f, g; P] :=
  covariance_empiricalProcessOfFintype (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq)
    (fun _ _ hij ↦ (iIndepFun_pi (μ := fun _ : κ ↦ P) fun _ ↦ aemeasurable_id).indepFun hij) hf hg
/-- Product-measure specialization of `variance_empiricalProcessOfFintype` on
$P^{\otimes \kappa}$. -/
theorem variance_empiricalProcessOfFintype_pi [IsProbabilityMeasure P] {f : α → ℝ}
    (hf : MemLp f 2 P) :
    Var[fun x : κ → α ↦ empiricalProcessOfFintype P x f; Measure.pi (fun _ : κ ↦ P)] = Var[f; P] :=
  variance_empiricalProcessOfFintype (fun i ↦ measurable_pi_apply i)
    (fun i ↦ (measurePreserving_eval (fun _ : κ ↦ P) i).map_eq)
    (fun _ _ hij ↦ (iIndepFun_pi (μ := fun _ : κ ↦ P) fun _ ↦ aemeasurable_id).indepFun hij) hf
end EmpiricalMoments

/-! ### Bounded-Difference Stability and McDiarmid Sub-Gaussian Concentration -/

section McDiarmidConcentration
private lemma abs_csSup_image_sub_le {ι : Type*} {S : Set ι} {u v : ι → ℝ} {c : ℝ} (hc : 0 ≤ c)
    (hu : BddAbove (u '' S)) (hv : BddAbove (v '' S)) (hdiff : ∀ f ∈ S, |u f - v f| ≤ c) :
    |sSup (u '' S) - sSup (v '' S)| ≤ c := by
  rcases S.eq_empty_or_nonempty with rfl | hne
  · simpa using hc
  · refine abs_sub_le_iff.mpr
      ⟨sub_le_iff_le_add.mpr (csSup_le (hne.image u) ?_),
       sub_le_iff_le_add.mpr (csSup_le (hne.image v) ?_)⟩
    · rintro _ ⟨f, hf, rfl⟩
      exact (by linarith [(abs_sub_le_iff.mp (hdiff f hf)).1] : u f ≤ c + v f).trans
        (add_le_add_right (le_csSup hv ⟨f, hf, rfl⟩) c)
    · rintro _ ⟨f, hf, rfl⟩
      exact (by linarith [(abs_sub_le_iff.mp (hdiff f hf)).2] : v f ≤ c + u f).trans
        (add_le_add_right (le_csSup hu ⟨f, hf, rfl⟩) c)
private lemma abs_empiricalExpectation_sub_le_of_coord {α κ : Type*} [Fintype κ] {x x' : κ → α}
    {i : κ} (hxx' : ∀ l, l ≠ i → x l = x' l) {f : α → ℝ} {B : ℝ}
    (hosc : ∀ a b : α, |f a - f b| ≤ B) :
    |empiricalExpectation x f - empiricalExpectation x' f| ≤ B / (Fintype.card κ : ℝ) := by
  classical
  rw [empiricalExpectation_def, empiricalExpectation_def, ← mul_sub, ← Finset.sum_sub_distrib,
    Finset.sum_eq_single i (fun l _ hli ↦ by rw [hxx' l hli, sub_self]) (by simp), abs_mul,
    abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg _)), div_eq_inv_mul]
  exact mul_le_mul_of_nonneg_left (hosc (x i) (x' i)) (inv_nonneg.mpr (Nat.cast_nonneg _))
private lemma measureReal_le_neg_le_exp {Ω' : Type*} [MeasurableSpace Ω'] {ν : Measure Ω'}
    {Z : Ω' → ℝ} {v : ℝ≥0} (hsub : HasSubgaussianMGF Z v ν) {t : ℝ} (ht : 0 ≤ t) :
    ν.real {ω | Z ω ≤ -t} ≤ Real.exp (-t ^ 2 / (2 * (v : ℝ))) :=
  (show {ω | Z ω ≤ -t} = {ω | t ≤ (-Z) ω} by ext ω; simp [le_neg]) ▸ hsub.neg.measure_ge_le ht
private lemma measureReal_abs_ge_le_two_mul_exp {Ω' : Type*} [MeasurableSpace Ω'] {ν : Measure Ω'}
    [IsFiniteMeasure ν] {Z : Ω' → ℝ} {v : ℝ≥0} (hsub : HasSubgaussianMGF Z v ν) {t : ℝ}
    (ht : 0 ≤ t) : ν.real {ω | t ≤ |Z ω|} ≤ 2 * Real.exp (-t ^ 2 / (2 * (v : ℝ))) := by
  have hset : {ω | t ≤ |Z ω|} ⊆ {ω | t ≤ Z ω} ∪ {ω | t ≤ (-Z) ω} := fun ω hω ↦
    (le_abs.mp (Set.mem_ofPred_eq ▸ hω)).elim Or.inl Or.inr
  exact ((measureReal_mono hset).trans (measureReal_union_le _ _)).trans
    ((add_le_add (hsub.measure_ge_le ht) (hsub.neg.measure_ge_le ht)).trans_eq (by ring))
private lemma sum_mcdiarmid_var_proxy_eq (κ : Type*) [Fintype κ] [Nonempty κ] {B : ℝ} (hB : 0 ≤ B) :
    (∑ _ : κ, (B / (Fintype.card κ : ℝ)).toNNReal ^ 2 / 4) =
      B.toNNReal ^ 2 / (4 * (Fintype.card κ : ℝ≥0)) := by
  have hne : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  rw [Finset.sum_const, Finset.card_univ, nsmul_eq_mul]; ext; push_cast
  rw [Real.coe_toNNReal _ (div_nonneg hB (Nat.cast_nonneg _)), Real.coe_toNNReal _ hB]; field_simp
private lemma mcdiarmid_osc_exponent_eq (κ : Type*) [Fintype κ] [Nonempty κ] {B t : ℝ}
    (hB : 0 < B) : -t ^ 2 / (2 * ((B.toNNReal ^ 2 / (4 * (Fintype.card κ : ℝ≥0)) : ℝ≥0) : ℝ)) =
      -2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2 := by
  have hcard : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  have hBne : B ≠ 0 := hB.ne'
  push_cast; rw [Real.coe_toNNReal _ hB.le]; field_simp; ring
private lemma var_proxy_two_mul_eq (κ : Type*) [Fintype κ] [Nonempty κ] {M : ℝ} (hM : 0 ≤ M) :
    (2 * M).toNNReal ^ 2 / (4 * (Fintype.card κ : ℝ≥0)) =
      M.toNNReal ^ 2 / (Fintype.card κ : ℝ≥0) := by
  have hcard : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  ext; push_cast
  rw [Real.coe_toNNReal _ (by positivity), Real.coe_toNNReal _ hM]; field_simp; ring
private lemma mcdiarmid_bdd_exponent_eq (κ : Type*) [Fintype κ] [Nonempty κ] {M t : ℝ}
    (hM : 0 < M) : -t ^ 2 / (2 * ((M.toNNReal ^ 2 / (Fintype.card κ : ℝ≥0) : ℝ≥0) : ℝ)) =
      -(Fintype.card κ : ℝ) * t ^ 2 / (2 * M ^ 2) := by
  have hcard : (Fintype.card κ : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  have hMne : M ≠ 0 := hM.ne'
  push_cast; rw [Real.coe_toNNReal _ hM.le]; field_simp

variable {α κ : Type*} [MeasurableSpace α] [Fintype κ]
/-- Countable-class Borel measurability of `empiricalSupDiscrepancy` on $\alpha^\kappa$. -/
theorem measurable_empiricalSupDiscrepancy (P : Measure α) {ℱ : Set (α → ℝ)}
    (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f) :
    Measurable (empiricalSupDiscrepancy P ℱ : (κ → α) → ℝ) :=
  Measurable.sSup hcount fun f hf ↦ continuous_abs.measurable.comp
    ((measurable_empiricalExpectation (hmeas f hf)).sub measurable_const)
/-- Countable-class Borel measurability of `empiricalSupExcess` on $\alpha^\kappa$. -/
theorem measurable_empiricalSupExcess (P : Measure α) {ℱ : Set (α → ℝ)}
    (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f) :
    Measurable (empiricalSupExcess P ℱ : (κ → α) → ℝ) :=
  Measurable.sSup hcount fun f hf ↦
    (measurable_empiricalExpectation (hmeas f hf)).sub measurable_const

section NonemptySample
variable [Nonempty κ]
/-- If $f$ is $P$-integrable under a probability measure $P$ with pairwise oscillation at most $B$,
then $|\hat{P}_x f - \int f\,\mathrm{d}P| \le B$. -/
theorem abs_empiricalExpectation_sub_integral_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {f : α → ℝ} (hf : Integrable f P) {B : ℝ} (hosc : ∀ a b : α, |f a - f b| ≤ B) (x : κ → α) :
    |empiricalExpectation x f - ∫ a, f a ∂P| ≤ B := by
  have hpoint : ∀ i : κ, |f (x i) - ∫ a, f a ∂P| ≤ B := fun i ↦ by
    rw [show f (x i) - ∫ a, f a ∂P = ∫ a, (f (x i) - f a) ∂P by
      rw [integral_sub (integrable_const _) hf, integral_const, probReal_univ, one_smul]]
    simpa only [Real.norm_eq_abs, probReal_univ, mul_one] using norm_integral_le_of_norm_le_const
      (ae_of_all P fun a ↦ (Real.norm_eq_abs _).trans_le (hosc (x i) a))
  have hne : ((Fintype.card κ : ℕ) : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr Fintype.card_ne_zero
  rw [show empiricalExpectation x f - ∫ a, f a ∂P =
      ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i : κ, (f (x i) - ∫ a, f a ∂P) by
    rw [Finset.sum_sub_distrib, mul_sub, ← empiricalExpectation_def, Finset.sum_const,
      Finset.card_univ, nsmul_eq_mul, inv_mul_cancel_left₀ hne],
    abs_mul, abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg _))]
  exact ((mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _)
    (inv_nonneg.mpr (Nat.cast_nonneg _))).trans
    (mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ hpoint i)
      (inv_nonneg.mpr (Nat.cast_nonneg _)))).trans_eq
    (by rw [Finset.sum_const, Finset.card_univ, nsmul_eq_mul, inv_mul_cancel_left₀ hne])
/-- Pairwise oscillation at most $B$ bounds the absolute empirical deviations over $\mathcal{F}$. -/
theorem bddAbove_empiricalSupDiscrepancy_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ}
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) (x : κ → α) :
    BddAbove ((fun f ↦ |empiricalExpectation x f - ∫ a, f a ∂P|) '' ℱ) :=
  ⟨B, fun _ ⟨f, hf, hEq⟩ ↦
    hEq ▸ abs_empiricalExpectation_sub_integral_le_of_osc P (hint f hf) (hosc f hf) x⟩
/-- Pairwise oscillation at most $B$ bounds centered empirical evaluations over $\mathcal{F}$. -/
theorem bddAbove_empiricalSupExcess_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ}
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) (x : κ → α) :
    BddAbove ((fun f ↦ empiricalExpectation x f - ∫ a, f a ∂P) '' ℱ) :=
  ⟨B, fun _ ⟨f, hf, hEq⟩ ↦ hEq ▸ (le_abs_self _).trans
    (abs_empiricalExpectation_sub_integral_le_of_osc P (hint f hf) (hosc f hf) x)⟩
/-- Uniform upper bound `empiricalSupDiscrepancy P ℱ x ≤ B` under pairwise oscillation $B \ge 0$. -/
theorem empiricalSupDiscrepancy_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) (x : κ → α) :
    empiricalSupDiscrepancy P ℱ x ≤ B :=
  (empiricalSupDiscrepancy_le_iff hB (bddAbove_empiricalSupDiscrepancy_of_osc P hint hosc x)).mpr
    fun f hf ↦ abs_empiricalExpectation_sub_integral_le_of_osc P (hint f hf) (hosc f hf) x
/-- Magnitude bound `|empiricalSupExcess P ℱ x| ≤ B` under pairwise oscillation $B \ge 0$. -/
theorem abs_empiricalSupExcess_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) (x : κ → α) : |empiricalSupExcess P ℱ x| ≤ B := by
  rcases ℱ.eq_empty_or_nonempty with rfl | ⟨f₀, hf₀⟩
  · simpa using hB
  · exact abs_le.mpr
      ⟨(abs_le.mp (abs_empiricalExpectation_sub_integral_le_of_osc P (hint f₀ hf₀)
          (hosc f₀ hf₀) x)).1.trans
          (le_empiricalSupExcess (bddAbove_empiricalSupExcess_of_osc P hint hosc x) hf₀),
       (empiricalSupExcess_le_empiricalSupDiscrepancy ⟨f₀, hf₀⟩
          (bddAbove_empiricalSupDiscrepancy_of_osc P hint hosc x)).trans
          (empiricalSupDiscrepancy_le_of_osc P hint hB hosc x)⟩
/-- Coordinate Lipschitz stability of `empiricalSupDiscrepancy` with modulus $B / |\kappa|$. -/
theorem abs_empiricalSupDiscrepancy_sub_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {i : κ} {x x' : κ → α}
    (hxx' : ∀ l, l ≠ i → x l = x' l) :
    |empiricalSupDiscrepancy P ℱ x - empiricalSupDiscrepancy P ℱ x'| ≤ B / (Fintype.card κ : ℝ) :=
  abs_csSup_image_sub_le (div_nonneg hB (Nat.cast_nonneg _))
    (bddAbove_empiricalSupDiscrepancy_of_osc P hint hosc x)
    (bddAbove_empiricalSupDiscrepancy_of_osc P hint hosc x') fun f hf ↦
      ((abs_abs_sub_abs_le _ _).trans_eq (by ring_nf)).trans
        (abs_empiricalExpectation_sub_le_of_coord hxx' (hosc f hf))
/-- Coordinate Lipschitz stability of `empiricalSupExcess` with modulus $B / |\kappa|$. -/
theorem abs_empiricalSupExcess_sub_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {i : κ} {x x' : κ → α}
    (hxx' : ∀ l, l ≠ i → x l = x' l) :
    |empiricalSupExcess P ℱ x - empiricalSupExcess P ℱ x'| ≤ B / (Fintype.card κ : ℝ) := by
  refine abs_csSup_image_sub_le (div_nonneg hB (Nat.cast_nonneg _))
    (bddAbove_empiricalSupExcess_of_osc P hint hosc x)
    (bddAbove_empiricalSupExcess_of_osc P hint hosc x') fun f hf ↦ ?_
  rw [show (empiricalExpectation x f - ∫ a, f a ∂P) - (empiricalExpectation x' f - ∫ a, f a ∂P) =
    empiricalExpectation x f - empiricalExpectation x' f by ring]
  exact abs_empiricalExpectation_sub_le_of_coord hxx' (hosc f hf)
/-- Integrability of `empiricalSupDiscrepancy P ℱ` under any finite measure on $\alpha^\kappa$. -/
theorem integrable_empiricalSupDiscrepancy_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ν : Measure (κ → α)} [IsFiniteMeasure ν] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) : Integrable (empiricalSupDiscrepancy P ℱ) ν :=
  (integrable_const B).mono'
    (measurable_empiricalSupDiscrepancy P hcount hmeas).aestronglyMeasurable
    (ae_of_all ν fun x ↦ (Real.norm_of_nonneg (empiricalSupDiscrepancy_nonneg P ℱ x)).trans_le
      (empiricalSupDiscrepancy_le_of_osc P hint hB hosc x))
/-- Integrability of `empiricalSupExcess P ℱ` under any finite measure on $\alpha^\kappa$. -/
theorem integrable_empiricalSupExcess_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ν : Measure (κ → α)} [IsFiniteMeasure ν] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) : Integrable (empiricalSupExcess P ℱ) ν :=
  (integrable_const B).mono' (measurable_empiricalSupExcess P hcount hmeas).aestronglyMeasurable
    (ae_of_all ν fun x ↦
      (Real.norm_eq_abs _).trans_le (abs_empiricalSupExcess_le_of_osc P hint hB hosc x))
/-- **McDiarmid Sub-Gaussian MGF of `empiricalSupDiscrepancy`** with variance proxy
$B^2 / (4|\kappa|)$. -/
theorem hasSubgaussianMGF_empiricalSupDiscrepancy_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f)
    (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) :
    HasSubgaussianMGF (fun x : κ → α ↦ empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P))
      (B.toNNReal ^ 2 / (4 * (Fintype.card κ : ℝ≥0))) (Measure.pi fun _ : κ ↦ P) :=
  sum_mcdiarmid_var_proxy_eq κ hB ▸
    TauCeti.Probability.hasSubgaussianMGF_of_bounded_differences (fun _ : κ ↦ P)
      (empiricalSupDiscrepancy P ℱ) (measurable_empiricalSupDiscrepancy P hcount hmeas)
      (fun _ ↦ B / (Fintype.card κ : ℝ))
      (fun _ _ _ hxx' ↦ abs_empiricalSupDiscrepancy_sub_le_of_osc P hint hB hosc hxx')
/-- **McDiarmid Sub-Gaussian MGF of `empiricalSupExcess`** with variance proxy
$B^2 / (4|\kappa|)$. -/
theorem hasSubgaussianMGF_empiricalSupExcess_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f)
    (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 ≤ B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) :
    HasSubgaussianMGF (fun x : κ → α ↦ empiricalSupExcess P ℱ x -
      ∫ y, empiricalSupExcess P ℱ y ∂Measure.pi (fun _ : κ ↦ P))
      (B.toNNReal ^ 2 / (4 * (Fintype.card κ : ℝ≥0))) (Measure.pi fun _ : κ ↦ P) :=
  sum_mcdiarmid_var_proxy_eq κ hB ▸
    TauCeti.Probability.hasSubgaussianMGF_of_bounded_differences (fun _ : κ ↦ P)
      (empiricalSupExcess P ℱ) (measurable_empiricalSupExcess P hcount hmeas)
      (fun _ ↦ B / (Fintype.card κ : ℝ))
      (fun _ _ _ hxx' ↦ abs_empiricalSupExcess_sub_le_of_osc P hint hB hosc hxx')
/-- Upper McDiarmid tail bound for `empiricalSupDiscrepancy` under pairwise oscillation $B > 0$. -/
theorem measureReal_empiricalSupDiscrepancy_sub_ge_le_of_osc (P : Measure α)
    [IsProbabilityMeasure P] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 < B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | t ≤ empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P)} ≤
        Real.exp (-2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2) :=
  mcdiarmid_osc_exponent_eq κ hB ▸
    (hasSubgaussianMGF_empiricalSupDiscrepancy_of_osc (κ := κ) P hcount hmeas hint hB.le
      hosc).measure_ge_le ht
/-- Lower McDiarmid tail bound for `empiricalSupDiscrepancy` under pairwise oscillation $B > 0$. -/
theorem measureReal_empiricalSupDiscrepancy_sub_le_neg_le_of_osc (P : Measure α)
    [IsProbabilityMeasure P] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 < B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P) ≤ -t} ≤
        Real.exp (-2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2) :=
  mcdiarmid_osc_exponent_eq κ hB ▸ measureReal_le_neg_le_exp
    (hasSubgaussianMGF_empiricalSupDiscrepancy_of_osc (κ := κ) P hcount hmeas hint hB.le hosc) ht
/-- Two-sided McDiarmid tail bound for `empiricalSupDiscrepancy` under pairwise oscillation
$B > 0$. -/
theorem measureReal_abs_empiricalSupDiscrepancy_sub_ge_le_of_osc (P : Measure α)
    [IsProbabilityMeasure P] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 < B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | t ≤ |empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P)|} ≤
        2 * Real.exp (-2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2) :=
  mcdiarmid_osc_exponent_eq κ hB ▸ measureReal_abs_ge_le_two_mul_exp
    (hasSubgaussianMGF_empiricalSupDiscrepancy_of_osc (κ := κ) P hcount hmeas hint hB.le hosc) ht
/-- Upper McDiarmid tail bound for `empiricalSupExcess` under pairwise oscillation $B > 0$. -/
theorem measureReal_empiricalSupExcess_sub_ge_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f)
    (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 < B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | t ≤ empiricalSupExcess P ℱ x -
      ∫ y, empiricalSupExcess P ℱ y ∂Measure.pi (fun _ : κ ↦ P)} ≤
        Real.exp (-2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2) :=
  mcdiarmid_osc_exponent_eq κ hB ▸
    (hasSubgaussianMGF_empiricalSupExcess_of_osc (κ := κ) P hcount hmeas hint hB.le
      hosc).measure_ge_le ht
/-- Lower McDiarmid tail bound for `empiricalSupExcess` under pairwise oscillation $B > 0$. -/
theorem measureReal_empiricalSupExcess_sub_le_neg_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f)
    (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 < B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | empiricalSupExcess P ℱ x -
      ∫ y, empiricalSupExcess P ℱ y ∂Measure.pi (fun _ : κ ↦ P) ≤ -t} ≤
        Real.exp (-2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2) :=
  mcdiarmid_osc_exponent_eq κ hB ▸ measureReal_le_neg_le_exp
    (hasSubgaussianMGF_empiricalSupExcess_of_osc (κ := κ) P hcount hmeas hint hB.le hosc) ht
/-- Two-sided McDiarmid tail bound for `empiricalSupExcess` under pairwise oscillation $B > 0$. -/
theorem measureReal_abs_empiricalSupExcess_sub_ge_le_of_osc (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f)
    (hint : ∀ f ∈ ℱ, Integrable f P) {B : ℝ} (hB : 0 < B)
    (hosc : ∀ f ∈ ℱ, ∀ a b : α, |f a - f b| ≤ B) {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | t ≤ |empiricalSupExcess P ℱ x -
      ∫ y, empiricalSupExcess P ℱ y ∂Measure.pi (fun _ : κ ↦ P)|} ≤
        2 * Real.exp (-2 * (Fintype.card κ : ℝ) * t ^ 2 / B ^ 2) :=
  mcdiarmid_osc_exponent_eq κ hB ▸ measureReal_abs_ge_le_two_mul_exp
    (hasSubgaussianMGF_empiricalSupExcess_of_osc (κ := κ) P hcount hmeas hint hB.le hosc) ht
/-- Uniformly bounded class $|f| \le M$ ($M \ge 0$): centered `empiricalSupDiscrepancy` has
variance proxy $M^2 / |\kappa|$. -/
theorem hasSubgaussianMGF_empiricalSupDiscrepancy_of_bdd (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 ≤ M)
    (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) :
    HasSubgaussianMGF (fun x : κ → α ↦ empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P))
      (M.toNNReal ^ 2 / (Fintype.card κ : ℝ≥0)) (Measure.pi fun _ : κ ↦ P) :=
  var_proxy_two_mul_eq κ hM ▸ hasSubgaussianMGF_empiricalSupDiscrepancy_of_osc P hcount hmeas
    (fun f hf ↦ Integrable.of_bound (hmeas f hf).aestronglyMeasurable M
      (ae_of_all P fun a ↦ (Real.norm_eq_abs _).trans_le (hbdd f hf a)))
    (by positivity) (fun f hf a b ↦ by linarith [abs_sub (f a) (f b), hbdd f hf a, hbdd f hf b])
/-- Uniformly bounded class $|f| \le M$ ($M \ge 0$): centered `empiricalSupExcess` has variance
proxy $M^2 / |\kappa|$. -/
theorem hasSubgaussianMGF_empiricalSupExcess_of_bdd (P : Measure α) [IsProbabilityMeasure P]
    {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable) (hmeas : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 ≤ M)
    (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M) :
    HasSubgaussianMGF (fun x : κ → α ↦ empiricalSupExcess P ℱ x -
      ∫ y, empiricalSupExcess P ℱ y ∂Measure.pi (fun _ : κ ↦ P))
      (M.toNNReal ^ 2 / (Fintype.card κ : ℝ≥0)) (Measure.pi fun _ : κ ↦ P) :=
  var_proxy_two_mul_eq κ hM ▸ hasSubgaussianMGF_empiricalSupExcess_of_osc P hcount hmeas
    (fun f hf ↦ Integrable.of_bound (hmeas f hf).aestronglyMeasurable M
      (ae_of_all P fun a ↦ (Real.norm_eq_abs _).trans_le (hbdd f hf a)))
    (by positivity) (fun f hf a b ↦ by linarith [abs_sub (f a) (f b), hbdd f hf a, hbdd f hf b])
/-- Upper McDiarmid tail bound for a uniformly bounded class $|f| \le M$ ($M > 0$). -/
theorem measureReal_empiricalSupDiscrepancy_sub_ge_le_of_bdd (P : Measure α)
    [IsProbabilityMeasure P] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 < M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M)
    {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | t ≤ empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P)} ≤
        Real.exp (-(Fintype.card κ : ℝ) * t ^ 2 / (2 * M ^ 2)) :=
  mcdiarmid_bdd_exponent_eq κ hM ▸
    (hasSubgaussianMGF_empiricalSupDiscrepancy_of_bdd (κ := κ) P hcount hmeas hM.le
      hbdd).measure_ge_le ht
/-- Lower McDiarmid tail bound for a uniformly bounded class $|f| \le M$ ($M > 0$). -/
theorem measureReal_empiricalSupDiscrepancy_sub_le_neg_le_of_bdd (P : Measure α)
    [IsProbabilityMeasure P] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 < M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M)
    {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P) ≤ -t} ≤
        Real.exp (-(Fintype.card κ : ℝ) * t ^ 2 / (2 * M ^ 2)) :=
  mcdiarmid_bdd_exponent_eq κ hM ▸ measureReal_le_neg_le_exp
    (hasSubgaussianMGF_empiricalSupDiscrepancy_of_bdd (κ := κ) P hcount hmeas hM.le hbdd) ht
/-- Two-sided McDiarmid tail bound for a uniformly bounded class $|f| \le M$ ($M > 0$). -/
theorem measureReal_abs_empiricalSupDiscrepancy_sub_ge_le_of_bdd (P : Measure α)
    [IsProbabilityMeasure P] {ℱ : Set (α → ℝ)} (hcount : ℱ.Countable)
    (hmeas : ∀ f ∈ ℱ, Measurable f) {M : ℝ} (hM : 0 < M) (hbdd : ∀ f ∈ ℱ, ∀ a : α, |f a| ≤ M)
    {t : ℝ} (ht : 0 ≤ t) :
    (Measure.pi fun _ : κ ↦ P).real {x : κ → α | t ≤ |empiricalSupDiscrepancy P ℱ x -
      ∫ y, empiricalSupDiscrepancy P ℱ y ∂Measure.pi (fun _ : κ ↦ P)|} ≤
        2 * Real.exp (-(Fintype.card κ : ℝ) * t ^ 2 / (2 * M ^ 2)) :=
  mcdiarmid_bdd_exponent_eq κ hM ▸ measureReal_abs_ge_le_two_mul_exp
    (hasSubgaussianMGF_empiricalSupDiscrepancy_of_bdd (κ := κ) P hcount hmeas hM.le hbdd) ht
end NonemptySample
end McDiarmidConcentration

/-! ### Sharpness, Heavy-Tailed Divergence, and Separation Witnesses on `ℝ` -/

section Witnesses
/-- Degenerate zero-discrepancy witness on `ℝ` with `TauCeti.Probability.rademacherMeasure`. -/
theorem empiricalSupDiscrepancy_singleton_zero_rademacherMeasure
    {κ : Type*} [Fintype κ] (x : κ → ℝ) :
    empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {(0 : ℝ → ℝ)} x = 0 := by simp
/-- Strictly positive separation witness on `ℝ` with `TauCeti.Probability.rademacherMeasure`: on
`{id, -id}` and $x \equiv 1$, `empiricalSupDiscrepancy` equals $1$. -/
theorem empiricalSupDiscrepancy_pair_id_neg_rademacherMeasure {κ : Type*} [Fintype κ] [Nonempty κ] :
    empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure
      ({(id : ℝ → ℝ), fun u : ℝ ↦ -u} : Set (ℝ → ℝ)) (fun _ : κ ↦ (1 : ℝ)) = 1 := by
  classical
  let s : Finset (ℝ → ℝ) := {id, fun u : ℝ ↦ -u}
  rw [show ({(id : ℝ → ℝ), fun u : ℝ ↦ -u} : Set (ℝ → ℝ)) = (s : Set (ℝ → ℝ)) by simp [s],
    empiricalSupDiscrepancy_coe_finset_eq_sup' _ (by simp [s])]
  have hid_val : |empiricalExpectation (fun _ : κ ↦ (1 : ℝ)) (id : ℝ → ℝ) -
      ∫ a, (id : ℝ → ℝ) a ∂TauCeti.Probability.rademacherMeasure| = 1 := by
    simp [TauCeti.Probability.integral_id_rademacherMeasure]
  refine le_antisymm (Finset.sup'_le _ _ fun f hf ↦ ?_)
    (hid_val.symm.le.trans (Finset.le_sup'
      (fun f : ℝ → ℝ ↦ |empiricalExpectation (fun _ : κ ↦ (1 : ℝ)) f -
        ∫ a, f a ∂TauCeti.Probability.rademacherMeasure|) (by simp [s] : (id : ℝ → ℝ) ∈ s)))
  rcases (by simpa [s] using hf : f = id ∨ f = fun u : ℝ ↦ -u) with rfl | rfl
  · exact hid_val.le
  · rw [empiricalExpectation_const_sample, integral_neg,
      TauCeti.Probability.integral_id_rademacherMeasure]; norm_num
/-- Under the i.i.d. Rademacher product measure on $\mathbb{R}^\kappa$, the normalized empirical
process at `id : ℝ → ℝ` has variance $1$. -/
theorem variance_empiricalProcessOfFintype_id_rademacherMeasure
    {κ : Type*} [Fintype κ] [Nonempty κ] :
    Var[fun x : κ → ℝ ↦
        empiricalProcessOfFintype TauCeti.Probability.rademacherMeasure x (id : ℝ → ℝ);
      Measure.pi (fun _ : κ ↦ TauCeti.Probability.rademacherMeasure)] = 1 := by
  have hmem : MemLp (id : ℝ → ℝ) 2 TauCeti.Probability.rademacherMeasure :=
    (memLp_two_iff_integrable_sq measurable_id.aestronglyMeasurable).mpr
      (TauCeti.Probability.integrable_rademacherMeasure _)
  rw [variance_empiricalProcessOfFintype_pi hmem, TauCeti.Probability.variance_id_rademacherMeasure]
/-- Single-coordinate jump sharpness witness on `ℝ` (`κ = Fin 2`) with
`TauCeti.Probability.rademacherMeasure`: $f_0(u) = \max(-1, \min(1, u))$ ($|f_0| \le 1$, $B = 2$)
attains $|\|\hat{P}_x - P\|_{\{f_0\}} - \|\hat{P}_{x'} - P\|_{\{f_0\}}| = 1 = 2 / |\mathrm{Fin}\,2|$
between $x = (1, 1)$ and $x' = (1, -1)$. -/
theorem exists_rademacher_mcdiarmid_jump_witness :
    ∃ (f₀ : ℝ → ℝ) (x x' : Fin 2 → ℝ),
      (∀ u, |f₀ u| ≤ 1) ∧ (∀ a b, |f₀ a - f₀ b| ≤ 2) ∧
      ∫ u, f₀ u ∂TauCeti.Probability.rademacherMeasure = 0 ∧
      (∀ l : Fin 2, l ≠ 1 → x l = x' l) ∧
      empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {f₀} x = 1 ∧
      empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {f₀} x' = 0 ∧
      |empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {f₀} x -
        empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {f₀} x'| =
          2 / (Fintype.card (Fin 2) : ℝ) := by
  let f₀ : ℝ → ℝ := fun u ↦ max (-1) (min 1 u)
  let x : Fin 2 → ℝ := fun _ ↦ 1
  let x' : Fin 2 → ℝ := fun i ↦ if i = 0 then 1 else -1
  have hb : ∀ u, |f₀ u| ≤ 1 := fun u ↦
    abs_le.mpr ⟨le_max_left _ _, max_le (by norm_num) (min_le_left _ _)⟩
  have hmean : ∫ u, f₀ u ∂TauCeti.Probability.rademacherMeasure = 0 := by
    rw [TauCeti.Probability.integral_rademacherMeasure]; norm_num [f₀]
  have hx : empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {f₀} x = 1 := by
    rw [empiricalSupDiscrepancy_singleton, hmean, empiricalExpectation_def, Fin.sum_univ_two]
    norm_num [f₀, x]
  have hx' : empiricalSupDiscrepancy TauCeti.Probability.rademacherMeasure {f₀} x' = 0 := by
    rw [empiricalSupDiscrepancy_singleton, hmean, empiricalExpectation_def, Fin.sum_univ_two]
    norm_num [f₀, x']
  refine ⟨f₀, x, x', hb, fun a b ↦ by linarith [abs_sub (f₀ a) (f₀ b), hb a, hb b], hmean,
    fun l hl ↦ by fin_cases l <;> simp_all [x, x'], hx, hx', by rw [hx, hx']; norm_num⟩
/-- Heavy-tailed Pareto necessity witness on `ℝ`: under `paretoMeasure 1 2` (density
$2 u^{-3} \mathbf{1}_{[1, \infty)}(u)$), $g(u) = u \mathbf{1}_{[1, \infty)}(u) \in L^1(P)$ has mean
$2$, yet $\exp(\lambda (g - 2))$ is not $P$-integrable for any $\lambda > 0$. -/
theorem not_integrable_exp_paretoMeasure_witness :
    let P := paretoMeasure 1 2
    let g : ℝ → ℝ := (Ici (1 : ℝ)).indicator id
    IsProbabilityMeasure P ∧ Integrable g P ∧ ∫ u, g u ∂P = 2 ∧
      ∀ t > 0, ¬ Integrable (fun u ↦ Real.exp (t * (g u - 2))) P := by
  dsimp
  have hae : (Ici (1 : ℝ)).indicator (id : ℝ → ℝ) =ᵐ[paretoMeasure 1 2] id :=
    (TauCeti.Probability.ae_paretoMeasure_mem_Ici 1 2).mono fun _ hu ↦ Set.indicator_of_mem hu id
  have hint_id : Integrable (id : ℝ → ℝ) (paretoMeasure 1 2) :=
    (TauCeti.Probability.integrable_id_paretoMeasure_iff zero_lt_one zero_lt_two).mpr one_lt_two
  have hmean : ∫ u, (Ici (1 : ℝ)).indicator (id : ℝ → ℝ) u ∂paretoMeasure 1 2 = 2 := by
    rw [integral_congr_ae hae]
    have hm :=
      TauCeti.Probability.integral_id_paretoMeasure (t := 1) (r := 2) zero_lt_one one_lt_two
    norm_num at hm ⊢; exact hm
  refine ⟨isProbabilityMeasure_paretoMeasure zero_lt_one zero_lt_two, hint_id.congr hae.symm,
    hmean, fun t ht h_exp ↦ ?_⟩
  have hae_exp : (fun u ↦ Real.exp (t * ((Ici (1 : ℝ)).indicator id u - 2))) =ᵐ[paretoMeasure 1 2]
      fun u ↦ Real.exp (-2 * t) * Real.exp (t * u) :=
    hae.mono fun u hu ↦ by dsimp only; rw [hu, id_eq, ← Real.exp_add]; congr 1; ring
  have h_id_exp : Integrable (fun u ↦ Real.exp (t * u)) (paretoMeasure 1 2) := by
    simpa [← mul_assoc, Real.exp_neg, inv_mul_cancel₀ (Real.exp_ne_zero _)] using
      (h_exp.congr hae_exp).const_mul (Real.exp (2 * t))
  exact not_le_of_gt ht
    ((TauCeti.Probability.integrable_exp_mul_id_paretoMeasure_iff zero_lt_one zero_lt_two t).mp
      h_id_exp)
/-- Active `[Nontrivial]` non-vacuity and separation witness on `ℝ` (`κ := Fin 2`) equipped with
`TauCeti.Probability.rademacherMeasure`. -/
theorem exists_empiricalProcess_rademacher_witness :
    Nontrivial ℝ ∧
      ∃ (P : Measure ℝ) (ℱ₀ ℱ₁ : Set (ℝ → ℝ)) (x : Fin 2 → ℝ),
        IsProbabilityMeasure P ∧
        (∀ y : Fin 2 → ℝ, empiricalSupDiscrepancy P ℱ₀ y = 0) ∧
        ℱ₁.Countable ∧ (∀ f ∈ ℱ₁, Measurable f) ∧
        0 < empiricalSupDiscrepancy P ℱ₁ x ∧
        0 < Var[fun y : Fin 2 → ℝ ↦ empiricalProcessOfFintype P y (id : ℝ → ℝ);
          Measure.pi (fun _ : Fin 2 ↦ P)] := by
  refine ⟨inferInstance, TauCeti.Probability.rademacherMeasure, {(0 : ℝ → ℝ)},
    {(id : ℝ → ℝ), fun u : ℝ ↦ -u}, fun _ ↦ 1, inferInstance,
    fun y ↦ empiricalSupDiscrepancy_singleton_zero_rademacherMeasure y,
    (Set.finite_insert.mpr (Set.finite_singleton _)).countable, fun f hf ↦ ?_, ?_, ?_⟩
  · rcases Set.mem_insert_iff.mp hf with rfl | hf'
    · exact measurable_id
    · exact Set.mem_singleton_iff.mp hf' ▸ measurable_neg
  · rw [empiricalSupDiscrepancy_pair_id_neg_rademacherMeasure]; exact zero_lt_one
  · rw [variance_empiricalProcessOfFintype_id_rademacherMeasure]; exact zero_lt_one
end Witnesses
end ProbabilityTheory
