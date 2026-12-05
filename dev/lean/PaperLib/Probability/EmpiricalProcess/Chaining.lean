module

public import PaperLib.Probability.EmpiricalProcess.Symmetrization
public import Mathlib.Topology.MetricSpace.CoveringNumbers

import PaperLib.Statistics.HighDimensional.SubgaussianProcess

/-!
# Sub-Gaussian Increment Processes and Dudley's Metric Entropy Integral

Kolmogorov--Dudley multiscale dyadic chaining for sub-Gaussian increment processes on pseudometric
spaces, the empirical $L^2(\hat{P}_x)$ pseudometric, sub-Gaussianity of normalized empirical
Rademacher processes, continuous Dudley metric entropy integral bounds, and empirical Rademacher
chaining inequalities.

## Main declarations

- `ProbabilityTheory.IsSubgaussianIncrementProcess`, `ProbabilityTheory.empiricalL2Dist`,
  `ProbabilityTheory.EmpiricalL2`, `ProbabilityTheory.toEmpiricalL2`,
  `ProbabilityTheory.dudleyEntropyIntegral`, `ProbabilityTheory.absDudleyEntropyIntegral`:
  sub-Gaussian increment processes, empirical quadratic pseudometric, and Dudley entropy integrals.
- `ProbabilityTheory.normalizedRademacherProcess`,
  `ProbabilityTheory.isSubgaussianIncrementProcess_normalizedRademacherProcess`: normalized
  empirical Rademacher process and its $1$-sub-Gaussian increment property on `EmpiricalL2 x`.
- `ProbabilityTheory.IsSubgaussianIncrementProcess.integral_sup'_sub_le_dyadicSum`,
  `ProbabilityTheory.IsSubgaussianIncrementProcess.integral_sup'_abs_sub_le_dyadicSum`,
  `ProbabilityTheory.IsSubgaussianIncrementProcess.integral_sup'_sub_le_dudleyEntropyIntegral`,
  and `IsSubgaussianIncrementProcess.integral_sup'_abs_sub_le_absDudleyEntropyIntegral`:
  finite-depth dyadic chaining and continuous Dudley metric entropy integral bounds.
- `ProbabilityTheory.pi_rademacherMeasure_eq_sum_dirac`,
  `ProbabilityTheory.integral_pi_rademacherMeasure_eq_expect`,
  `ProbabilityTheory.expect_sup'_rademacher_le_dudleyEntropyIntegral`,
  `ProbabilityTheory.expect_sup'_abs_rademacher_le_absDudleyEntropyIntegral`,
  `ProbabilityTheory.exists_nontrivial_subgaussianIncrementProcess_separation`: sign-cube bridge,
  empirical Rademacher chaining bounds, and `[Nontrivial]` separation witnesses.
-/

@[expose] public section
noncomputable section

open MeasureTheory Set
open scoped BigOperators ENNReal NNReal ProbabilityTheory

namespace ProbabilityTheory

/-! ### 1. Sub-Gaussian Increment Processes, Empirical $L^2$ Pseudometric, and Dudley Entropy -/

section SubgaussianIncrementDefs
variable {T Ω : Type*} [PseudoMetricSpace T] [MeasurableSpace Ω]
/-- Measurable process $(X_t)_{t \in T}$ with $(\sigma\,d(t, s))^2$-sub-Gaussian increments. -/
def IsSubgaussianIncrementProcess (X : T → Ω → ℝ) (σ : ℝ≥0) (μ : Measure Ω) : Prop :=
  (∀ t, Measurable (X t)) ∧
    ∀ t s : T, HasSubgaussianMGF (fun ω ↦ X t ω - X s ω) ((σ * nndist t s) ^ 2) μ
/-- Definitional expansion of `IsSubgaussianIncrementProcess`. -/
lemma isSubgaussianIncrementProcess_def (X : T → Ω → ℝ) (σ : ℝ≥0) (μ : Measure Ω) :
    IsSubgaussianIncrementProcess X σ μ = ((∀ t, Measurable (X t)) ∧
      ∀ t s : T, HasSubgaussianMGF (fun ω ↦ X t ω - X s ω) ((σ * nndist t s) ^ 2) μ) := rfl
/-- Characterization of `IsSubgaussianIncrementProcess` via `HasSubgaussianMGF`. -/
@[simp, grind =] theorem isSubgaussianIncrementProcess_iff {X : T → Ω → ℝ} {σ : ℝ≥0}
    {μ : Measure Ω} : IsSubgaussianIncrementProcess X σ μ ↔ (∀ t, Measurable (X t)) ∧
      ∀ t s : T, HasSubgaussianMGF (fun ω ↦ X t ω - X s ω) ((σ * nndist t s) ^ 2) μ := Iff.rfl
/-- Explicit moment-generating function characterization of `IsSubgaussianIncrementProcess`. -/
theorem isSubgaussianIncrementProcess_iff_mgf {X : T → Ω → ℝ} {σ : ℝ≥0} {μ : Measure Ω} :
    IsSubgaussianIncrementProcess X σ μ ↔ (∀ t, Measurable (X t)) ∧
      ∀ t s : T, ∀ lam : ℝ, Integrable (fun ω ↦ Real.exp (lam * (X t ω - X s ω))) μ ∧
        ∫ ω, Real.exp (lam * (X t ω - X s ω)) ∂μ ≤
          Real.exp (lam ^ 2 * (σ : ℝ) ^ 2 * dist t s ^ 2 / 2) := by
  rw [isSubgaussianIncrementProcess_iff]; refine and_congr_right' (forall₂_congr fun t s ↦ ?_)
  have hexp : ∀ lam : ℝ, (((σ * nndist t s) ^ 2 : ℝ≥0) : ℝ) * lam ^ 2 / 2 =
      lam ^ 2 * (σ : ℝ) ^ 2 * dist t s ^ 2 / 2 := fun lam ↦ by push_cast; ring
  exact ⟨fun h l ↦ ⟨h.integrable_exp_mul l, (h.mgf_le l).trans_eq (congrArg Real.exp (hexp l))⟩,
    fun h ↦ ⟨fun l ↦ (h l).1, fun l ↦ ((h l).2).trans_eq (congrArg Real.exp (hexp l).symm)⟩⟩
end SubgaussianIncrementDefs
section EmpiricalL2
variable {α κ : Type*}
/-- Empirical $L^2(\hat{P}_x)$ pseudometric $\sqrt{\hat{P}_x((f - g)^2)}$ ($0$ if empty). -/
def empiricalL2Dist [Fintype κ] (x : κ → α) (f g : α → ℝ) : ℝ :=
  √(empiricalExpectation x (fun a ↦ (f a - g a) ^ 2))
/-- Definitional expansion of `empiricalL2Dist`. -/
lemma empiricalL2Dist_def [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    empiricalL2Dist x f g = √(empiricalExpectation x (fun a ↦ (f a - g a) ^ 2)) := rfl
/-- Nonnegativity of `empiricalL2Dist`. -/
theorem empiricalL2Dist_nonneg [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    0 ≤ empiricalL2Dist x f g := Real.sqrt_nonneg _
/-- Squaring `empiricalL2Dist x f g` recovers the empirical mean squared difference. -/
theorem empiricalL2Dist_sq [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    empiricalL2Dist x f g ^ 2 = empiricalExpectation x (fun a ↦ (f a - g a) ^ 2) :=
  Real.sq_sqrt (by simpa only [empiricalExpectation_zero] using
    empiricalExpectation_mono (x := x) (f := (0 : α → ℝ)) fun i ↦ sq_nonneg (f (x i) - g (x i)))
/-- Self-distance vanishes under `empiricalL2Dist`. -/
@[simp, grind =] theorem empiricalL2Dist_self [Fintype κ] (x : κ → α) (f : α → ℝ) :
    empiricalL2Dist x f f = 0 := by
  rw [empiricalL2Dist_def, show (fun a ↦ (f a - f a) ^ 2) = (0 : α → ℝ) by ext; simp,
    empiricalExpectation_zero, Real.sqrt_zero]
/-- Symmetry of `empiricalL2Dist`. -/
theorem empiricalL2Dist_comm [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    empiricalL2Dist x f g = empiricalL2Dist x g f := by
  rw [empiricalL2Dist_def, empiricalL2Dist_def]; congr 2; ext a; ring
/-- On an empty index type $\kappa$, `empiricalL2Dist` vanishes identically. -/
@[simp, grind =] theorem empiricalL2Dist_of_isEmpty [Fintype κ] [IsEmpty κ] (x : κ → α)
    (f g : α → ℝ) : empiricalL2Dist x f g = 0 := by simp [empiricalL2Dist_def]
/-- Translation invariance of `empiricalL2Dist` under addition. -/
@[simp] theorem empiricalL2Dist_translate [Fintype κ] (x : κ → α) (f g h : α → ℝ) :
    empiricalL2Dist x (f + h) (g + h) = empiricalL2Dist x f g := by
  rw [empiricalL2Dist_def, empiricalL2Dist_def]; congr 2; ext a; simp
/-- Translation invariance of `empiricalL2Dist` under subtraction. -/
@[simp] theorem empiricalL2Dist_sub_right [Fintype κ] (x : κ → α) (f g h : α → ℝ) :
    empiricalL2Dist x (f - h) (g - h) = empiricalL2Dist x f g := by
  rw [empiricalL2Dist_def, empiricalL2Dist_def]; congr 2; ext a; simp [sub_sub_sub_cancel_right]
/-- Positive homogeneity of `empiricalL2Dist` under scalar multiplication. -/
theorem empiricalL2Dist_const_smul [Fintype κ] (x : κ → α) (c : ℝ) (f g : α → ℝ) :
    empiricalL2Dist x (c • f) (c • g) = |c| * empiricalL2Dist x f g := by
  rw [empiricalL2Dist_def, empiricalL2Dist_def,
    show (fun a ↦ ((c • f) a - (c • g) a) ^ 2) = fun a ↦ c ^ 2 * (f a - g a) ^ 2 by
      ext a; simp [Pi.smul_apply, smul_eq_mul]; ring,
    empiricalExpectation_const_mul, Real.sqrt_mul (sq_nonneg c), Real.sqrt_sq_eq_abs]
private def empiricalL2Embed [Fintype κ] (x : κ → α) (f : α → ℝ) : EuclideanSpace ℝ κ :=
  WithLp.toLp 2 (fun i : κ ↦ (√(Fintype.card κ : ℝ))⁻¹ * f (x i))
private lemma norm_empiricalL2Embed_sub [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    ‖empiricalL2Embed x f - empiricalL2Embed x g‖ = empiricalL2Dist x f g := by
  rw [EuclideanSpace.norm_eq, empiricalL2Dist_def, empiricalExpectation_def]
  by_cases hκ : Nonempty κ
  · have hpos : (0 : ℝ) < Fintype.card κ := mod_cast Fintype.card_pos
    congr 1; rw [Finset.mul_sum]; refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [Real.norm_eq_abs, sq_abs]
    change ((√(Fintype.card κ : ℝ))⁻¹ * f (x i) - (√(Fintype.card κ : ℝ))⁻¹ * g (x i)) ^ 2 = _
    rw [← mul_sub, mul_pow, inv_pow, Real.sq_sqrt hpos.le]
  · have : IsEmpty κ := not_nonempty_iff.mp hκ; simp
/-- Triangle inequality for `empiricalL2Dist`. -/
theorem empiricalL2Dist_triangle [Fintype κ] (x : κ → α) (f g h : α → ℝ) :
    empiricalL2Dist x f h ≤ empiricalL2Dist x f g + empiricalL2Dist x g h := by
  rw [← norm_empiricalL2Embed_sub, ← norm_empiricalL2Embed_sub, ← norm_empiricalL2Embed_sub]
  exact norm_sub_le_norm_sub_add_norm_sub _ (empiricalL2Embed x g) _
/-- Type synonym for $\alpha \to \mathbb{R}$ with the empirical $L^2(\hat{P}_x)$ pseudometric. -/
@[nolint unusedArguments]
def EmpiricalL2 (_ : κ → α) : Type _ := α → ℝ
/-- Canonical equivalence between $\alpha \to \mathbb{R}$ and `EmpiricalL2 x`. -/
def toEmpiricalL2 (x : κ → α) : (α → ℝ) ≃ EmpiricalL2 x := Equiv.refl _
/-- Forward evaluation of `toEmpiricalL2`. -/
lemma toEmpiricalL2_apply (x : κ → α) (f : α → ℝ) : toEmpiricalL2 x f = f := rfl
/-- Inverse evaluation of `toEmpiricalL2`. -/
lemma toEmpiricalL2_symm_apply (x : κ → α) (u : EmpiricalL2 x) : (toEmpiricalL2 x).symm u = u := rfl
/-- Pointwise additive commutative group structure on `EmpiricalL2 x`. -/
instance instAddCommGroupEmpiricalL2 (x : κ → α) : AddCommGroup (EmpiricalL2 x) :=
  inferInstanceAs (AddCommGroup (α → ℝ))
/-- Pointwise real vector space structure on `EmpiricalL2 x`. -/
instance instModuleRealEmpiricalL2 (x : κ → α) : Module ℝ (EmpiricalL2 x) :=
  inferInstanceAs (Module ℝ (α → ℝ))
/-- `toEmpiricalL2 x` maps `0` to `0`. -/
@[simp] theorem toEmpiricalL2_zero (x : κ → α) : toEmpiricalL2 x 0 = 0 := rfl
/-- `toEmpiricalL2 x` preserves addition. -/
@[simp] theorem toEmpiricalL2_add (x : κ → α) (f g : α → ℝ) :
    toEmpiricalL2 x (f + g) = toEmpiricalL2 x f + toEmpiricalL2 x g := rfl
/-- `toEmpiricalL2 x` preserves negation. -/
@[simp] theorem toEmpiricalL2_neg (x : κ → α) (f : α → ℝ) :
    toEmpiricalL2 x (-f) = -toEmpiricalL2 x f := rfl
/-- `toEmpiricalL2 x` preserves subtraction. -/
@[simp] theorem toEmpiricalL2_sub (x : κ → α) (f g : α → ℝ) :
    toEmpiricalL2 x (f - g) = toEmpiricalL2 x f - toEmpiricalL2 x g := rfl
/-- `toEmpiricalL2 x` preserves real scalar multiplication. -/
@[simp] theorem toEmpiricalL2_smul (x : κ → α) (c : ℝ) (f : α → ℝ) :
    toEmpiricalL2 x (c • f) = c • toEmpiricalL2 x f := rfl
/-- `(toEmpiricalL2 x).symm` maps `0` to `0`. -/
@[simp] theorem toEmpiricalL2_symm_zero (x : κ → α) : (toEmpiricalL2 x).symm 0 = 0 := rfl
/-- `(toEmpiricalL2 x).symm` preserves addition. -/
@[simp] theorem toEmpiricalL2_symm_add (x : κ → α) (u v : EmpiricalL2 x) :
    (toEmpiricalL2 x).symm (u + v) = (toEmpiricalL2 x).symm u + (toEmpiricalL2 x).symm v := rfl
/-- `(toEmpiricalL2 x).symm` preserves negation. -/
@[simp] theorem toEmpiricalL2_symm_neg (x : κ → α) (u : EmpiricalL2 x) :
    (toEmpiricalL2 x).symm (-u) = -(toEmpiricalL2 x).symm u := rfl
/-- `(toEmpiricalL2 x).symm` preserves subtraction. -/
@[simp] theorem toEmpiricalL2_symm_sub (x : κ → α) (u v : EmpiricalL2 x) :
    (toEmpiricalL2 x).symm (u - v) = (toEmpiricalL2 x).symm u - (toEmpiricalL2 x).symm v := rfl
/-- `(toEmpiricalL2 x).symm` preserves real scalar multiplication. -/
@[simp] theorem toEmpiricalL2_symm_smul (x : κ → α) (c : ℝ) (u : EmpiricalL2 x) :
    (toEmpiricalL2 x).symm (c • u) = c • (toEmpiricalL2 x).symm u := rfl
/-- Empirical $L^2(\hat{P}_x)$ pseudometric space structure on `EmpiricalL2 x`. -/
instance instPseudoMetricSpaceEmpiricalL2 [Fintype κ] (x : κ → α) :
    PseudoMetricSpace (EmpiricalL2 x) where
  dist u v := empiricalL2Dist x ((toEmpiricalL2 x).symm u) ((toEmpiricalL2 x).symm v)
  dist_self u := empiricalL2Dist_self x ((toEmpiricalL2 x).symm u)
  dist_comm u v := empiricalL2Dist_comm x ((toEmpiricalL2 x).symm u) ((toEmpiricalL2 x).symm v)
  dist_triangle u v w := empiricalL2Dist_triangle x ((toEmpiricalL2 x).symm u)
    ((toEmpiricalL2 x).symm v) ((toEmpiricalL2 x).symm w)
/-- Distance on `EmpiricalL2 x` equals `empiricalL2Dist`. -/
@[simp, grind =] theorem dist_toEmpiricalL2 [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    dist (toEmpiricalL2 x f) (toEmpiricalL2 x g) = empiricalL2Dist x f g := rfl
/-- Nonnegative distance on `EmpiricalL2 x` coerces to `empiricalL2Dist`. -/
@[simp] theorem nndist_toEmpiricalL2 [Fintype κ] (x : κ → α) (f g : α → ℝ) :
    (nndist (toEmpiricalL2 x f) (toEmpiricalL2 x g) : ℝ) = empiricalL2Dist x f g :=
  coe_nndist (toEmpiricalL2 x f) (toEmpiricalL2 x g)
end EmpiricalL2
section DudleyEntropyIntegral
variable {T T' : Type*} [PseudoMetricSpace T] [PseudoMetricSpace T']
/-- One-sided Dudley entropy integral $\int_{(0, D]} \sqrt{\log N(\varepsilon, S, d)}$. -/
def dudleyEntropyIntegral (D : ℝ) (S : Set T) : ℝ :=
  ∫ ε in Set.Ioc 0 D, √(Real.log ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ))
/-- Definitional expansion of `dudleyEntropyIntegral`. -/
lemma dudleyEntropyIntegral_def (D : ℝ) (S : Set T) : dudleyEntropyIntegral D S =
    ∫ ε in Set.Ioc 0 D, √(Real.log ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ)) := rfl
/-- Two-sided Dudley entropy integral $\int_{(0, D]} \sqrt{\log(2 N(\varepsilon, S, d))}$. -/
def absDudleyEntropyIntegral (D : ℝ) (S : Set T) : ℝ :=
  ∫ ε in Set.Ioc 0 D, √(Real.log (2 * ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ)))
/-- Definitional expansion of `absDudleyEntropyIntegral`. -/
lemma absDudleyEntropyIntegral_def (D : ℝ) (S : Set T) : absDudleyEntropyIntegral D S =
    ∫ ε in Set.Ioc 0 D,
      √(Real.log (2 * ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ))) := rfl
/-- `dudleyEntropyIntegral` of the empty set is zero. -/
@[simp, grind =] theorem dudleyEntropyIntegral_empty (D : ℝ) :
    dudleyEntropyIntegral D (∅ : Set T) = 0 := by simp [dudleyEntropyIntegral_def]
/-- `absDudleyEntropyIntegral` of the empty set is zero. -/
@[simp, grind =] theorem absDudleyEntropyIntegral_empty (D : ℝ) :
    absDudleyEntropyIntegral D (∅ : Set T) = 0 := by simp [absDudleyEntropyIntegral_def]
/-- `dudleyEntropyIntegral D S` vanishes when $D \le 0$. -/
@[simp] theorem dudleyEntropyIntegral_of_nonpos {D : ℝ} (hD : D ≤ 0) (S : Set T) :
    dudleyEntropyIntegral D S = 0 := by
  rw [dudleyEntropyIntegral_def, Set.Ioc_eq_empty (not_lt.mpr hD), Measure.restrict_empty,
    integral_zero_measure]
/-- `absDudleyEntropyIntegral D S` vanishes when $D \le 0$. -/
@[simp] theorem absDudleyEntropyIntegral_of_nonpos {D : ℝ} (hD : D ≤ 0) (S : Set T) :
    absDudleyEntropyIntegral D S = 0 := by
  rw [absDudleyEntropyIntegral_def, Set.Ioc_eq_empty (not_lt.mpr hD), Measure.restrict_empty,
    integral_zero_measure]
/-- `dudleyEntropyIntegral D S` is unconditionally nonnegative. -/
theorem dudleyEntropyIntegral_nonneg (D : ℝ) (S : Set T) : 0 ≤ dudleyEntropyIntegral D S :=
  integral_nonneg fun _ ↦ Real.sqrt_nonneg _
/-- `absDudleyEntropyIntegral D S` is unconditionally nonnegative. -/
theorem absDudleyEntropyIntegral_nonneg (D : ℝ) (S : Set T) : 0 ≤ absDudleyEntropyIntegral D S :=
  integral_nonneg fun _ ↦ Real.sqrt_nonneg _
/-- For $D \ge 0$, `dudleyEntropyIntegral D S` coincides with the oriented interval integral. -/
theorem dudleyEntropyIntegral_eq_intervalIntegral {D : ℝ} (hD : 0 ≤ D) (S : Set T) :
    dudleyEntropyIntegral D S =
      ∫ ε in (0 : ℝ)..D, √(Real.log ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ)) :=
  (intervalIntegral.integral_of_le hD).symm
/-- For $D \ge 0$, `absDudleyEntropyIntegral D S` coincides with the oriented interval integral. -/
theorem absDudleyEntropyIntegral_eq_intervalIntegral {D : ℝ} (hD : 0 ≤ D) (S : Set T) :
    absDudleyEntropyIntegral D S = ∫ ε in (0 : ℝ)..D,
      √(Real.log (2 * ((Metric.coveringNumber (Real.toNNReal ε) S).toNat : ℝ))) :=
  (intervalIntegral.integral_of_le hD).symm
/-- Isometric invariance of `dudleyEntropyIntegral` under an injective isometry on $S$. -/
theorem dudleyEntropyIntegral_image_isometry {φ : T → T'} (hφ : Isometry φ) {S : Set T}
    (hinj : Set.InjOn φ S) (D : ℝ) :
    dudleyEntropyIntegral D (φ '' S) = dudleyEntropyIntegral D S := by
  simp_rw [dudleyEntropyIntegral_def, hφ.coveringNumber_image' hinj]
/-- Isometric invariance of `absDudleyEntropyIntegral` under an injective isometry on $S$. -/
theorem absDudleyEntropyIntegral_image_isometry {φ : T → T'} (hφ : Isometry φ) {S : Set T}
    (hinj : Set.InjOn φ S) (D : ℝ) :
    absDudleyEntropyIntegral D (φ '' S) = absDudleyEntropyIntegral D S := by
  simp_rw [absDudleyEntropyIntegral_def, hφ.coveringNumber_image' hinj]
end DudleyEntropyIntegral
/-! ### 2. Closure Properties and Normalized Empirical Rademacher Processes -/

section ProcessClosure
variable {T Ω : Type*} [PseudoMetricSpace T] [MeasurableSpace Ω] {μ : Measure Ω}
namespace IsSubgaussianIncrementProcess
/-- Coordinate measurability of a sub-Gaussian increment process. -/
theorem measurable {X : T → Ω → ℝ} {σ : ℝ≥0} (hX : IsSubgaussianIncrementProcess X σ μ) (t : T) :
    Measurable (X t) := hX.1 t
/-- Increment sub-Gaussianity of $X_t - X_s$ with variance proxy $(\sigma\,d(t, s))^2$. -/
theorem hasSubgaussianMGF_sub {X : T → Ω → ℝ} {σ : ℝ≥0}
    (hX : IsSubgaussianIncrementProcess X σ μ) (t s : T) :
    HasSubgaussianMGF (fun ω ↦ X t ω - X s ω) ((σ * nndist t s) ^ 2) μ := hX.2 t s
/-- Every increment $X_t - X_s$ of a sub-Gaussian increment process belongs to $L^1(\mu)$. -/
theorem integrable_sub {X : T → Ω → ℝ} {σ : ℝ≥0}
    (hX : IsSubgaussianIncrementProcess X σ μ) (t s : T) :
    Integrable (fun ω ↦ X t ω - X s ω) μ := (hX.hasSubgaussianMGF_sub t s).integrable
/-- Every increment $X_t - X_s$ on a probability space has expectation zero. -/
theorem integral_sub_eq_zero [IsProbabilityMeasure μ] {X : T → Ω → ℝ} {σ : ℝ≥0}
    (hX : IsSubgaussianIncrementProcess X σ μ) (t s : T) :
    ∫ ω, (X t ω - X s ω) ∂μ = 0 := (hX.hasSubgaussianMGF_sub t s).integral_eq_zero
/-- Monotonicity of `IsSubgaussianIncrementProcess` in the constant $\sigma \le \sigma'$. -/
theorem mono {X : T → Ω → ℝ} {σ σ' : ℝ≥0} (hX : IsSubgaussianIncrementProcess X σ μ)
    (hle : σ ≤ σ') : IsSubgaussianIncrementProcess X σ' μ :=
  ⟨hX.measurable, fun t s ↦ (hX.hasSubgaussianMGF_sub t s).mono
    (pow_le_pow_left' (mul_le_mul_of_nonneg_right hle (zero_le : (0 : ℝ≥0) ≤ _)) 2)⟩
/-- Zero process $(0)_{t \in T}$ has sub-Gaussian increments with constant $\sigma = 0$. -/
theorem zero [IsZeroOrProbabilityMeasure μ] : IsSubgaussianIncrementProcess (0 : T → Ω → ℝ) 0 μ :=
  ⟨fun _ ↦ measurable_const, fun _ _ ↦ by simp⟩
/-- Negating a sub-Gaussian increment process preserves its constant $\sigma$. -/
theorem neg {X : T → Ω → ℝ} {σ : ℝ≥0} (hX : IsSubgaussianIncrementProcess X σ μ) :
    IsSubgaussianIncrementProcess (-X) σ μ :=
  ⟨fun t ↦ (hX.measurable t).neg, fun t s ↦ (hX.hasSubgaussianMGF_sub t s).neg.congr
    (ae_of_all _ fun ω ↦ by simp [Pi.neg_apply]; ring)⟩
/-- Scalar multiplication $c \cdot X$ scales the sub-Gaussian increment constant by $|c|$. -/
theorem const_smul {X : T → Ω → ℝ} {σ : ℝ≥0} (hX : IsSubgaussianIncrementProcess X σ μ) (c : ℝ) :
    IsSubgaussianIncrementProcess (c • X) (‖c‖₊ * σ) μ := by
  refine ⟨fun t ↦ measurable_const.mul (hX.measurable t), fun t s ↦ ?_⟩
  have hpar : NNReal.mk (c ^ 2) (sq_nonneg c) * (σ * nndist t s) ^ 2 =
      ((‖c‖₊ * σ) * nndist t s) ^ 2 := NNReal.coe_injective <| by
    push_cast; rw [Real.norm_eq_abs]; linear_combination ((σ : ℝ) * dist t s) ^ 2 * (sq_abs c).symm
  exact (hpar ▸ (hX.hasSubgaussianMGF_sub t s).const_mul c).congr
    (ae_of_all _ fun ω ↦ by simp [Pi.smul_apply, smul_eq_mul, mul_sub])
/-- Increment-independent process sum has constant $\sqrt{\sigma_X^2 + \sigma_Y^2}$. -/
theorem add_of_indepFun {X Y : T → Ω → ℝ} {σX σY : ℝ≥0}
    (hX : IsSubgaussianIncrementProcess X σX μ) (hY : IsSubgaussianIncrementProcess Y σY μ)
    (hindep : ∀ t s : T, (fun ω ↦ X t ω - X s ω) ⟂ᵢ[μ] (fun ω ↦ Y t ω - Y s ω)) :
    IsSubgaussianIncrementProcess (X + Y) (NNReal.sqrt (σX ^ 2 + σY ^ 2)) μ := by
  refine ⟨fun t ↦ (hX.measurable t).add (hY.measurable t), fun t s ↦ ?_⟩
  have hpar : (σX * nndist t s) ^ 2 + (σY * nndist t s) ^ 2 =
      (NNReal.sqrt (σX ^ 2 + σY ^ 2) * nndist t s) ^ 2 := by
    rw [mul_pow, mul_pow, mul_pow, NNReal.sq_sqrt, add_mul]
  exact (hpar ▸ (hX.hasSubgaussianMGF_sub t s).add_of_indepFun
    (hY.hasSubgaussianMGF_sub t s) (hindep t s)).congr
    (ae_of_all _ fun ω ↦ by simp [Pi.add_apply]; ring)
/-- Process-level independence specialization of `IsSubgaussianIncrementProcess.add_of_indepFun`. -/
theorem add_of_indepFun_process {X Y : T → Ω → ℝ} {σX σY : ℝ≥0}
    (hX : IsSubgaussianIncrementProcess X σX μ) (hY : IsSubgaussianIncrementProcess Y σY μ)
    (hindep : (fun ω t ↦ X t ω) ⟂ᵢ[μ] (fun ω t ↦ Y t ω)) :
    IsSubgaussianIncrementProcess (X + Y) (NNReal.sqrt (σX ^ 2 + σY ^ 2)) μ :=
  hX.add_of_indepFun hY fun t s ↦
    hindep.comp ((measurable_pi_apply t).sub (measurable_pi_apply s))
      ((measurable_pi_apply t).sub (measurable_pi_apply s))
end IsSubgaussianIncrementProcess
/-- An index-constant measurable process $X_t = Y$ has sub-Gaussian increments at $\sigma = 0$. -/
theorem isSubgaussianIncrementProcess_const [IsZeroOrProbabilityMeasure μ] {Y : Ω → ℝ}
    (hY : Measurable Y) : IsSubgaussianIncrementProcess (fun _ : T ↦ Y) 0 μ :=
  ⟨fun _ ↦ hY, fun _ _ ↦ by simp⟩
end ProcessClosure
section NormalizedRademacherProcess
variable {α κ : Type*} [Fintype κ]
/-- Normalized Rademacher process $|\kappa|^{-1/2} \sum_i \varepsilon_i f(x_i)$ ($0$ if empty). -/
def normalizedRademacherProcess (x : κ → α) (f : α → ℝ) (ε : κ → ℝ) : ℝ :=
  (√(Fintype.card κ : ℝ))⁻¹ * ∑ i, ε i * f (x i)
/-- Definitional expansion of `normalizedRademacherProcess`. -/
lemma normalizedRademacherProcess_def (x : κ → α) (f : α → ℝ) (ε : κ → ℝ) :
    normalizedRademacherProcess x f ε = (√(Fintype.card κ : ℝ))⁻¹ * ∑ i, ε i * f (x i) := rfl
/-- At the zero function, `normalizedRademacherProcess` vanishes identically. -/
@[simp, grind =] theorem normalizedRademacherProcess_zero (x : κ → α) (ε : κ → ℝ) :
    normalizedRademacherProcess x 0 ε = 0 := by simp [normalizedRademacherProcess_def]
/-- At the zero multiplier vector, `normalizedRademacherProcess` vanishes identically. -/
@[simp, grind =] theorem normalizedRademacherProcess_zero_right (x : κ → α) (f : α → ℝ) :
    normalizedRademacherProcess x f 0 = 0 := by simp [normalizedRademacherProcess_def]
/-- On an empty index type $\kappa$, `normalizedRademacherProcess` vanishes identically. -/
@[simp, grind =] theorem normalizedRademacherProcess_of_isEmpty [IsEmpty κ] (x : κ → α)
    (f : α → ℝ) (ε : κ → ℝ) : normalizedRademacherProcess x f ε = 0 := by
  simp [normalizedRademacherProcess_def]
/-- Additivity of `normalizedRademacherProcess` in $f$. -/
@[simp] theorem normalizedRademacherProcess_add (x : κ → α) (f g : α → ℝ) (ε : κ → ℝ) :
    normalizedRademacherProcess x (f + g) ε =
      normalizedRademacherProcess x f ε + normalizedRademacherProcess x g ε := by
  simp only [normalizedRademacherProcess_def, Pi.add_apply, mul_add, Finset.sum_add_distrib]
/-- Negation equivariance of `normalizedRademacherProcess` in $f$. -/
@[simp] theorem normalizedRademacherProcess_neg (x : κ → α) (f : α → ℝ) (ε : κ → ℝ) :
    normalizedRademacherProcess x (-f) ε = -normalizedRademacherProcess x f ε := by
  simp only [normalizedRademacherProcess_def, Pi.neg_apply, mul_neg, Finset.sum_neg_distrib]
/-- Subtraction linearity of `normalizedRademacherProcess` in $f$. -/
@[simp] theorem normalizedRademacherProcess_sub (x : κ → α) (f g : α → ℝ) (ε : κ → ℝ) :
    normalizedRademacherProcess x (f - g) ε =
      normalizedRademacherProcess x f ε - normalizedRademacherProcess x g ε := by
  simp only [normalizedRademacherProcess_def, Pi.sub_apply, mul_sub, Finset.sum_sub_distrib]
/-- Scalar homogeneity of `normalizedRademacherProcess` in $f$. -/
@[simp] theorem normalizedRademacherProcess_smul (x : κ → α) (c : ℝ) (f : α → ℝ) (ε : κ → ℝ) :
    normalizedRademacherProcess x (c • f) ε = c * normalizedRademacherProcess x f ε := by
  rw [normalizedRademacherProcess_def, normalizedRademacherProcess_def]
  simp only [Pi.smul_apply, smul_eq_mul,
    show ∀ i, ε i * (c * f (x i)) = c * (ε i * f (x i)) from fun _ ↦ by ring, ← Finset.mul_sum]
  ring
/-- Borel measurability of $\varepsilon \mapsto Z_f(\varepsilon)$ on $\mathbb{R}^\kappa$. -/
theorem measurable_normalizedRademacherProcess (x : κ → α) (f : α → ℝ) :
    Measurable (normalizedRademacherProcess x f) :=
  measurable_const.mul (Finset.measurable_sum Finset.univ fun i _ ↦
    (measurable_pi_apply i).mul measurable_const)
/-- The identity under `TauCeti.Probability.rademacherMeasure` is $1$-sub-Gaussian. -/
theorem hasSubgaussianMGF_id_rademacherMeasure :
    HasSubgaussianMGF id 1 TauCeti.Probability.rademacherMeasure := by
  refine hasSubgaussianMGF_of_abs_le_one_of_integral_eq_zero aemeasurable_id ?_
    TauCeti.Probability.integral_id_rademacherMeasure
  filter_upwards [TauCeti.Probability.ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure
    Measure.map_id] with u hu; rcases hu with rfl | rfl <;> norm_num
/-- Normalized empirical Rademacher process on `EmpiricalL2 x` has $1$-sub-Gaussian increments. -/
theorem isSubgaussianIncrementProcess_normalizedRademacherProcess (x : κ → α) :
    IsSubgaussianIncrementProcess
      (fun u : EmpiricalL2 x ↦ normalizedRademacherProcess x ((toEmpiricalL2 x).symm u)) 1
      (Measure.pi fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) := by
  let μ : Measure (κ → ℝ) := Measure.pi fun _ : κ ↦ TauCeti.Probability.rademacherMeasure
  refine ⟨fun u ↦ measurable_normalizedRademacherProcess x ((toEmpiricalL2 x).symm u),
    fun u v ↦ ?_⟩
  have hcoord : ∀ i : κ, HasSubgaussianMGF (fun ε : κ → ℝ ↦ ε i) 1 μ := fun i ↦
    (HasSubgaussianMGF.id_map_iff (measurable_pi_apply i).aemeasurable).mp
      ((measurePreserving_eval (fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) i).map_eq.symm ▸
        hasSubgaussianMGF_id_rademacherMeasure)
  have hindep : iIndepFun (fun (i : κ) (ε : κ → ℝ) ↦ ε i) μ :=
    iIndepFun_pi (μ := fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) fun _ ↦ aemeasurable_id
  let w : EuclideanSpace ℝ κ := empiricalL2Embed x ((toEmpiricalL2 x).symm u) -
    empiricalL2Embed x ((toEmpiricalL2 x).symm v)
  have hw_norm : ‖w‖₊ = nndist u v := NNReal.coe_injective <| by
    rw [coe_nnNorm, coe_nndist, norm_empiricalL2Embed_sub]; rfl
  have hproj := (isSubgaussianVec_euclideanSpace_of_iIndepFun hindep hcoord).hasSubgaussianMGF_inner
    w
  rw [hw_norm, mul_one, ← one_mul (nndist u v)] at hproj
  refine hproj.congr (ae_of_all _ fun ε ↦ ?_)
  simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, w, PiLp.sub_apply,
    empiricalL2Embed, normalizedRademacherProcess_def]
  rw [← mul_sub, ← Finset.sum_sub_distrib, Finset.mul_sum]
  exact Finset.sum_congr rfl fun i _ ↦ by ring
end NormalizedRademacherProcess
/-! ### 3. Multiscale Dyadic Chaining and Dudley's Metric Entropy Integral Bound -/

section DudleyChaining
section EntropyIntegrability
variable {T : Type*} [PseudoMetricSpace T]
private lemma coveringNumber_ne_top_of_finite {A : Set T} (hA : A.Finite) (r : ℝ≥0) :
    Metric.coveringNumber r A ≠ ⊤ :=
  ((Metric.coveringNumber_le_encard_self A).trans_lt (Set.encard_lt_top_iff.mpr hA)).ne
private lemma antitone_coveringNumber_toNat_of_finite {A : Set T} (hA : A.Finite) :
    Antitone (fun ε : ℝ ↦ (Metric.coveringNumber (Real.toNNReal ε) A).toNat) := fun _ _ hle ↦
  ENat.toNat_le_toNat (Metric.coveringNumber_anti (Real.toNNReal_mono hle))
    (coveringNumber_ne_top_of_finite hA _)
private lemma monotone_sqrt_log_c_mul_nat {c : ℕ} (hc : 1 ≤ c) :
    Monotone (fun n : ℕ ↦ √(Real.log ((c : ℝ) * (n : ℝ)))) := fun m n hmn ↦ by
  rcases Nat.eq_zero_or_pos m with rfl | hm
  · simp [Real.sqrt_nonneg]
  · exact Real.sqrt_le_sqrt (Real.log_le_log
      (mul_pos (by exact_mod_cast hc) (by exact_mod_cast hm))
      (mul_le_mul_of_nonneg_left (by exact_mod_cast hmn) (Nat.cast_nonneg c)))
private lemma monotone_sqrt_log_nat : Monotone (fun n : ℕ ↦ √(Real.log (n : ℝ))) := by
  simpa using monotone_sqrt_log_c_mul_nat (c := 1) le_rfl
private lemma monotone_sqrt_log_two_mul_nat :
    Monotone (fun n : ℕ ↦ √(Real.log (2 * (n : ℝ)))) := by
  simpa using monotone_sqrt_log_c_mul_nat (c := 2) (by decide)
private lemma integrableOn_comp_coveringNumber {A : Set T} (hA : A.Finite) {φ : ℕ → ℝ}
    (hφ_mono : Monotone φ) (hφ_nonneg : ∀ n, 0 ≤ φ n) (D : ℝ) :
    IntegrableOn (fun ε : ℝ ↦ φ (Metric.coveringNumber (Real.toNNReal ε) A).toNat)
      (Set.Ioc 0 D) := by
  let g : ℝ → ℝ := fun ε ↦ φ (Metric.coveringNumber (Real.toNNReal ε) A).toNat
  have hanti : Antitone g := hφ_mono.comp_antitone (antitone_coveringNumber_toNat_of_finite hA)
  refine Measure.integrableOn_of_bounded measure_Ioc_lt_top.ne
    hanti.measurable.aestronglyMeasurable (M := g 0) ?_
  rw [ae_restrict_iff' measurableSet_Ioc]
  exact ae_of_all _ fun ε hε ↦ (Real.norm_of_nonneg (hφ_nonneg _)).trans_le (hanti hε.1.le)
/-- Integrability of $\sqrt{\log N(\varepsilon, A, d)}$ on $(0, D]$ for finite $A$. -/
theorem integrableOn_dudleyEntropyIntegrand_of_finite {A : Set T} (hA : A.Finite) (D : ℝ) :
    IntegrableOn (fun ε : ℝ ↦ √(Real.log ((Metric.coveringNumber (Real.toNNReal ε) A).toNat : ℝ)))
      (Set.Ioc 0 D) :=
  integrableOn_comp_coveringNumber hA monotone_sqrt_log_nat (fun _ ↦ Real.sqrt_nonneg _) D
/-- Integrability of $\sqrt{\log(2 N(\varepsilon, A, d))}$ on $(0, D]$ for finite $A$. -/
theorem integrableOn_absDudleyEntropyIntegrand_of_finite {A : Set T} (hA : A.Finite) (D : ℝ) :
    IntegrableOn
      (fun ε : ℝ ↦ √(Real.log (2 * ((Metric.coveringNumber (Real.toNNReal ε) A).toNat : ℝ))))
      (Set.Ioc 0 D) :=
  integrableOn_comp_coveringNumber hA monotone_sqrt_log_two_mul_nat (fun _ ↦ Real.sqrt_nonneg _) D
private lemma exists_finset_internal_cover {S : Finset T} (hS : S.Nonempty) (r : ℝ≥0) :
    ∃ (C : Finset T) (π : T → T), C.Nonempty ∧ C ⊆ S ∧
      C.card = (Metric.coveringNumber r (S : Set T)).toNat ∧
      ∀ t ∈ S, π t ∈ C ∧ dist t (π t) ≤ r := by
  classical
  have htop := coveringNumber_ne_top_of_finite S.finite_toSet r
  let C : Finset T := (Metric.finite_minimalCover (ε := r) (A := (S : Set T))).toFinset
  have hC_coe : (C : Set T) = Metric.minimalCover r (S : Set T) := Set.Finite.coe_toFinset _
  have hcover : Metric.IsCover r (S : Set T) (C : Set T) :=
    hC_coe ▸ Metric.isCover_minimalCover htop
  rcases Finset.coe_nonempty.mp (hcover.nonempty (Finset.coe_nonempty.mpr hS)) with ⟨c₀, hc₀⟩
  have hex : ∀ t : T, ∃ c : T, t ∈ S → c ∈ C ∧ dist t c ≤ r := fun t ↦
    if ht : t ∈ S then
      let ⟨c, hc_mem, htc⟩ := Set.mem_iUnion₂.mp (hcover.subset_iUnion_closedBall ht)
      ⟨c, fun _ ↦ ⟨Finset.mem_coe.mp hc_mem, Metric.mem_closedBall.mp htc⟩⟩
    else ⟨c₀, fun h ↦ False.elim (ht h)⟩
  choose π hπ using hex
  refine ⟨C, π, ⟨c₀, hc₀⟩, Finset.coe_subset.mp (hC_coe.trans_subset Metric.minimalCover_subset),
    ?_, hπ⟩
  have henc := Metric.encard_minimalCover htop
  rw [← hC_coe, Set.encard_coe_eq_coe_finsetCard] at henc
  exact (ENat.toNat_natCast C.card).symm.trans (congrArg ENat.toNat henc)
private lemma dyadic_sum_le_two_mul_setIntegral_Ioc {D : ℝ} (hD : 0 < D) {K : ℕ} {g : ℝ → ℝ}
    (hg_anti : Antitone g) (hg_nonneg : ∀ x, 0 ≤ g x) (hg_int : IntegrableOn g (Set.Ioc 0 D)) :
    (∑ k ∈ Finset.Icc 1 K, (D / 2 ^ k) * g (D / 2 ^ k)) ≤ 2 * ∫ ε in Set.Ioc 0 D, g ε := by
  let I : ℕ → Set ℝ := fun k ↦ Set.Ioc (D / 2 ^ (k + 1)) (D / 2 ^ k)
  have hsub : ∀ k ∈ Finset.Icc 1 K, I k ⊆ Set.Ioc 0 D := fun k hk ε hε ↦ by
    have hpow : (2 : ℝ) ≤ (2 : ℝ) ^ k := by
      simpa using pow_le_pow_right₀ (by norm_num : (1 : ℝ) ≤ 2) (Finset.mem_Icc.mp hk).1
    exact ⟨lt_trans (by positivity) hε.1,
      hε.2.trans ((div_le_div_of_nonneg_left hD.le zero_lt_two hpow).trans (by linarith))⟩
  have hterm : ∀ k ∈ Finset.Icc 1 K, (D / 2 ^ k) * g (D / 2 ^ k) ≤ 2 * ∫ ε in I k, g ε := by
    intro k hk
    have hle_end : D / 2 ^ (k + 1) ≤ D / 2 ^ k := div_le_div_of_nonneg_left hD.le (by positivity)
      (pow_le_pow_right₀ (by norm_num : (1 : ℝ) ≤ 2) (Nat.le_succ k))
    have hconst_le : ∫ _ in I k, g (D / 2 ^ k) ≤ ∫ ε in I k, g ε :=
      setIntegral_mono_on (integrableOn_const (hs := measure_Ioc_lt_top.ne))
        (hg_int.mono_set (hsub k hk)) measurableSet_Ioc fun ε hε ↦ hg_anti hε.2
    rw [setIntegral_const, Real.volume_real_Ioc_of_le hle_end, smul_eq_mul] at hconst_le
    rw [show D / 2 ^ k * g (D / 2 ^ k) =
      2 * ((D / 2 ^ k - D / 2 ^ (k + 1)) * g (D / 2 ^ k)) by rw [pow_succ]; ring]
    exact mul_le_mul_of_nonneg_left hconst_le zero_le_two
  have hdisj : ((Finset.Icc 1 K : Set ℕ)).Pairwise (Function.onFun Disjoint I) := by
    intro k₁ _ k₂ _ hne
    have haux : ∀ m n : ℕ, m < n → Disjoint (I m) (I n) := fun m n hmn ↦
      Set.disjoint_left.mpr fun x hxm hxn ↦ by
        have hbd : D / 2 ^ n ≤ D / 2 ^ (m + 1) := div_le_div_of_nonneg_left hD.le (by positivity)
          (pow_le_pow_right₀ (by norm_num : (1 : ℝ) ≤ 2) (Nat.succ_le_of_lt hmn))
        linarith [hxm.1, hxn.2]
    exact (lt_or_gt_of_ne hne).elim (haux k₁ k₂) fun hgt ↦ (haux k₂ k₁ hgt).symm
  calc (∑ k ∈ Finset.Icc 1 K, (D / 2 ^ k) * g (D / 2 ^ k))
    _ ≤ 2 * ∑ k ∈ Finset.Icc 1 K, ∫ ε in I k, g ε :=
        (Finset.sum_le_sum hterm).trans_eq (Finset.mul_sum _ _ _).symm
    _ = 2 * ∫ ε in ⋃ k ∈ Finset.Icc 1 K, I k, g ε := by
        rw [integral_biUnion_finset (Finset.Icc 1 K) (fun _ _ ↦ measurableSet_Ioc) hdisj
          (fun k hk ↦ hg_int.mono_set (hsub k hk))]
    _ ≤ 2 * ∫ ε in Set.Ioc 0 D, g ε := mul_le_mul_of_nonneg_left
        (setIntegral_mono_set hg_int (ae_of_all _ hg_nonneg)
          (Set.iUnion₂_subset hsub).eventuallySubset) zero_le_two
private lemma telescope_chaining_steps {α' β' : Type*} {K : ℕ} (X : α' → β' → ℝ)
    (π : ℕ → α' → α') (t : α') (ω : β') :
    X t ω - X (π 0 t) ω =
      (∑ k ∈ Finset.Icc 1 K, (X (π k t) ω - X (π (k - 1) t) ω)) + (X t ω - X (π K t) ω) := by
  have hsum : (∑ k ∈ Finset.Icc 1 K, (X (π k t) ω - X (π (k - 1) t) ω)) =
      ∑ j ∈ Finset.range K, (X (π (j + 1) t) ω - X (π j t) ω) :=
    Finset.sum_bij (fun k _ ↦ k - 1)
      (fun k hk ↦ by rw [Finset.mem_Icc] at hk; rw [Finset.mem_range]; omega)
      (fun k₁ hk₁ k₂ hk₂ heq ↦ by rw [Finset.mem_Icc] at hk₁ hk₂; omega)
      (fun j hj ↦ ⟨j + 1, Finset.mem_Icc.mpr ⟨by omega, by rw [Finset.mem_range] at hj; omega⟩,
        by omega⟩)
      (fun k hk ↦ by rw [Finset.mem_Icc] at hk; rw [show k - 1 + 1 = k by omega])
  rw [hsum, Finset.sum_range_sub (fun j ↦ X (π j t) ω) K]; ring
private lemma exists_dyadic_nets {S : Finset T} (hS : S.Nonempty) {t₀ : T} (ht₀ : t₀ ∈ S)
    {D : ℝ} (hD : 0 < D) (hdiam : ∀ s ∈ S, ∀ t ∈ S, dist s t ≤ D) :
    ∃ (P : ℕ → Finset (T × T)) (π : ℕ → T → T),
      (∀ t, π 0 t = t₀) ∧ (∀ k, ∀ t ∈ S, dist t (π k t) ≤ D / 2 ^ k) ∧
      (∀ k, ∀ t ∈ S, (π k t, π (k - 1) t) ∈ P k) ∧
      (∀ k, 1 ≤ k → ∀ p ∈ P k, dist p.1 p.2 ≤ 3 * (D / 2 ^ k)) ∧ (∀ k, (P k).Nonempty) ∧
      (∀ k, 1 ≤ k → (P k).card ≤
        ((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat) ^ 2) := by
  classical
  let r : ℕ → ℝ≥0 := fun k ↦ Real.toNNReal (D / 2 ^ k)
  choose C_pos π_pos _ _ hC_card hπ_pos using
    fun m : ℕ ↦ exists_finset_internal_cover hS (r (m + 1))
  let C : ℕ → Finset T := fun k ↦ Nat.casesOn k {t₀} C_pos
  let π : ℕ → T → T := fun k ↦ Nat.casesOn k (fun _ ↦ t₀) π_pos
  have hπ_mem_dist : ∀ k : ℕ, ∀ t ∈ S, π k t ∈ C k ∧ dist t (π k t) ≤ D / 2 ^ k := by
    intro k t ht; cases k with
    | zero => simpa [C, π] using hdiam t ht t₀ ht₀
    | succ m =>
      obtain ⟨hm, hd⟩ := hπ_pos m t ht
      exact ⟨hm, hd.trans_eq (Real.coe_toNNReal _ (by positivity))⟩
  let P : ℕ → Finset (T × T) := fun k ↦ S.image (fun t ↦ (π k t, π (k - 1) t))
  have hlink : ∀ k, 1 ≤ k → ∀ p ∈ P k, dist p.1 p.2 ≤ 3 * (D / 2 ^ k) := by
    intro k hk1 p hp; obtain ⟨t, ht, rfl⟩ := Finset.mem_image.mp hp
    have hscale : D / 2 ^ (k - 1) = 2 * (D / 2 ^ k) := by
      conv_rhs => rw [(Nat.sub_add_cancel hk1).symm, pow_succ]
      ring
    linarith [dist_triangle_left (π k t) (π (k - 1) t) t,
      (hπ_mem_dist k t ht).2, (hπ_mem_dist (k - 1) t ht).2, hscale]
  refine ⟨P, π, fun _ ↦ rfl, fun k t ht ↦ (hπ_mem_dist k t ht).2,
    fun k t ht ↦ Finset.mem_image_of_mem _ ht, hlink, fun _ ↦ hS.image _, fun k hk1 ↦ ?_⟩
  let Nk : ℕ := (Metric.coveringNumber (r k) (S : Set T)).toNat
  have hNk_pos : 1 ≤ Nk := by
    have hpos : 0 < Metric.coveringNumber (r k) (S : Set T) :=
      Metric.coveringNumber_pos_iff.mpr (Finset.coe_nonempty.mpr hS)
    have htop := coveringNumber_ne_top_of_finite S.finite_toSet (r k)
    exact Nat.succ_le_of_lt (Nat.pos_of_ne_zero fun h0 ↦
      hpos.ne' ((ENat.natCast_toNat htop).symm.trans (by simp [Nk, h0])))
  have hCk_eq : (C k).card = Nk := by cases k with | zero => omega | succ m => exact hC_card m
  have hCprev_le : (C (k - 1)).card ≤ Nk := by
    cases k with
    | zero => omega
    | succ m => cases m with
      | zero => simpa [C] using hNk_pos
      | succ j =>
        rw [show j + 1 + 1 - 1 = j + 1 by omega, hC_card j]
        exact antitone_coveringNumber_toNat_of_finite S.finite_toSet
          (div_le_div_of_nonneg_left hD.le (by positivity)
            (pow_le_pow_right₀ (by norm_num : (1 : ℝ) ≤ 2) (Nat.le_succ (j + 1))))
  have hP_sub : P k ⊆ C k ×ˢ C (k - 1) := fun p hp ↦ by
    obtain ⟨t, ht, rfl⟩ := Finset.mem_image.mp hp
    exact Finset.mem_product.mpr ⟨(hπ_mem_dist k t ht).1, (hπ_mem_dist (k - 1) t ht).1⟩
  exact ((Finset.card_le_card hP_sub).trans_eq
    (by rw [Finset.card_product, hCk_eq])).trans ((Nat.mul_le_mul_left Nk hCprev_le).trans_eq
      (sq Nk).symm)
end EntropyIntegrability
namespace IsSubgaussianIncrementProcess
private lemma hasSubgaussianMGF_sub_of_dist {T Ω : Type*} [PseudoMetricSpace T]
    [MeasurableSpace Ω] {μ : Measure Ω} {X : T → Ω → ℝ} {σ : ℝ≥0}
    (hX : IsSubgaussianIncrementProcess X σ μ) {u v : T} {b : ℝ} (hb : 0 ≤ b) (hd : dist u v ≤ b) :
    HasSubgaussianMGF (fun ω ↦ X u ω - X v ω) ((σ * Real.toNNReal b) ^ 2) μ := by
  have hnnd : nndist u v ≤ Real.toNNReal b := by
    rw [← NNReal.coe_le_coe, coe_nndist, Real.coe_toNNReal b hb]; exact hd
  exact (hX.hasSubgaussianMGF_sub u v).mono
    (pow_le_pow_left' (mul_le_mul_of_nonneg_left hnnd (zero_le : (0 : ℝ≥0) ≤ σ)) 2)
private lemma integral_sup'_le_sum_steps_add_rem {T Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω}
    {S : Finset T} (hS : S.Nonempty) {P : ℕ → Finset (T × T)} (hP_ne : ∀ k, (P k).Nonempty)
    {K : ℕ} {f : T → Ω → ℝ} {step : ℕ → T × T → Ω → ℝ} {rem : T → Ω → ℝ}
    (hf : Integrable (fun ω ↦ S.sup' hS (f · ω)) μ)
    (hstep : ∀ k ∈ Finset.Icc 1 K, Integrable (fun ω ↦ (P k).sup' (hP_ne k) (step k · ω)) μ)
    (hrem : Integrable (fun ω ↦ S.sup' hS (rem · ω)) μ)
    (hpt : ∀ ω, ∀ t ∈ S, f t ω ≤
      (∑ k ∈ Finset.Icc 1 K, (P k).sup' (hP_ne k) (step k · ω)) + rem t ω) :
    ∫ ω, S.sup' hS (f · ω) ∂μ ≤
      (∑ k ∈ Finset.Icc 1 K, ∫ ω, (P k).sup' (hP_ne k) (step k · ω) ∂μ) +
        ∫ ω, S.sup' hS (rem · ω) ∂μ :=
by
  have hsum_int : Integrable (fun ω ↦ ∑ k ∈ Finset.Icc 1 K, (P k).sup' (hP_ne k) (step k · ω)) μ :=
    integrable_finsetSum _ hstep
  refine (integral_mono hf (hsum_int.add hrem) fun ω ↦ ?_).trans_eq
    ((integral_add hsum_int hrem).trans (congrArg (· + _) (integral_finsetSum _ hstep)))
  exact Finset.sup'_le hS _ fun t ht ↦
    (hpt ω t ht).trans (add_le_add_right (Finset.le_sup' (rem · ω) ht) _)
section ChainingBounds
variable {T Ω : Type*} [PseudoMetricSpace T] [MeasurableSpace Ω] {μ : Measure Ω}
  [IsProbabilityMeasure μ] {X : T → Ω → ℝ} {σ : ℝ≥0}
private lemma sqrt_two_mul_proxy_eq {s : ℝ} (hs : 0 ≤ s) {L : ℝ} :
    √(2 * (((σ * Real.toNNReal (3 * s)) ^ 2 : ℝ≥0) : ℝ) * (2 * L)) = 6 * (σ : ℝ) * s * √L := by
  rw [show 2 * (((σ * Real.toNNReal (3 * s)) ^ 2 : ℝ≥0) : ℝ) * (2 * L) =
      (6 * (σ : ℝ) * s) ^ 2 * L by push_cast; rw [Real.coe_toNNReal _ (by positivity)]; ring,
    Real.sqrt_mul (sq_nonneg _), Real.sqrt_sq (by positivity)]
private lemma sqrt_rem_proxy_eq {s : ℝ} (hs : 0 ≤ s) {L : ℝ} :
    √(2 * (((σ * Real.toNNReal s) ^ 2 : ℝ≥0) : ℝ) * L) = (σ : ℝ) * s * √(2 * L) := by
  rw [show 2 * (((σ * Real.toNNReal s) ^ 2 : ℝ≥0) : ℝ) * L =
      ((σ : ℝ) * s) ^ 2 * (2 * L) by push_cast; rw [Real.coe_toNNReal _ hs]; ring,
    Real.sqrt_mul (sq_nonneg _), Real.sqrt_sq (by positivity)]
/-- One-sided dyadic chaining bound at scales $D / 2^k$ ($D > 0$, $K \in \mathbb{N}$). -/
theorem integral_sup'_sub_le_dyadicSum (hX : IsSubgaussianIncrementProcess X σ μ)
    {S : Finset T} (hS : S.Nonempty) {t₀ : T} (ht₀ : t₀ ∈ S) {D : ℝ} (hD : 0 < D)
    (hdiam : ∀ s ∈ S, ∀ t ∈ S, dist s t ≤ D) (K : ℕ) :
    ∫ ω, S.sup' hS (fun t ↦ X t ω - X t₀ ω) ∂μ ≤
      6 * (σ : ℝ) * (∑ k ∈ Finset.Icc 1 K, (D / 2 ^ k) *
        √(Real.log ((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat : ℝ))) +
      (σ : ℝ) * (D / 2 ^ K) * √(2 * Real.log S.card) := by
  obtain ⟨P, π, hπ0, hπ_dist, hπ_mem, hlink, hP_ne, hP_card⟩ := exists_dyadic_nets hS ht₀ hD hdiam
  have hP_subg : ∀ k ∈ Finset.Icc 1 K, ∀ p ∈ P k, HasSubgaussianMGF (fun ω ↦ X p.1 ω - X p.2 ω)
      ((σ * Real.toNNReal (3 * (D / 2 ^ k))) ^ 2) μ := fun k hk p hp ↦
    hX.hasSubgaussianMGF_sub_of_dist (by positivity) (hlink k (Finset.mem_Icc.mp hk).1 p hp)
  have hrem_subg : ∀ t ∈ S, HasSubgaussianMGF (fun ω ↦ X t ω - X (π K t) ω)
      ((σ * Real.toNNReal (D / 2 ^ K)) ^ 2) μ := fun t ht ↦
    hX.hasSubgaussianMGF_sub_of_dist (by positivity) (hπ_dist K t ht)
  have hstep_le : ∀ k ∈ Finset.Icc 1 K,
      ∫ ω, (P k).sup' (hP_ne k) (fun p ↦ X p.1 ω - X p.2 ω) ∂μ ≤ 6 * (σ : ℝ) * (D / 2 ^ k) *
        √(Real.log
          ((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat : ℝ)) := fun k hk ↦
    ((integral_sup'_le_sqrt_of_hasSubgaussianMGF (hP_ne k) (hP_subg k hk)).trans
      (Real.sqrt_le_sqrt (mul_le_mul_of_nonneg_left
        ((Real.log_le_log (by exact_mod_cast (hP_ne k).card_pos)
          (Nat.cast_le.mpr (hP_card k (Finset.mem_Icc.mp hk).1))).trans_eq
          (by push_cast; rw [Real.log_pow]; norm_num)) (by positivity)))).trans_eq
      (sqrt_two_mul_proxy_eq (by positivity))
  refine ((integral_sup'_le_sum_steps_add_rem hS hP_ne
    (integrable_sup'_of_hasSubgaussianMGF hS fun t ht ↦
      hX.hasSubgaussianMGF_sub_of_dist hD.le (hdiam t ht t₀ ht₀))
    (fun k hk ↦ integrable_sup'_of_hasSubgaussianMGF (hP_ne k) (hP_subg k hk))
    (integrable_sup'_of_hasSubgaussianMGF hS hrem_subg) fun ω t ht ↦ ?_).trans
    (add_le_add (Finset.sum_le_sum hstep_le)
      ((integral_sup'_le_sqrt_of_hasSubgaussianMGF hS hrem_subg).trans_eq
        (sqrt_rem_proxy_eq (by positivity))))).trans_eq
    (by simp_rw [mul_assoc, ← Finset.mul_sum])
  rw [← hπ0 t, telescope_chaining_steps X π t ω]
  exact add_le_add_left (Finset.sum_le_sum fun k _ ↦
    Finset.le_sup' (s := P k) (fun p : T × T ↦ X p.1 ω - X p.2 ω) (hπ_mem k t ht)) _
/-- Two-sided dyadic chaining bound at scales $D / 2^k$ ($D > 0$, $K \in \mathbb{N}$). -/
theorem integral_sup'_abs_sub_le_dyadicSum (hX : IsSubgaussianIncrementProcess X σ μ)
    {S : Finset T} (hS : S.Nonempty) {t₀ : T} (ht₀ : t₀ ∈ S) {D : ℝ} (hD : 0 < D)
    (hdiam : ∀ s ∈ S, ∀ t ∈ S, dist s t ≤ D) (K : ℕ) :
    ∫ ω, S.sup' hS (fun t ↦ |X t ω - X t₀ ω|) ∂μ ≤
      6 * (σ : ℝ) * (∑ k ∈ Finset.Icc 1 K, (D / 2 ^ k) *
        √(Real.log (2 *
          ((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat : ℝ)))) +
      (σ : ℝ) * (D / 2 ^ K) * √(2 * Real.log (2 * S.card)) := by
  obtain ⟨P, π, hπ0, hπ_dist, hπ_mem, hlink, hP_ne, hP_card⟩ := exists_dyadic_nets hS ht₀ hD hdiam
  have hP_subg : ∀ k ∈ Finset.Icc 1 K, ∀ p ∈ P k, HasSubgaussianMGF (fun ω ↦ X p.1 ω - X p.2 ω)
      ((σ * Real.toNNReal (3 * (D / 2 ^ k))) ^ 2) μ := fun k hk p hp ↦
    hX.hasSubgaussianMGF_sub_of_dist (by positivity) (hlink k (Finset.mem_Icc.mp hk).1 p hp)
  have hrem_subg : ∀ t ∈ S, HasSubgaussianMGF (fun ω ↦ X t ω - X (π K t) ω)
      ((σ * Real.toNNReal (D / 2 ^ K)) ^ 2) μ := fun t ht ↦
    hX.hasSubgaussianMGF_sub_of_dist (by positivity) (hπ_dist K t ht)
  have hstep_le : ∀ k ∈ Finset.Icc 1 K,
      ∫ ω, (P k).sup' (hP_ne k) (fun p ↦ |X p.1 ω - X p.2 ω|) ∂μ ≤ 6 * (σ : ℝ) * (D / 2 ^ k) *
        √(Real.log (2 *
          ((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat : ℝ))) := by
    intro k hk
    have hcard_r : ((P k).card : ℝ) ≤
        (((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat : ℝ)) ^ 2 := by
      exact_mod_cast hP_card k (Finset.mem_Icc.mp hk).1
    have h2P : 2 * ((P k).card : ℝ) ≤
        (2 * ((Metric.coveringNumber (Real.toNNReal (D / 2 ^ k)) (S : Set T)).toNat : ℝ)) ^ 2 := by
      nlinarith
    exact ((integral_sup'_abs_le_sqrt_of_hasSubgaussianMGF (hP_ne k) (hP_subg k hk)).trans
      (Real.sqrt_le_sqrt (mul_le_mul_of_nonneg_left
        ((Real.log_le_log (by have := (hP_ne k).card_pos; positivity) h2P).trans_eq
          (by rw [Real.log_pow]; norm_num)) (by positivity)))).trans_eq
      (sqrt_two_mul_proxy_eq (by positivity))
  refine ((integral_sup'_le_sum_steps_add_rem hS hP_ne
    (integrable_sup'_abs_of_hasSubgaussianMGF hS fun t ht ↦
      hX.hasSubgaussianMGF_sub_of_dist hD.le (hdiam t ht t₀ ht₀))
    (fun k hk ↦ integrable_sup'_abs_of_hasSubgaussianMGF (hP_ne k) (hP_subg k hk))
    (integrable_sup'_abs_of_hasSubgaussianMGF hS hrem_subg) fun ω t ht ↦ ?_).trans
    (add_le_add (Finset.sum_le_sum hstep_le)
      ((integral_sup'_abs_le_sqrt_of_hasSubgaussianMGF hS hrem_subg).trans_eq
        (sqrt_rem_proxy_eq (by positivity))))).trans_eq
    (by simp_rw [mul_assoc, ← Finset.mul_sum])
  rw [← hπ0 t, telescope_chaining_steps X π t ω]
  exact (abs_add_le _ _).trans (add_le_add_left ((Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum fun k _ ↦
      Finset.le_sup' (s := P k) (fun p : T × T ↦ |X p.1 ω - X p.2 ω|) (hπ_mem k t ht))) _)
private lemma le_of_dyadic_limit {I B C : ℝ}
    (hstep : ∀ K : ℕ, I ≤ B + C * (1 / 2 : ℝ) ^ K) : I ≤ B :=
  ge_of_tendsto (f := fun K : ℕ ↦ B + C * (1 / 2 : ℝ) ^ K)
    (by simpa using tendsto_const_nhds.add ((tendsto_pow_atTop_nhds_zero_of_lt_one
      (r := (1 / 2 : ℝ)) (by norm_num) (by norm_num)).const_mul C))
    (Filter.Eventually.of_forall hstep)
/-- Dudley's one-sided entropy integral bound for finite $S \subseteq T$ of diameter $\le D$. -/
theorem integral_sup'_sub_le_dudleyEntropyIntegral (hX : IsSubgaussianIncrementProcess X σ μ)
    {S : Finset T} (hS : S.Nonempty) {t₀ : T} (ht₀ : t₀ ∈ S) {D : ℝ} (hD : 0 ≤ D)
    (hdiam : ∀ s ∈ S, ∀ t ∈ S, dist s t ≤ D) :
    ∫ ω, S.sup' hS (fun t ↦ X t ω - X t₀ ω) ∂μ ≤
      12 * (σ : ℝ) * dudleyEntropyIntegral D (S : Set T) := by
  rcases eq_or_lt_of_le hD with rfl | hDpos
  · simpa [dudleyEntropyIntegral_of_nonpos le_rfl] using
      integral_sup'_le_sqrt_of_hasSubgaussianMGF hS (c := 0) fun t ht ↦ by
        simpa using hX.hasSubgaussianMGF_sub_of_dist le_rfl (hdiam t ht t₀ ht₀)
  · refine le_of_dyadic_limit (C := (σ : ℝ) * D * √(2 * Real.log S.card)) fun K ↦ ?_
    have hdy := dyadic_sum_le_two_mul_setIntegral_Ioc hDpos
      (g := fun ε ↦ √(Real.log ((Metric.coveringNumber (Real.toNNReal ε) (S : Set T)).toNat : ℝ)))
      (monotone_sqrt_log_nat.comp_antitone (antitone_coveringNumber_toNat_of_finite S.finite_toSet))
      (fun _ ↦ Real.sqrt_nonneg _)
      (integrableOn_dudleyEntropyIntegrand_of_finite S.finite_toSet D) (K := K)
    rw [← dudleyEntropyIntegral_def] at hdy
    refine ((hX.integral_sup'_sub_le_dyadicSum hS ht₀ hDpos hdiam K).trans
      (add_le_add_left (mul_le_mul_of_nonneg_left hdy (by positivity)) _)).trans_eq ?_
    rw [one_div, inv_pow, div_eq_mul_inv]; ring
/-- Dudley's two-sided entropy integral bound for finite $S \subseteq T$ of diameter $\le D$. -/
theorem integral_sup'_abs_sub_le_absDudleyEntropyIntegral
    (hX : IsSubgaussianIncrementProcess X σ μ) {S : Finset T} (hS : S.Nonempty) {t₀ : T}
    (ht₀ : t₀ ∈ S) {D : ℝ} (hD : 0 ≤ D) (hdiam : ∀ s ∈ S, ∀ t ∈ S, dist s t ≤ D) :
    ∫ ω, S.sup' hS (fun t ↦ |X t ω - X t₀ ω|) ∂μ ≤
      12 * (σ : ℝ) * absDudleyEntropyIntegral D (S : Set T) := by
  rcases eq_or_lt_of_le hD with rfl | hDpos
  · simpa [absDudleyEntropyIntegral_of_nonpos le_rfl] using
      integral_sup'_abs_le_sqrt_of_hasSubgaussianMGF hS (c := 0) fun t ht ↦ by
        simpa using hX.hasSubgaussianMGF_sub_of_dist le_rfl (hdiam t ht t₀ ht₀)
  · refine le_of_dyadic_limit (C := (σ : ℝ) * D * √(2 * Real.log (2 * S.card))) fun K ↦ ?_
    have hdy := dyadic_sum_le_two_mul_setIntegral_Ioc hDpos
      (g := fun ε ↦ √(Real.log
        (2 * ((Metric.coveringNumber (Real.toNNReal ε) (S : Set T)).toNat : ℝ))))
      (monotone_sqrt_log_two_mul_nat.comp_antitone
        (antitone_coveringNumber_toNat_of_finite S.finite_toSet))
      (fun _ ↦ Real.sqrt_nonneg _)
      (integrableOn_absDudleyEntropyIntegrand_of_finite S.finite_toSet D) (K := K)
    rw [← absDudleyEntropyIntegral_def] at hdy
    refine ((hX.integral_sup'_abs_sub_le_dyadicSum hS ht₀ hDpos hdiam K).trans
      (add_le_add_left (mul_le_mul_of_nonneg_left hdy (by positivity)) _)).trans_eq ?_
    rw [one_div, inv_pow, div_eq_mul_inv]; ring
end ChainingBounds
end IsSubgaussianIncrementProcess
end DudleyChaining
/-! ### 4. Sign-Cube Expectation Bridge and Empirical Rademacher Chaining -/

section RademacherChaining
variable {α κ : Type*} [Fintype κ]
private lemma sum_units_int {M : Type*} [AddCommMonoid M] (g : ℤˣ → M) :
    (∑ u : ℤˣ, g u) = g (-1) + g 1 := by
  have huniv : (Finset.univ : Finset ℤˣ) = {-1, 1} := by
    ext u; simp only [Finset.mem_univ, Finset.mem_insert, Finset.mem_singleton, true_iff]
    exact (Int.units_eq_one_or u).symm
  rw [huniv, Finset.sum_pair (by decide : (-1 : ℤˣ) ≠ 1)]
/-- Uniform Dirac decomposition of $\mu_{\mathrm{rad}}^{\otimes \kappa}$ over sign vectors. -/
theorem pi_rademacherMeasure_eq_sum_dirac :
    let _ := Classical.decEq κ
    Measure.pi (fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) =
      ∑ ε : κ → ℤˣ,
        ((1 / 2 : ℝ≥0∞) ^ Fintype.card κ) • Measure.dirac (fun i : κ ↦ ((ε i : ℤ) : ℝ)) := by
  intro _
  let signVec : (κ → ℤˣ) → (κ → ℝ) := fun ε i ↦ ((ε i : ℤ) : ℝ)
  let w : ℝ≥0∞ := (1 / 2 : ℝ≥0∞) ^ Fintype.card κ
  refine Measure.pi_eq fun s hs ↦ ?_
  have hind : ∀ ε : κ → ℤˣ, (Set.univ.pi s).indicator (1 : (κ → ℝ) → ℝ≥0∞) (signVec ε) =
      ∏ i : κ, (s i).indicator (1 : ℝ → ℝ≥0∞) (((ε i : ℤ) : ℝ)) := fun ε ↦ by
    by_cases hmem : signVec ε ∈ Set.univ.pi s
    · rw [Set.indicator_of_mem hmem, Pi.one_apply]
      exact (Finset.prod_eq_one fun i _ ↦ by
        rw [Set.indicator_of_mem (hmem i (Set.mem_univ i)), Pi.one_apply]).symm
    · rw [Set.indicator_of_notMem hmem]
      have hnot : ∃ i : κ, signVec ε i ∉ s i := by by_contra! hall; exact hmem fun i _ ↦ hall i
      obtain ⟨i₀, hi₀⟩ := hnot
      exact (Finset.prod_eq_zero (Finset.mem_univ i₀)
        (Set.indicator_of_notMem hi₀ (1 : ℝ → ℝ≥0∞))).symm
  have h1 : ∀ i : κ, TauCeti.Probability.rademacherMeasure (s i) =
      (1 / 2 : ℝ≥0∞) * ∑ u : ℤˣ, (s i).indicator (1 : ℝ → ℝ≥0∞) ((u : ℤ) : ℝ) := fun i ↦ by
    rw [TauCeti.Probability.rademacherMeasure_eq, add_apply, smul_apply, smul_apply,
      Measure.dirac_apply' _ (hs i), Measure.dirac_apply' _ (hs i), sum_units_int, mul_add]
    simp [ENNReal.smul_def]
  calc (∑ ε : κ → ℤˣ, w • Measure.dirac (signVec ε)) (Set.univ.pi s)
    _ = w * ∑ ε : κ → ℤˣ, ∏ i : κ, (s i).indicator 1 (((ε i : ℤ) : ℝ)) := by
        rw [sum_apply, Finset.mul_sum]; refine Finset.sum_congr rfl fun ε _ ↦ ?_
        rw [smul_apply, smul_eq_mul, Measure.dirac_apply' _ (MeasurableSet.univ_pi hs), hind]
    _ = (∏ _i : κ, (1 / 2 : ℝ≥0∞)) * ∏ i : κ, ∑ u : ℤˣ, (s i).indicator 1 ((u : ℤ) : ℝ) := by
        rw [← Fintype.prod_sum (fun (i : κ) (u : ℤˣ) ↦
          (s i).indicator (1 : ℝ → ℝ≥0∞) ((u : ℤ) : ℝ)), Finset.prod_const, Finset.card_univ]
    _ = ∏ i : κ, TauCeti.Probability.rademacherMeasure (s i) := by
        rw [← Finset.prod_mul_distrib]; exact Finset.prod_congr rfl fun i _ ↦ (h1 i).symm
/-- Product Rademacher integral equals uniform expectation over $\kappa \to \mathbb{Z}^\times$. -/
theorem integral_pi_rademacherMeasure_eq_expect (Φ : (κ → ℝ) → ℝ) :
    let _ := Classical.decEq κ
    ∫ ω, Φ ω ∂Measure.pi (fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) =
      𝔼 ε : κ → ℤˣ, Φ (fun i ↦ ((ε i : ℤ) : ℝ)) := by
  intro _; have : Countable κ := Finite.to_countable
  have hpi := pi_rademacherMeasure_eq_sum_dirac (κ := κ)
  dsimp only at hpi; rw [hpi, integral_finsetSum_measure fun ε _ ↦
    (integrable_dirac (a := fun i : κ ↦ ((ε i : ℤ) : ℝ)) (by simp [eNorm_lt_top])).smul_measure
      (ENNReal.pow_ne_top (by norm_num))]
  have hdirac : ∀ ε : κ → ℤˣ, ∫ ω, Φ ω ∂(((1 / 2 : ℝ≥0∞) ^ Fintype.card κ) •
      Measure.dirac (fun i : κ ↦ ((ε i : ℤ) : ℝ))) =
      (2 : ℝ)⁻¹ ^ Fintype.card κ * Φ (fun i ↦ ((ε i : ℤ) : ℝ)) := fun ε ↦ by
    rw [integral_smul_measure, integral_dirac, smul_eq_mul]; congr 1
    simp only [one_div, ENNReal.toReal_pow, ENNReal.toReal_inv, ENNReal.toReal_ofNat]
  simp_rw [hdirac, ← Finset.mul_sum, Fintype.expect_eq_sum_div_card]
  rw [Fintype.card_fun, show Fintype.card ℤˣ = 2 from rfl, Nat.cast_pow, Nat.cast_ofNat,
    div_eq_inv_mul, inv_pow]
private lemma card_inv_mul_sum_eq_inv_sqrt_mul_rademacher [Nonempty κ] (x : κ → α)
    (f : α → ℝ) (ε : κ → ℤˣ) :
    ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i) =
      (√(Fintype.card κ : ℝ))⁻¹ *
        normalizedRademacherProcess x f (fun i ↦ ((ε i : ℤ) : ℝ)) := by
  have hpos : (0 : ℝ) < Fintype.card κ := mod_cast Fintype.card_pos
  rw [show ((Fintype.card κ : ℕ) : ℝ)⁻¹ =
      (√(Fintype.card κ : ℝ))⁻¹ * (√(Fintype.card κ : ℝ))⁻¹ by
    rw [← mul_inv, Real.mul_self_sqrt hpos.le], mul_assoc, ← normalizedRademacherProcess_def]
/-- Empirical Rademacher chaining bound for nonempty finite $\mathcal{F}$ of diameter $\le D$. -/
theorem expect_sup'_rademacher_le_dudleyEntropyIntegral [Nonempty κ] (x : κ → α)
    {ℱ : Finset (α → ℝ)} (hℱ : ℱ.Nonempty) {D : ℝ} (hD : 0 ≤ D)
    (hdiam : ∀ f ∈ ℱ, ∀ g ∈ ℱ, empiricalL2Dist x f g ≤ D) :
    let _ := Classical.decEq κ
    𝔼 ε : κ → ℤˣ,
        ℱ.sup' hℱ (fun f ↦ ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i)) ≤
      12 / √(Fintype.card κ : ℝ) *
        dudleyEntropyIntegral D (toEmpiricalL2 x '' (ℱ : Set (α → ℝ))) := by
  intro _
  let Z : EmpiricalL2 x → (κ → ℝ) → ℝ :=
    fun u ↦ normalizedRademacherProcess x ((toEmpiricalL2 x).symm u)
  have hZ : IsSubgaussianIncrementProcess Z 1
      (Measure.pi fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) :=
    isSubgaussianIncrementProcess_normalizedRademacherProcess x
  let S : Finset (EmpiricalL2 x) := ℱ.map (toEmpiricalL2 x).toEmbedding
  have hS : S.Nonempty := hℱ.map
  rcases hℱ with ⟨f₀, hf₀⟩; have hℱ' : ℱ.Nonempty := ⟨f₀, hf₀⟩
  let u₀ : EmpiricalL2 x := toEmpiricalL2 x f₀
  have hdud := hZ.integral_sup'_sub_le_dudleyEntropyIntegral hS
    (show u₀ ∈ S from Finset.mem_map.mpr ⟨f₀, hf₀, rfl⟩) hD fun u hu v hv ↦ by
      obtain ⟨f, hf, rfl⟩ := Finset.mem_map.mp hu; obtain ⟨g, hg, rfl⟩ := Finset.mem_map.mp hv
      exact hdiam f hf g hg
  have hbr := integral_pi_rademacherMeasure_eq_expect (κ := κ)
    (fun ω ↦ S.sup' hS (fun u ↦ Z u ω - Z u₀ ω))
  dsimp only at hbr; rw [NNReal.coe_one, mul_one, show (S : Set (EmpiricalL2 x)) =
    toEmpiricalL2 x '' (ℱ : Set (α → ℝ)) by simp [S], hbr] at hdud
  have hmean0 : 𝔼 ε : κ → ℤˣ, Z u₀ (fun i ↦ ((ε i : ℤ) : ℝ)) = 0 := by
    have hbr0 := integral_pi_rademacherMeasure_eq_expect (κ := κ) (Z u₀)
    dsimp only at hbr0; rw [← hbr0]; simpa [Z] using hZ.integral_sub_eq_zero u₀ 0
  have hsup_shift : ∀ ε : κ → ℤˣ,
      S.sup' hS (fun u ↦ Z u (fun i ↦ ((ε i : ℤ) : ℝ)) - Z u₀ (fun i ↦ ((ε i : ℤ) : ℝ))) =
        ℱ.sup' hℱ' (fun f ↦ normalizedRademacherProcess x f (fun i ↦ ((ε i : ℤ) : ℝ))) -
          Z u₀ (fun i ↦ ((ε i : ℤ) : ℝ)) := fun ε ↦
    le_antisymm (Finset.sup'_le hS _ fun u hu ↦ by
      obtain ⟨f, hf, rfl⟩ := Finset.mem_map.mp hu
      exact sub_le_sub_right (Finset.le_sup' (fun g ↦ normalizedRademacherProcess x g _) hf) _)
      (sub_le_iff_le_add.mpr <| Finset.sup'_le hℱ' _ fun f hf ↦ sub_le_iff_le_add.mp <|
        Finset.le_sup' (s := S)
          (fun u ↦ Z u (fun i ↦ ((ε i : ℤ) : ℝ)) - Z u₀ (fun i ↦ ((ε i : ℤ) : ℝ)))
          (Finset.mem_map.mpr ⟨f, hf, rfl⟩))
  simp_rw [hsup_shift, Finset.expect_sub_distrib, hmean0, sub_zero] at hdud
  simp_rw [card_inv_mul_sum_eq_inv_sqrt_mul_rademacher x,
    (Finset.mul₀_sup' (inv_nonneg.mpr (Real.sqrt_nonneg _)) _ ℱ hℱ').symm, ← Finset.mul_expect]
  exact (mul_le_mul_of_nonneg_left hdud (inv_nonneg.mpr (Real.sqrt_nonneg _))).trans_eq (by ring)
/-- One-sided empirical Rademacher chaining bound specialized to finite classes containing $0$. -/
theorem expect_sup'_rademacher_le_dudleyEntropyIntegral_of_zero_mem [Nonempty κ] (x : κ → α)
    {ℱ : Finset (α → ℝ)} (h0 : 0 ∈ ℱ) {D : ℝ} (hD : 0 ≤ D)
    (hdiam : ∀ f ∈ ℱ, ∀ g ∈ ℱ, empiricalL2Dist x f g ≤ D) :
    let _ := Classical.decEq κ
    𝔼 ε : κ → ℤˣ,
        ℱ.sup' ⟨0, h0⟩ (fun f ↦ ((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i)) ≤
      12 / √(Fintype.card κ : ℝ) * dudleyEntropyIntegral D (toEmpiricalL2 x '' (ℱ : Set (α → ℝ))) :=
  expect_sup'_rademacher_le_dudleyEntropyIntegral x ⟨0, h0⟩ hD hdiam
/-- Absolute Rademacher chaining bound when $0 \in \mathcal{F}$ and diameter $\le D$. -/
theorem expect_sup'_abs_rademacher_le_absDudleyEntropyIntegral [Nonempty κ] (x : κ → α)
    {ℱ : Finset (α → ℝ)} (h0 : 0 ∈ ℱ) {D : ℝ} (hD : 0 ≤ D)
    (hdiam : ∀ f ∈ ℱ, ∀ g ∈ ℱ, empiricalL2Dist x f g ≤ D) :
    let _ := Classical.decEq κ
    𝔼 ε : κ → ℤˣ,
        ℱ.sup' ⟨0, h0⟩
          (fun f ↦ |((Fintype.card κ : ℕ) : ℝ)⁻¹ * ∑ i, ((ε i : ℤ) : ℝ) * f (x i)|) ≤
      12 / √(Fintype.card κ : ℝ) *
        absDudleyEntropyIntegral D (toEmpiricalL2 x '' (ℱ : Set (α → ℝ))) := by
  intro _
  let Z : EmpiricalL2 x → (κ → ℝ) → ℝ :=
    fun u ↦ normalizedRademacherProcess x ((toEmpiricalL2 x).symm u)
  have hZ : IsSubgaussianIncrementProcess Z 1
      (Measure.pi fun _ : κ ↦ TauCeti.Probability.rademacherMeasure) :=
    isSubgaussianIncrementProcess_normalizedRademacherProcess x
  have hℱ : ℱ.Nonempty := ⟨0, h0⟩
  let S : Finset (EmpiricalL2 x) := ℱ.map (toEmpiricalL2 x).toEmbedding
  have hS : S.Nonempty := hℱ.map
  have hdud := hZ.integral_sup'_abs_sub_le_absDudleyEntropyIntegral hS
    (show (0 : EmpiricalL2 x) ∈ S from Finset.mem_map.mpr ⟨0, h0, rfl⟩) hD fun u hu v hv ↦ by
      obtain ⟨f, hf, rfl⟩ := Finset.mem_map.mp hu; obtain ⟨g, hg, rfl⟩ := Finset.mem_map.mp hv
      exact hdiam f hf g hg
  have hbr := integral_pi_rademacherMeasure_eq_expect (κ := κ)
    (fun ω ↦ S.sup' hS (fun u ↦ |Z u ω - Z 0 ω|))
  dsimp only at hbr; rw [NNReal.coe_one, mul_one, show (S : Set (EmpiricalL2 x)) =
    toEmpiricalL2 x '' (ℱ : Set (α → ℝ)) by simp [S], hbr] at hdud
  have hc : 0 ≤ (√(Fintype.card κ : ℝ))⁻¹ := inv_nonneg.mpr (Real.sqrt_nonneg _)
  have hsup_eq : ∀ ε : κ → ℤˣ,
      S.sup' hS (fun u ↦ |Z u (fun i ↦ ((ε i : ℤ) : ℝ)) - Z 0 (fun i ↦ ((ε i : ℤ) : ℝ))|) =
        ℱ.sup' hℱ (fun f ↦ |normalizedRademacherProcess x f (fun i ↦ ((ε i : ℤ) : ℝ))|) :=
    fun ε ↦ le_antisymm (Finset.sup'_le hS _ fun u hu ↦ by
      obtain ⟨f, hf, rfl⟩ := Finset.mem_map.mp hu
      simpa only [Z, toEmpiricalL2_symm_zero, normalizedRademacherProcess_zero, sub_zero,
        Equiv.toEmbedding_apply, Equiv.symm_apply_apply] using
        Finset.le_sup' (fun g ↦ |normalizedRademacherProcess x g (fun i ↦ ((ε i : ℤ) : ℝ))|) hf)
      (Finset.sup'_le hℱ _ fun f hf ↦ by
        have hmem : toEmpiricalL2 x f ∈ S := Finset.mem_map.mpr ⟨f, hf, rfl⟩
        simpa only [Z, toEmpiricalL2_symm_zero, normalizedRademacherProcess_zero, sub_zero,
          Equiv.symm_apply_apply] using Finset.le_sup' (s := S)
          (fun u ↦ |Z u (fun i ↦ ((ε i : ℤ) : ℝ)) - Z 0 (fun i ↦ ((ε i : ℤ) : ℝ))|) hmem)
  simp_rw [hsup_eq] at hdud
  simp_rw [card_inv_mul_sum_eq_inv_sqrt_mul_rademacher x, abs_mul, abs_of_nonneg hc,
    (Finset.mul₀_sup' hc _ ℱ hℱ).symm, ← Finset.mul_expect]
  exact (mul_le_mul_of_nonneg_left hdud hc).trans_eq (by ring)
/-- Dudley entropy integral bound for `empiricalRademacherComplexity` on finite classes. -/
theorem empiricalRademacherComplexity_finset_le_dudleyEntropyIntegral [Nonempty κ] (x : κ → α)
    {ℱ : Finset (α → ℝ)} (hℱ : ℱ.Nonempty) {D : ℝ} (hD : 0 ≤ D)
    (hdiam : ∀ f ∈ ℱ, ∀ g ∈ ℱ, empiricalL2Dist x f g ≤ D) :
    empiricalRademacherComplexity (ℱ : Set (α → ℝ)) x ≤
      12 / √(Fintype.card κ : ℝ) *
        dudleyEntropyIntegral D (toEmpiricalL2 x '' (ℱ : Set (α → ℝ))) := by
  let _ := Classical.decEq κ
  rw [empiricalRademacherComplexity_def]
  exact (Finset.expect_congr rfl fun _ _ ↦ (Finset.sup'_eq_csSup_image ℱ hℱ _).symm).trans_le
    (expect_sup'_rademacher_le_dudleyEntropyIntegral x hℱ hD hdiam)
/-- Dudley entropy bound for `absEmpiricalRademacherComplexity` when $0 \in \mathcal{F}$. -/
theorem absEmpiricalRademacherComplexity_finset_le_absDudleyEntropyIntegral [Nonempty κ]
    (x : κ → α) {ℱ : Finset (α → ℝ)} (h0 : 0 ∈ ℱ) {D : ℝ} (hD : 0 ≤ D)
    (hdiam : ∀ f ∈ ℱ, ∀ g ∈ ℱ, empiricalL2Dist x f g ≤ D) :
    absEmpiricalRademacherComplexity (ℱ : Set (α → ℝ)) x ≤ 12 / √(Fintype.card κ : ℝ) *
      absDudleyEntropyIntegral D (toEmpiricalL2 x '' (ℱ : Set (α → ℝ))) := by
  let _ := Classical.decEq κ
  rw [absEmpiricalRademacherComplexity_def]
  exact (Finset.expect_congr rfl fun _ _ ↦ (Finset.sup'_eq_csSup_image ℱ ⟨0, h0⟩ _).symm).trans_le
    (expect_sup'_abs_rademacher_le_absDudleyEntropyIntegral x h0 hD hdiam)
end RademacherChaining
/-! ### 5. Non-Vacuity and Separation Witnesses -/
section SeparationWitnesses
/-- Nontrivial positive and negative separation witness for `IsSubgaussianIncrementProcess` on
$(\mathbb{R}, \mu_{\mathrm{rad}})$: $(t, \omega) \mapsto t \omega$ is a non-degenerate
$1$-sub-Gaussian increment process with unit increment second moment, whereas $(t, \omega) \mapsto
t$ is measurable yet fails `IsSubgaussianIncrementProcess` for every $\sigma \ge 0$. -/
theorem exists_nontrivial_subgaussianIncrementProcess_separation :
    Nontrivial ℝ ∧ IsProbabilityMeasure TauCeti.Probability.rademacherMeasure ∧
      (∃ X : ℝ → ℝ → ℝ,
        IsSubgaussianIncrementProcess X 1 TauCeti.Probability.rademacherMeasure ∧
        ∫ ω, (X 1 ω - X 0 ω) ^ 2 ∂TauCeti.Probability.rademacherMeasure = 1) ∧
      (∃ Y : ℝ → ℝ → ℝ,
        (∀ t, Measurable (Y t)) ∧
        ∀ σ : ℝ≥0, ¬ IsSubgaussianIncrementProcess Y σ TauCeti.Probability.rademacherMeasure) := by
  refine ⟨inferInstance, inferInstance, ⟨fun t ω ↦ t * ω, ?_, by simp⟩,
    ⟨fun t _ ↦ t, fun _ ↦ measurable_const, fun σ hY ↦ ?_⟩⟩
  · refine ⟨fun _ ↦ measurable_const.mul measurable_id, fun t s ↦ ?_⟩
    have hpar : NNReal.mk ((t - s) ^ 2) (sq_nonneg (t - s)) * 1 = (1 * nndist t s) ^ 2 :=
      NNReal.coe_injective (by push_cast; rw [Real.dist_eq, one_mul, mul_one, sq_abs])
    exact (hpar ▸ hasSubgaussianMGF_id_rademacherMeasure.const_mul (t - s)).congr
      (ae_of_all _ fun ω ↦ by simp [sub_mul])
  · have h0 := hY.integral_sub_eq_zero 1 0; simp [probReal_univ] at h0
end SeparationWitnesses
end ProbabilityTheory
