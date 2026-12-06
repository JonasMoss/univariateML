module

public import PaperLib.Probability.EmpiricalProcess.Chaining
public import PaperLib.Probability.EmpiricalProcess.DudleyContinuity
public import PaperLib.Probability.EmpiricalProcess.EmpProcessDonsker
public import PaperLib.Probability.StochasticProcess.ProjectiveLimit.Gaussian
public import Mathlib.Topology.MetricSpace.CoveringNumbers

import PaperLib.Probability.CentralLimitTheorem.MultivariateDelta
import PaperLib.Probability.Concentration.GaussianLinearForm
import PaperLib.Statistics.HighDimensional.SubgaussianProcess
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic
import TauCeti.Probability.Distributions.Gaussian.Affine
import TauCeti.Probability.Distributions.Gaussian.Transforms

/-!
# Polynomial Uniform $L^\infty$ Entropy and Centered Gaussian Bridge Laws

This module develops the polynomial uniform $L^\infty$ metric entropy framework for classes of
bounded continuous functions `ℱ : Set (α →ᵇ ℝ)` and constructs the unique continuous centered
Gaussian $P$-bridge law on `C(EmpQuot ℱ, ℝ)` for all entropy exponents `0 ≤ c < 2`:

1. **Polynomial Uniform $L^\infty$ Metric Entropy**:
   - Junk-value-safe predicate `ProbabilityTheory.HasPolyUniformLinfEntropy`, monotonicity under
     subsets, total boundedness (`ProbabilityTheory.HasPolyUniformLinfEntropy.totallyBounded`),
     empirical-$L^2$ domination (`ProbabilityTheory.empiricalL2Dist_le_dist`), and finiteness of
     the extended Dudley entropy integral on `EmpQuot ℱ`
     (`ProbabilityTheory.dudleyEntropyLinteg_empQuot_lt_top`) for `0 ≤ c < 2`.
2. **Empirical Bridge Covariance Kernel and Continuous Gaussian Bridge Law**:
   - Quotient covariance kernel `ProbabilityTheory.empBridgeCov`, positive semidefiniteness
     (`ProbabilityTheory.isCovarianceKernel_empBridgeCov`), and existence and uniqueness of the
     continuous centered Gaussian $P$-bridge probability measure
     `ProbabilityTheory.existsUnique_empBridgeLaw_of_hasPolyUniformLinfEntropy`.

## Main declarations

- `ProbabilityTheory.HasPolyUniformLinfEntropy`,
  `ProbabilityTheory.hasPolyUniformLinfEntropy_def`,
  `ProbabilityTheory.hasPolyUniformLinfEntropy_iff`,
  `ProbabilityTheory.HasPolyUniformLinfEntropy.norm_le`,
  `ProbabilityTheory.HasPolyUniformLinfEntropy.coveringNumber_ne_top`,
  `ProbabilityTheory.HasPolyUniformLinfEntropy.log_coveringNumber_le`,
  `ProbabilityTheory.HasPolyUniformLinfEntropy.nonneg_C`,
  `ProbabilityTheory.HasPolyUniformLinfEntropy.totallyBounded`,
  `ProbabilityTheory.HasPolyUniformLinfEntropy.mono`.
- `ProbabilityTheory.empiricalL2Dist_le_dist`,
  `ProbabilityTheory.dudleyEntropyLinteg_empQuot_lt_top`.
- `ProbabilityTheory.empBridgeCov`, `ProbabilityTheory.empBridgeCov_def`,
  `ProbabilityTheory.empBridgeCov_toEmpQuot`, `ProbabilityTheory.isCovarianceKernel_empBridgeCov`,
  `ProbabilityTheory.existsUnique_empBridgeLaw_of_hasPolyUniformLinfEntropy`.
-/

@[expose] public section

noncomputable section

open BoundedContinuousFunction Filter MeasureTheory Metric Set TopologicalSpace
open scoped BigOperators ENNReal NNReal ProbabilityTheory RealInnerProductSpace Topology

namespace ProbabilityTheory

/-! ### 1. Polynomial Uniform $L^\infty$ Metric Entropy -/

section PolynomialUniformEntropy

variable {α : Type*} [TopologicalSpace α]

/-- Polynomial uniform $L^\infty$ metric entropy condition on `ℱ : Set (α →ᵇ ℝ)`:
every `g ∈ ℱ` satisfies `‖g‖ ≤ M`, and for every `ε > 0`, the internal covering number
`Metric.coveringNumber (Real.toNNReal ε) ℱ` is finite (`≠ ⊤`) and satisfies
`Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ).toNat : ℝ) ≤ C * ε ^ (-c)`. -/
def HasPolyUniformLinfEntropy (ℱ : Set (α →ᵇ ℝ)) (M C c : ℝ) : Prop :=
  (∀ g ∈ ℱ, ‖g‖ ≤ M) ∧
    ∀ ε : ℝ, 0 < ε →
      Metric.coveringNumber (Real.toNNReal ε) ℱ ≠ ⊤ ∧
        Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ).toNat : ℝ) ≤ C * ε ^ (-c)

theorem hasPolyUniformLinfEntropy_def (ℱ : Set (α →ᵇ ℝ)) (M C c : ℝ) :
    HasPolyUniformLinfEntropy ℱ M C c =
      ((∀ g ∈ ℱ, ‖g‖ ≤ M) ∧
        ∀ ε : ℝ, 0 < ε →
          Metric.coveringNumber (Real.toNNReal ε) ℱ ≠ ⊤ ∧
            Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ).toNat : ℝ) ≤ C * ε ^ (-c)) :=
  rfl

@[simp, grind =]
theorem hasPolyUniformLinfEntropy_iff {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ} :
    HasPolyUniformLinfEntropy ℱ M C c ↔
      (∀ g ∈ ℱ, ‖g‖ ≤ M) ∧
        ∀ ε : ℝ, 0 < ε →
          Metric.coveringNumber (Real.toNNReal ε) ℱ ≠ ⊤ ∧
            Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ).toNat : ℝ) ≤ C * ε ^ (-c) :=
  Iff.rfl

/-- Uniform norm bound for members of a class satisfying `HasPolyUniformLinfEntropy`. -/
theorem HasPolyUniformLinfEntropy.norm_le {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ}
    (h : HasPolyUniformLinfEntropy ℱ M C c) {g : α →ᵇ ℝ} (hg : g ∈ ℱ) :
    ‖g‖ ≤ M := h.1 g hg

/-- Finiteness of internal covering numbers at positive scales under
`HasPolyUniformLinfEntropy`. -/
theorem HasPolyUniformLinfEntropy.coveringNumber_ne_top {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ}
    (h : HasPolyUniformLinfEntropy ℱ M C c) {ε : ℝ} (hε : 0 < ε) :
    Metric.coveringNumber (Real.toNNReal ε) ℱ ≠ ⊤ := (h.2 ε hε).1

/-- Polynomial log-covering bound at positive scales under `HasPolyUniformLinfEntropy`. -/
theorem HasPolyUniformLinfEntropy.log_coveringNumber_le {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ}
    (h : HasPolyUniformLinfEntropy ℱ M C c) {ε : ℝ} (hε : 0 < ε) :
    Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ).toNat : ℝ) ≤ C * ε ^ (-c) :=
  (h.2 ε hε).2

/-- Nonnegativity of the entropy constant `C` in `HasPolyUniformLinfEntropy`. -/
theorem HasPolyUniformLinfEntropy.nonneg_C {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ}
    (h : HasPolyUniformLinfEntropy ℱ M C c) : 0 ≤ C := by
  have h1 := h.log_coveringNumber_le zero_lt_one
  rw [Real.one_rpow, mul_one] at h1
  exact (Real.log_natCast_nonneg _).trans h1

/-- Any class satisfying `HasPolyUniformLinfEntropy` is totally bounded in `α →ᵇ ℝ`. -/
theorem HasPolyUniformLinfEntropy.totallyBounded {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ}
    (h : HasPolyUniformLinfEntropy ℱ M C c) : TotallyBounded ℱ := by
  rw [Metric.totallyBounded_iff]
  intro ε hε
  have hne := h.coveringNumber_ne_top (half_pos hε)
  refine ⟨Metric.minimalCover (Real.toNNReal (ε / 2)) ℱ, Metric.finite_minimalCover,
    fun g hg ↦ ?_⟩
  obtain ⟨u, hu, hgu⟩ := Set.mem_iUnion₂.mp
    ((Metric.isCover_minimalCover hne).subset_iUnion_closedBall hg)
  refine Set.mem_iUnion₂.mpr ⟨u, hu, Metric.mem_ball.mpr ?_⟩
  have hd : dist g u ≤ (Real.toNNReal (ε / 2) : ℝ) := Metric.mem_closedBall.mp hgu
  rw [Real.coe_toNNReal _ (half_pos hε).le] at hd
  linarith

/-- Subset monotonicity of `HasPolyUniformLinfEntropy` for `0 ≤ c` (rescaling `C` by `2 ^ c`). -/
theorem HasPolyUniformLinfEntropy.mono {ℱ₁ ℱ₂ : Set (α →ᵇ ℝ)} (hsub : ℱ₁ ⊆ ℱ₂)
    {M C c : ℝ} (h₂ : HasPolyUniformLinfEntropy ℱ₂ M C c) (_hc : 0 ≤ c) :
    HasPolyUniformLinfEntropy ℱ₁ M (C * (2 : ℝ) ^ c) c := by
  refine ⟨fun g hg ↦ h₂.norm_le (hsub hg), fun ε hε ↦ ?_⟩
  have hcov_sub : Metric.coveringNumber (Real.toNNReal ε) ℱ₁ ≤
      Metric.coveringNumber (Real.toNNReal (ε / 2)) ℱ₂ := by
    have hdiv : Real.toNNReal ε / 2 = Real.toNNReal (ε / 2) := by
      ext
      simp [Real.coe_toNNReal _ hε.le, Real.coe_toNNReal _ (half_pos hε).le]
    rw [← hdiv]
    exact Metric.coveringNumber_subset_le hsub
  have hne₂ := h₂.coveringNumber_ne_top (half_pos hε)
  have hlt₂ : Metric.coveringNumber (Real.toNNReal (ε / 2)) ℱ₂ < ⊤ := lt_top_iff_ne_top.mpr hne₂
  have hlt₁ : Metric.coveringNumber (Real.toNNReal ε) ℱ₁ < ⊤ := hcov_sub.trans_lt hlt₂
  refine ⟨hlt₁.ne, ?_⟩
  have hnat : (Metric.coveringNumber (Real.toNNReal ε) ℱ₁).toNat ≤
      (Metric.coveringNumber (Real.toNNReal (ε / 2)) ℱ₂).toNat :=
    ENat.toNat_le_of_le_natCast (by simpa [ENat.natCast_toNat hne₂] using hcov_sub)
  have hlog : Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ₁).toNat : ℝ) ≤
      Real.log ((Metric.coveringNumber (Real.toNNReal (ε / 2)) ℱ₂).toNat : ℝ) := by
    rcases Nat.eq_zero_or_pos (Metric.coveringNumber (Real.toNNReal ε) ℱ₁).toNat with h0 | hpos
    · rw [h0, Nat.cast_zero, Real.log_zero]
      exact Real.log_natCast_nonneg _
    · exact Real.log_le_log (by exact_mod_cast hpos) (by exact_mod_cast hnat)
  have hrpow : (ε / 2) ^ (-c) = (2 : ℝ) ^ c * ε ^ (-c) := by
    rw [div_eq_mul_inv, Real.mul_rpow hε.le (by positivity), Real.inv_rpow (by positivity),
      ← Real.rpow_neg (by positivity), neg_neg, mul_comm]
  calc Real.log ((Metric.coveringNumber (Real.toNNReal ε) ℱ₁).toNat : ℝ)
    _ ≤ Real.log ((Metric.coveringNumber (Real.toNNReal (ε / 2)) ℱ₂).toNat : ℝ) := hlog
    _ ≤ C * (ε / 2) ^ (-c) := h₂.log_coveringNumber_le (half_pos hε)
    _ = C * (2 : ℝ) ^ c * ε ^ (-c) := by rw [hrpow, mul_assoc]

private lemma coveringNumber_empQuot_univ_le (ℱ : Set (α →ᵇ ℝ)) {ε : ℝ≥0}
    (hcov : Metric.coveringNumber ε ℱ ≠ ⊤) :
    Metric.coveringNumber ε (Set.univ : Set (EmpQuot ℱ)) ≤ Metric.coveringNumber ε ℱ := by
  classical
  have hfin := Metric.finite_minimalCover (ε := ε) (A := ℱ)
  let T : Finset (α →ᵇ ℝ) := hfin.toFinset
  have hT_coe : (T : Set (α →ᵇ ℝ)) = Metric.minimalCover ε ℱ := hfin.coe_toFinset
  have hcover : Metric.IsCover ε ℱ (T : Set (α →ᵇ ℝ)) :=
    hT_coe ▸ Metric.isCover_minimalCover hcov
  have hT_card : (T : Set (α →ᵇ ℝ)).encard = Metric.coveringNumber ε ℱ :=
    hT_coe ▸ Metric.encard_minimalCover hcov
  have hclosed : IsClosed (⋃ g ∈ T, Metric.closedBall g (ε : ℝ)) :=
    isClosed_biUnion_finset fun _ _ ↦ Metric.isClosed_closedBall
  have hclosure_sub : closure ℱ ⊆ ⋃ g ∈ T, Metric.closedBall g (ε : ℝ) :=
    closure_minimal (fun g hg ↦ by
      obtain ⟨u, hu, hgu⟩ := Set.mem_iUnion₂.mp (hcover.subset_iUnion_closedBall hg)
      exact Set.mem_iUnion₂.mpr ⟨u, Finset.mem_coe.mp hu, hgu⟩) hclosed
  let Tq : Finset (EmpQuot ℱ) := T.attach.image fun g ↦
    toEmpQuot ℱ (subset_closure (Metric.minimalCover_subset (hfin.mem_toFinset.mp g.2)))
  have hTq_cover : Metric.IsCover ε (Set.univ : Set (EmpQuot ℱ)) (Tq : Set (EmpQuot ℱ)) := by
    intro q _
    obtain ⟨⟨h, hh⟩, hq⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q
    subst hq
    obtain ⟨g, hgT, hgh⟩ := Set.mem_iUnion₂.mp (hclosure_sub hh)
    refine ⟨toEmpQuot ℱ
        (subset_closure (Metric.minimalCover_subset (hfin.mem_toFinset.mp hgT))),
      Finset.mem_coe.mpr (Finset.mem_image.mpr ⟨⟨g, hgT⟩, Finset.mem_attach T _, rfl⟩), ?_⟩
    change edist (SeparationQuotient.mk (X := closure ℱ) ⟨h, hh⟩)
      (SeparationQuotient.mk (X := closure ℱ) ⟨g, _⟩) ≤ ε
    rw [edist_dist, SeparationQuotient.dist_mk, Subtype.dist_eq]
    exact (ENNReal.ofReal_le_ofReal (Metric.mem_closedBall.mp hgh)).trans_eq
      ENNReal.ofReal_coe_nnreal
  calc Metric.coveringNumber ε (Set.univ : Set (EmpQuot ℱ))
    _ ≤ (Tq : Set (EmpQuot ℱ)).encard := hTq_cover.coveringNumber_le_encard (Set.subset_univ _)
    _ = Tq.card := Set.encard_coe_eq_coe_finsetCard Tq
    _ ≤ T.attach.card := Nat.cast_le.mpr Finset.card_image_le
    _ = T.card := by rw [Finset.card_attach]
    _ = (T : Set (α →ᵇ ℝ)).encard := (Set.encard_coe_eq_coe_finsetCard T).symm
    _ = Metric.coveringNumber ε ℱ := hT_card

/-- Domination of empirical $L^2$ distance on a finite sample by the uniform distance on `α →ᵇ ℝ`.
-/
lemma empiricalL2Dist_le_dist {κ : Type*} [Fintype κ] (x : κ → α)
    (f g : α →ᵇ ℝ) :
    empiricalL2Dist x (f : α → ℝ) (g : α → ℝ) ≤ dist f g := by
  rw [empiricalL2Dist_def]
  rcases Nat.eq_zero_or_pos (Fintype.card κ) with hcard0 | hcard_pos
  · have : IsEmpty κ := Fintype.card_eq_zero_iff.mp hcard0
    simp [dist_nonneg]
  · have hcard_pos' : (0 : ℝ) < Fintype.card κ := Nat.cast_pos.mpr hcard_pos
    have hexp : empiricalExpectation x (fun a ↦ ((f : α → ℝ) a - (g : α → ℝ) a) ^ 2) ≤
        dist f g ^ 2 := by
      rw [empiricalExpectation_def]
      calc (Fintype.card κ : ℝ)⁻¹ * ∑ i : κ, (f (x i) - g (x i)) ^ 2
        _ ≤ (Fintype.card κ : ℝ)⁻¹ * ∑ _i : κ, dist f g ^ 2 := by
            refine mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦ ?_)
              (inv_nonneg.mpr hcard_pos'.le)
            have habs : |f (x i) - g (x i)| ≤ dist f g := by
              rw [← Real.dist_eq]
              exact BoundedContinuousFunction.dist_coe_le_dist (x i)
            exact sq_le_sq' (by linarith [abs_le.mp habs]) (by linarith [abs_le.mp habs])
        _ = dist f g ^ 2 := by
            simp [hcard_pos'.ne']
    exact (Real.sqrt_le_sqrt hexp).trans_eq (Real.sqrt_sq dist_nonneg)

/-- Finiteness of the extended Dudley entropy integral on `EmpQuot ℱ` under
`HasPolyUniformLinfEntropy ℱ M C c` with `0 ≤ c < 2`. -/
lemma dudleyEntropyLinteg_empQuot_lt_top {ℱ : Set (α →ᵇ ℝ)} {M C c : ℝ}
    (hℱ : HasPolyUniformLinfEntropy ℱ M C c) (_hc0 : 0 ≤ c) (hc2 : c < 2) :
    dudleyEntropyLinteg (Set.univ : Set (EmpQuot ℱ)) 1 < ⊤ := by
  have hC : 0 ≤ C := hℱ.nonneg_C
  let ψ : ℝ → ℝ := fun ε ↦ √C * ε ^ (-c / 2)
  have hψ_int : IntegrableOn ψ (Set.Ioc 0 1) volume := by
    have hi : IntervalIntegrable (fun ε : ℝ ↦ ε ^ (-c / 2)) volume 0 1 :=
      intervalIntegral.intervalIntegrable_rpow' (by linarith : (-1 : ℝ) < -c / 2)
    exact ((intervalIntegrable_iff_integrableOn_Ioc_of_le zero_le_one).mp hi).const_mul (√C)
  have hpt : ∀ ε ∈ Set.Ioc (0 : ℝ) 1,
      (metricEntropy (Set.univ : Set (EmpQuot ℱ)) ε) ^ (1 / 2 : ℝ) ≤ ENNReal.ofReal (ψ ε) := by
    intro ε hε
    have hneF := hℱ.coveringNumber_ne_top hε.1
    have hcov_le := coveringNumber_empQuot_univ_le ℱ hneF
    have hneU : Metric.coveringNumber (Real.toNNReal ε) (Set.univ : Set (EmpQuot ℱ)) ≠ ⊤ :=
      ne_top_of_le_ne_top hneF hcov_le
    rw [metricEntropy_eq_ofReal_log hneU]
    set NU := (Metric.coveringNumber (Real.toNNReal ε) (Set.univ : Set (EmpQuot ℱ))).toNat
    set NF := (Metric.coveringNumber (Real.toNNReal ε) ℱ).toNat
    rcases Nat.eq_zero_or_pos NU with hNU0 | hNU_pos
    · simp [hNU0]
    · have hNU_le_NF : NU ≤ NF :=
        ENat.toNat_le_of_le_natCast (by simpa [NF, ENat.natCast_toNat hneF] using hcov_le)
      have hlog_nn : 0 ≤ Real.log (NU : ℝ) := Real.log_natCast_nonneg NU
      have hlog_le : Real.log (NU : ℝ) ≤ ψ ε ^ 2 := by
        calc Real.log (NU : ℝ)
          _ ≤ Real.log (NF : ℝ) :=
              Real.log_le_log (by exact_mod_cast hNU_pos) (by exact_mod_cast hNU_le_NF)
          _ ≤ C * ε ^ (-c) := hℱ.log_coveringNumber_le hε.1
          _ = ψ ε ^ 2 := by
              dsimp only [ψ]
              rw [mul_pow, Real.sq_sqrt hC, ← Real.rpow_natCast (ε ^ (-c / 2)),
                ← Real.rpow_mul hε.1.le]
              ring_nf
      rw [ENNReal.ofReal_rpow_of_nonneg hlog_nn (by norm_num)]
      refine ENNReal.ofReal_le_ofReal ?_
      rw [← Real.sqrt_eq_rpow]
      exact Real.sqrt_le_iff.mpr ⟨mul_nonneg (Real.sqrt_nonneg C) (Real.rpow_nonneg hε.1.le _),
        hlog_le⟩
  calc dudleyEntropyLinteg (Set.univ : Set (EmpQuot ℱ)) 1
    _ = ∫⁻ ε in Set.Ioc 0 1, (metricEntropy (Set.univ : Set (EmpQuot ℱ)) ε) ^ (1 / 2 : ℝ) :=
        dudleyEntropyLinteg_def _ _
    _ ≤ ∫⁻ ε in Set.Ioc 0 1, ENNReal.ofReal (ψ ε) :=
        lintegral_mono_ae (ae_restrict_of_forall_mem measurableSet_Ioc hpt)
    _ = ENNReal.ofReal (∫ ε in Set.Ioc 0 1, ψ ε) :=
        (ofReal_integral_eq_lintegral_ofReal hψ_int
          (ae_restrict_of_forall_mem measurableSet_Ioc fun ε hε ↦
            mul_nonneg (Real.sqrt_nonneg C) (Real.rpow_nonneg hε.1.le _))).symm
    _ < ⊤ := ENNReal.ofReal_lt_top

end PolynomialUniformEntropy

/-! ### 2. Empirical Bridge Covariance Kernel and Continuous Gaussian Bridge Law -/

section GaussianBridgeLaw

variable {α : Type*} [MeasurableSpace α] [TopologicalSpace α]

/-- Covariance kernel of the centered $P$-bridge Gaussian process on `EmpQuot ℱ`. -/
def empBridgeCov (P : Measure α) (ℱ : Set (α →ᵇ ℝ)) (q₁ q₂ : EmpQuot ℱ) : ℝ :=
  SeparationQuotient.lift₂
    (fun u v : ↥(closure ℱ) ↦ cov[(u.1 : α → ℝ), (v.1 : α → ℝ); P])
    (fun u₁ v₁ u₂ v₂ hu hv ↦ by
      obtain rfl := eq_of_dist_eq_zero (Metric.inseparable_iff.mp hu)
      obtain rfl := eq_of_dist_eq_zero (Metric.inseparable_iff.mp hv)
      rfl)
    q₁ q₂

lemma empBridgeCov_def (P : Measure α) (ℱ : Set (α →ᵇ ℝ)) (q₁ q₂ : EmpQuot ℱ) :
    empBridgeCov P ℱ q₁ q₂ =
      SeparationQuotient.lift₂
        (fun u v : ↥(closure ℱ) ↦ cov[(u.1 : α → ℝ), (v.1 : α → ℝ); P])
        (fun u₁ v₁ u₂ v₂ hu hv ↦ by
          obtain rfl := eq_of_dist_eq_zero (Metric.inseparable_iff.mp hu)
          obtain rfl := eq_of_dist_eq_zero (Metric.inseparable_iff.mp hv)
          rfl)
        q₁ q₂ := rfl

@[simp, grind =]
lemma empBridgeCov_toEmpQuot (P : Measure α) (ℱ : Set (α →ᵇ ℝ))
    {g₁ g₂ : α →ᵇ ℝ} (hg₁ : g₁ ∈ closure ℱ) (hg₂ : g₂ ∈ closure ℱ) :
    empBridgeCov P ℱ (toEmpQuot ℱ hg₁) (toEmpQuot ℱ hg₂) =
      cov[(g₁ : α → ℝ), (g₂ : α → ℝ); P] := rfl

/-- The empirical bridge covariance kernel `empBridgeCov P ℱ` is positive semidefinite whenever
`P` is a probability measure and every `g ∈ ℱ` is measurable. -/
theorem isCovarianceKernel_empBridgeCov {P : Measure α} [IsProbabilityMeasure P]
    {ℱ : Set (α →ᵇ ℝ)} (hℱ : ∀ g ∈ ℱ, Measurable (g : α → ℝ)) :
    IsCovarianceKernel (empBridgeCov P ℱ) := by
  classical
  choose rep_sub hrep_sub using fun q : EmpQuot ℱ ↦
    SeparationQuotient.surjective_mk (X := closure ℱ) q
  let rep : EmpQuot ℱ → α → ℝ := fun q ↦ ((rep_sub q).1 : α → ℝ)
  have hrep_memLp (q : EmpQuot ℱ) : MemLp (rep q) 2 P :=
    MemLp.of_bound (measurable_of_mem_closure hℱ (rep_sub q).2).aestronglyMeasurable
      ‖(rep_sub q).1‖ (ae_of_all P fun x ↦ (rep_sub q).1.norm_coe_le_norm x)
  have hcov_eq : empBridgeCov P ℱ = fun q₁ q₂ ↦ cov[rep q₁, rep q₂; P] := by
    ext q₁ q₂
    conv_lhs => rw [← hrep_sub q₁, ← hrep_sub q₂]
    exact empBridgeCov_toEmpQuot P ℱ (rep_sub q₁).2 (rep_sub q₂).2
  rw [hcov_eq]
  exact isCovarianceKernel_covariance P hrep_memLp

private def HasEmpBridgeFDD (P : Measure α) (ℱ : Set (α →ᵇ ℝ))
    (G : ProbabilityMeasure C(EmpQuot ℱ, ℝ)) : Prop :=
  ∀ J : Finset ℱ,
    let _ := Classical.decEq ℱ
    HasLaw
      (fun γ : C(EmpQuot ℱ, ℝ) ↦
        WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
      (multivariateGaussian 0
        (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
      (G : Measure C(EmpQuot ℱ, ℝ))

private lemma hasLaw_finset_of_ae_gaussianProcess {P : Measure α}
    {ℱ : Set (α →ᵇ ℝ)} {hK : IsCovarianceKernel (empBridgeCov P ℱ)}
    (G : ProbabilityMeasure C(EmpQuot ℱ, ℝ))
    (Φ : (EmpQuot ℱ → ℝ) → C(EmpQuot ℱ, ℝ))
    (hΦ_ae : AEMeasurable Φ (gaussianProcessLaw 0 (empBridgeCov P ℱ) hK))
    (hG_eq : (G : Measure C(EmpQuot ℱ, ℝ)) = (gaussianProcessLaw 0 (empBridgeCov P ℱ) hK).map Φ)
    (hmod : ∀ q : EmpQuot ℱ, (fun ω ↦ Φ ω q) =ᵐ[gaussianProcessLaw 0 (empBridgeCov P ℱ) hK]
      fun ω ↦ ω q) :
    HasEmpBridgeFDD P ℱ G := by
  intro J
  let _ := Classical.decEq ℱ
  let P₀ := gaussianProcessLaw 0 (empBridgeCov P ℱ) hK
  let hGP₀ := isGaussianProcess_eval_gaussianProcessLaw 0 (empBridgeCov P ℱ) hK
  let qmap : J → EmpQuot ℱ := fun j ↦ toEmpQuot ℱ (subset_closure j.1.2)
  let ψ : C(EmpQuot ℱ, ℝ) → EuclideanSpace ℝ J := fun γ ↦ WithLp.toLp 2 fun j : J ↦ γ (qmap j)
  have hψ_meas : Measurable ψ :=
    (MeasurableEquiv.toLp 2 (J → ℝ)).measurable.comp
      (measurable_pi_iff.mpr fun j ↦
        ((continuous_apply (qmap j)).comp continuous_coeFun).measurable)
  refine ⟨hψ_meas.aemeasurable, ?_⟩
  let S : Matrix J J ℝ := Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]
  let ψ₀ : (EmpQuot ℱ → ℝ) → EuclideanSpace ℝ J :=
    fun ω ↦ WithLp.toLp 2 fun j : J ↦ ω (qmap j)
  have hψ₀_meas : Measurable ψ₀ :=
    (MeasurableEquiv.toLp 2 (J → ℝ)).measurable.comp
      (measurable_pi_iff.mpr fun j ↦ measurable_pi_apply (qmap j))
  have hae_comp : ψ ∘ Φ =ᵐ[P₀] ψ₀ := by
    filter_upwards [(ae_ball_iff (Finset.univ : Finset J).countable_toSet).mpr
      fun j _ ↦ hmod (qmap j)] with ω hω
    ext j
    exact hω j (Finset.mem_univ j)
  have hmap_eq : (G : Measure C(EmpQuot ℱ, ℝ)).map ψ = P₀.map ψ₀ := by
    rw [hG_eq, Measure.map_congr hΦ_ae.ae_eq_mk, Measure.map_map hψ_meas hΦ_ae.measurable_mk]
    exact Measure.map_congr
      (EventuallyEq.trans (hΦ_ae.ae_eq_mk.symm.mono fun ω hω ↦ congrArg ψ hω) hae_comp)
  rw [hmap_eq]
  have hgauss_q (q : EmpQuot ℱ) : HasGaussianLaw (fun ω : EmpQuot ℱ → ℝ ↦ ω q) P₀ :=
    (hasLaw_eval_gaussianProcessLaw 0 (empBridgeCov P ℱ) hK q).hasGaussianLaw
  have hS_psd : S.PosSemidef := by
    classical
    have hS_eq : S = Matrix.of fun i j : J ↦
        cov[fun ω : EmpQuot ℱ → ℝ ↦ ω (qmap i), fun ω ↦ ω (qmap j); P₀] := by
      ext i j
      dsimp only [P₀]
      simp only [Matrix.of_apply]
      rw [covariance_eval_gaussianProcessLaw]
      exact (empBridgeCov_toEmpQuot P ℱ (subset_closure i.1.2) (subset_closure j.1.2)).symm
    rw [hS_eq]
    have hcovK := isCovarianceKernel_covariance P₀
      (fun q : EmpQuot ℱ ↦ (hgauss_q q).memLp_two)
    exact (hcovK (Finset.univ.image qmap)).submatrix fun j : J ↦
      (⟨qmap j, Finset.mem_image_of_mem qmap (Finset.mem_univ j)⟩ :
        (Finset.univ.image qmap : Finset (EmpQuot ℱ)))
  refine Measure.ext_of_charFun (funext fun x ↦ ?_)
  classical
  let K_fin : Finset (EmpQuot ℱ) := Finset.univ.image qmap
  let L' : (K_fin → ℝ) →L[ℝ] ℝ :=
    ∑ j : J, x j • ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : K_fin ↦ ℝ)
      ⟨qmap j, Finset.mem_image_of_mem qmap (Finset.mem_univ j)⟩
  have hL'_eq : L' ∘ K_fin.restrict =
      fun ω : EmpQuot ℱ → ℝ ↦ ∑ j : J, x j * ω (qmap j) := by
    ext ω
    simp [L', smul_eq_mul]
  have hL'_gauss : HasGaussianLaw (fun ω : EmpQuot ℱ → ℝ ↦ ∑ j : J, x j * ω (qmap j)) P₀ := by
    rw [← hL'_eq]
    exact (hGP₀.hasGaussianLaw K_fin).map L'
  have h_int_j (j : J) : Integrable (fun ω : EmpQuot ℱ → ℝ ↦ ω (qmap j)) P₀ :=
    (hgauss_q (qmap j)).integrable
  have h_mem2_j (j : J) : MemLp (fun ω : EmpQuot ℱ → ℝ ↦ ω (qmap j)) 2 P₀ :=
    (hgauss_q (qmap j)).memLp_two
  have hmean_x : P₀[fun ω : EmpQuot ℱ → ℝ ↦ ∑ j : J, x j * ω (qmap j)] = 0 := by
    rw [integral_finsetSum Finset.univ fun j _ ↦ (h_int_j j).const_mul (x j)]
    dsimp only [P₀]
    simp_rw [integral_const_mul, integral_eval_gaussianProcessLaw, Pi.zero_apply, mul_zero,
      Finset.sum_const_zero]
  have hvar_x :
      Var[fun ω : EmpQuot ℱ → ℝ ↦ ∑ j : J, x j * ω (qmap j); P₀] =
        x.ofLp ⬝ᵥ S.mulVec x.ofLp := by
    have hsum_fn : (fun ω : EmpQuot ℱ → ℝ ↦ ∑ j : J, x j * ω (qmap j)) =
        ∑ j : J, x j • (fun ω : EmpQuot ℱ → ℝ ↦ ω (qmap j)) := by
      ext ω
      simp [Finset.sum_apply, smul_eq_mul]
    rw [hsum_fn, variance_sum (X := fun j : J ↦ x j • (fun ω : EmpQuot ℱ → ℝ ↦ ω (qmap j)))
      (fun j ↦ (h_mem2_j j).const_smul (x j))]
    simp_rw [covariance_smul_left, covariance_smul_right]
    dsimp only [P₀]
    simp_rw [covariance_eval_gaussianProcessLaw]
    simp only [S, qmap, dotProduct, Matrix.mulVec, Matrix.of_apply, Finset.mul_sum,
      empBridgeCov_toEmpQuot]
    refine Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ ?_
    ring
  have hmap_1d : P₀.map (fun ω : EmpQuot ℱ → ℝ ↦ ∑ j : J, x j * ω (qmap j)) =
      gaussianReal ⟪(0 : EuclideanSpace ℝ J), x⟫
        ⟨x.ofLp ⬝ᵥ S.mulVec x.ofLp, hS_psd.dotProduct_mulVec_nonneg x.ofLp⟩ := by
    rw [hL'_gauss.map_eq_gaussianReal, hmean_x, hvar_x, inner_zero_left]
    congr 1
    exact Subtype.ext (Real.coe_toNNReal _ (hS_psd.dotProduct_mulVec_nonneg x.ofLp))
  have hinner_eq : (fun ω : EmpQuot ℱ → ℝ ↦ ⟪ψ₀ ω, x⟫) =
      fun ω ↦ ∑ j : J, x j * ω (qmap j) := by
    ext ω
    simp [ψ₀, PiLp.inner_apply, mul_comm]
  rw [charFun_map_eq_charFun_map_inner_one hψ₀_meas.aemeasurable x, hinner_eq, hmap_1d,
    ← map_inner_right_multivariateGaussian 0 x hS_psd]
  have hid_eq : (fun z : EuclideanSpace ℝ J ↦ ⟪z, x⟫) =
      (fun z : EuclideanSpace ℝ J ↦ ⟪(id : EuclideanSpace ℝ J → EuclideanSpace ℝ J) z, x⟫) := rfl
  rw [hid_eq, ← charFun_map_eq_charFun_map_inner_one aemeasurable_id x, Measure.map_id]

private lemma exists_empBridgeLaw_of_hasPolyUniformLinfEntropy
    {P : Measure α} [IsProbabilityMeasure P] {ℱ : Set (α →ᵇ ℝ)}
    (hℱ_meas : ∀ g ∈ ℱ, Measurable (g : α → ℝ))
    {M C c : ℝ} (hℱ_ent : HasPolyUniformLinfEntropy ℱ M C c)
    (hc0 : 0 ≤ c) (hc2 : c < 2) :
    ∃ G : ProbabilityMeasure C(EmpQuot ℱ, ℝ), HasEmpBridgeFDD P ℱ G := by
  let _ := compactSpace_empQuot hℱ_ent.totallyBounded
  rcases ℱ.eq_empty_or_nonempty with rfl | ⟨g₀, hg₀⟩
  · let G₀ : ProbabilityMeasure C(EmpQuot (∅ : Set (α →ᵇ ℝ)), ℝ) :=
      ⟨Measure.dirac 0, inferInstance⟩
    refine ⟨G₀, fun J ↦ ?_⟩
    let _ := Classical.decEq (∅ : Set (α →ᵇ ℝ))
    have hempJ : IsEmpty J := ⟨fun j ↦ j.1.2⟩
    have hsub : Subsingleton (EuclideanSpace ℝ J) :=
      (PiLp.continuousLinearEquiv 2 ℝ (fun _ : J ↦ ℝ)).injective.subsingleton
    have hmeas_emp : Measurable (fun γ : C(EmpQuot (∅ : Set (α →ᵇ ℝ)), ℝ) ↦
        WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ∅ (subset_closure j.1.2))) :=
      (MeasurableEquiv.toLp 2 (J → ℝ)).measurable.comp
        (measurable_pi_iff.mpr fun j ↦ ((continuous_apply _).comp continuous_coeFun).measurable)
    have hprob_lhs : IsProbabilityMeasure
        ((G₀ : Measure C(EmpQuot (∅ : Set (α →ᵇ ℝ)), ℝ)).map
          fun γ ↦ WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ∅ (subset_closure j.1.2))) :=
      (Measure.isProbabilityMeasure_map_iff hmeas_emp.aemeasurable).mpr inferInstance
    have hprob_rhs : IsProbabilityMeasure
        (multivariateGaussian 0 (Matrix.of fun i j : J ↦
          cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P])) := inferInstance
    refine ⟨hmeas_emp.aemeasurable, Measure.ext fun A _ ↦ ?_⟩
    rcases A.eq_empty_or_nonempty with rfl | ⟨x, hx⟩
    · simp
    · have hA : A = Set.univ := Set.eq_univ_of_forall fun y ↦ Subsingleton.elim y x ▸ hx
      rw [hA, @measure_univ _ _ _ hprob_lhs, @measure_univ _ _ _ hprob_rhs]
  · have hK_ne : Nonempty (EmpQuot ℱ) := ⟨toEmpQuot ℱ (subset_closure hg₀)⟩
    have hK := isCovarianceKernel_empBridgeCov (P := P) hℱ_meas
    let P₀ := gaussianProcessLaw 0 (empBridgeCov P ℱ) hK
    have hGP₀ := isGaussianProcess_eval_gaussianProcessLaw 0 (empBridgeCov P ℱ) hK
    let X_gp : EmpQuot ℱ → (EmpQuot ℱ → ℝ) → ℝ := fun q ω ↦ ω q
    have hX_inc : IsSubgaussianIncrementProcess X_gp 1 P₀ := by
      refine ⟨fun q ↦ measurable_pi_apply q, fun q₁ q₂ ↦ ?_⟩
      classical
      let J : Finset (EmpQuot ℱ) := {q₁, q₂}
      let L : (J → ℝ) →L[ℝ] ℝ :=
        ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : J ↦ ℝ) (⟨q₁, by simp [J]⟩ : J) -
          ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : J ↦ ℝ) (⟨q₂, by simp [J]⟩ : J)
      have hgauss : HasGaussianLaw (fun ω ↦ X_gp q₁ ω - X_gp q₂ ω) P₀ := by
        rw [show (fun ω ↦ X_gp q₁ ω - X_gp q₂ ω) = L ∘ J.restrict by ext ω; simp [X_gp, L]]
        exact (hGP₀.hasGaussianLaw J).map L
      have hmean : P₀[fun ω ↦ X_gp q₁ ω - X_gp q₂ ω] = 0 := by
        rw [integral_sub (hGP₀.hasGaussianLaw_eval q₁).integrable
            (hGP₀.hasGaussianLaw_eval q₂).integrable,
          integral_eval_gaussianProcessLaw, integral_eval_gaussianProcessLaw]
        simp
      have hlaw : HasLaw (fun ω ↦ X_gp q₁ ω - X_gp q₂ ω)
          (gaussianReal 0 Var[fun ω ↦ X_gp q₁ ω - X_gp q₂ ω; P₀].toNNReal) P₀ :=
        ⟨((measurable_pi_apply q₁).sub (measurable_pi_apply q₂)).aemeasurable,
          by rw [hgauss.map_eq_gaussianReal, hmean]⟩
      obtain ⟨⟨g₁, hg₁⟩, hq₁⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q₁
      obtain ⟨⟨g₂, hg₂⟩, hq₂⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q₂
      subst hq₁ hq₂
      have hm₁ : Measurable (g₁ : α → ℝ) := measurable_of_mem_closure hℱ_meas hg₁
      have hm₂ : Measurable (g₂ : α → ℝ) := measurable_of_mem_closure hℱ_meas hg₂
      have hvar_eq :
          Var[fun ω ↦ X_gp (toEmpQuot ℱ hg₁) ω - X_gp (toEmpQuot ℱ hg₂) ω; P₀] =
            Var[(g₁ : α → ℝ) - (g₂ : α → ℝ); P] := by
        have hsub1 : (fun ω ↦ X_gp (toEmpQuot ℱ hg₁) ω - X_gp (toEmpQuot ℱ hg₂) ω) =
            (fun ω : EmpQuot ℱ → ℝ ↦ ω (toEmpQuot ℱ hg₁)) -
              (fun ω ↦ ω (toEmpQuot ℱ hg₂)) := rfl
        rw [hsub1,
          variance_sub (hGP₀.hasGaussianLaw_eval _).memLp_two
            (hGP₀.hasGaussianLaw_eval _).memLp_two,
          variance_sub (integrable_coe_bounded P hm₁ |> fun _ ↦
              MemLp.of_bound hm₁.aestronglyMeasurable ‖g₁‖ (ae_of_all P g₁.norm_coe_le_norm))
            (MemLp.of_bound hm₂.aestronglyMeasurable ‖g₂‖ (ae_of_all P g₂.norm_coe_le_norm)),
          variance_eval_gaussianProcessLaw, variance_eval_gaussianProcessLaw,
          covariance_eval_gaussianProcessLaw, empBridgeCov_toEmpQuot, empBridgeCov_toEmpQuot,
          empBridgeCov_toEmpQuot, ← covariance_self hm₁.aemeasurable,
          ← covariance_self hm₂.aemeasurable]
      have hvar_le :
          Var[fun ω ↦ X_gp (toEmpQuot ℱ hg₁) ω - X_gp (toEmpQuot ℱ hg₂) ω; P₀].toNNReal ≤
            (1 * nndist (toEmpQuot ℱ hg₁) (toEmpQuot ℱ hg₂)) ^ 2 := by
        rw [one_mul, ← NNReal.coe_le_coe, Real.coe_toNNReal _ (variance_nonneg _ _),
          NNReal.coe_pow, coe_nndist, hvar_eq, dist_toEmpQuot]
        calc Var[(g₁ : α → ℝ) - (g₂ : α → ℝ); P]
          _ ≤ ∫ x, ((g₁ : α → ℝ) x - (g₂ : α → ℝ) x) ^ 2 ∂P :=
              variance_le_expectation_sq (hm₁.sub hm₂).aestronglyMeasurable
          _ ≤ ∫ _x : α, dist g₁ g₂ ^ 2 ∂P := by
              refine integral_mono
                ((MemLp.of_bound (hm₁.sub hm₂).aestronglyMeasurable ‖g₁ - g₂‖
                  (ae_of_all P (g₁ - g₂).norm_coe_le_norm)).integrable_sq)
                (integrable_const _) fun x ↦ ?_
              have habs : |(g₁ : α → ℝ) x - (g₂ : α → ℝ) x| ≤ dist g₁ g₂ := by
                rw [← Real.dist_eq]
                exact BoundedContinuousFunction.dist_coe_le_dist x
              exact sq_le_sq' (by linarith [abs_le.mp habs]) (by linarith [abs_le.mp habs])
          _ = dist g₁ g₂ ^ 2 := by simp
      exact hlaw.hasSubgaussianMGF_gaussianReal_zero.mono hvar_le
    let M₀ : ℝ≥0 := Real.toNNReal (max M 0)
    have hX_bdd : ∀ q : EmpQuot ℱ, HasSubgaussianMGF (X_gp q) (M₀ ^ 2) P₀ := by
      intro q
      obtain ⟨⟨g, hg⟩, hq⟩ := SeparationQuotient.surjective_mk (X := closure ℱ) q
      subst hq
      have hlaw : HasLaw (X_gp (toEmpQuot ℱ hg))
          (gaussianReal 0 (empBridgeCov P ℱ (toEmpQuot ℱ hg) (toEmpQuot ℱ hg)).toNNReal) P₀ := by
        simpa [X_gp] using hasLaw_eval_gaussianProcessLaw 0 (empBridgeCov P ℱ) hK (toEmpQuot ℱ hg)
      refine hlaw.hasSubgaussianMGF_gaussianReal_zero.mono ?_
      have hcov_nn : 0 ≤ empBridgeCov P ℱ (toEmpQuot ℱ hg) (toEmpQuot ℱ hg) := by
        rw [empBridgeCov_toEmpQuot,
          covariance_self (measurable_of_mem_closure hℱ_meas hg).aemeasurable]
        exact variance_nonneg _ _
      rw [← NNReal.coe_le_coe, Real.coe_toNNReal _ hcov_nn, NNReal.coe_pow,
        Real.coe_toNNReal _ (le_max_right _ _), empBridgeCov_toEmpQuot,
        covariance_self (measurable_of_mem_closure hℱ_meas hg).aemeasurable]
      have hm := measurable_of_mem_closure hℱ_meas hg
      have hg_norm : ‖g‖ ≤ max M 0 := by
        obtain ⟨u, hu_mem, hu_lim⟩ := mem_closure_iff_seq_limit.mp hg
        have hnorm_lim : Tendsto (fun k ↦ ‖u k‖) atTop (𝓝 ‖g‖) :=
          continuous_norm.continuousAt.tendsto.comp hu_lim
        exact (le_of_tendsto hnorm_lim (Eventually.of_forall fun k ↦
          hℱ_ent.norm_le (hu_mem k))).trans (le_max_left _ _)
      calc Var[(g : α → ℝ); P]
        _ ≤ ∫ x, ((g : α → ℝ) x) ^ 2 ∂P := variance_le_expectation_sq hm.aestronglyMeasurable
        _ ≤ ∫ _x : α, (max M 0) ^ 2 ∂P := by
            refine integral_mono
              ((MemLp.of_bound hm.aestronglyMeasurable ‖g‖
                (ae_of_all P g.norm_coe_le_norm)).integrable_sq)
              (integrable_const _) fun x ↦ ?_
            have habs : |(g : α → ℝ) x| ≤ max M 0 := (g.norm_coe_le_norm x).trans hg_norm
            exact sq_le_sq' (by linarith [abs_le.mp habs]) (by linarith [abs_le.mp habs])
        _ = (max M 0) ^ 2 := by simp
    obtain ⟨Y, hmod, huc, _, _, _, _⟩ :=
      hX_inc.exists_continuous_modification_of_dudley
        (dudleyEntropyLinteg_empQuot_lt_top hℱ_ent hc0 hc2) hX_bdd
    let Φ : (EmpQuot ℱ → ℝ) → C(EmpQuot ℱ, ℝ) := fun ω ↦
      ⟨fun q ↦ Y q ω, (huc ω).continuous⟩
    have hΦ_ae : AEMeasurable Φ P₀ :=
      (ContinuousMap.aemeasurable_iff_eval_of_dense dense_univ).mpr fun q _ ↦
        (measurable_pi_apply q).aemeasurable.congr (hmod q).symm
    let G : ProbabilityMeasure C(EmpQuot ℱ, ℝ) :=
      ⟨P₀.map Φ, (Measure.isProbabilityMeasure_map_iff hΦ_ae).mpr inferInstance⟩
    exact ⟨G, hasLaw_finset_of_ae_gaussianProcess G Φ hΦ_ae rfl hmod⟩

/-- Existence and uniqueness of the continuous centered Gaussian $P$-bridge law on
`C(EmpQuot ℱ, ℝ)` whenever `ℱ` is measurable and satisfies `HasPolyUniformLinfEntropy ℱ M C c`
with `0 ≤ c < 2`. -/
theorem existsUnique_empBridgeLaw_of_hasPolyUniformLinfEntropy
    {P : Measure α} [IsProbabilityMeasure P] {ℱ : Set (α →ᵇ ℝ)}
    (hℱ_meas : ∀ g ∈ ℱ, Measurable (g : α → ℝ))
    {M C c : ℝ} (hℱ_ent : HasPolyUniformLinfEntropy ℱ M C c)
    (hc0 : 0 ≤ c) (hc2 : c < 2) :
    ∃! G : ProbabilityMeasure C(EmpQuot ℱ, ℝ),
      ∀ J : Finset ℱ,
        let _ := Classical.decEq ℱ
        HasLaw
          (fun γ : C(EmpQuot ℱ, ℝ) ↦
            WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2)))
          (multivariateGaussian 0
            (Matrix.of fun i j : J ↦ cov[(i.1.1 : α → ℝ), (j.1.1 : α → ℝ); P]))
          (G : Measure C(EmpQuot ℱ, ℝ)) := by
  let _ := compactSpace_empQuot hℱ_ent.totallyBounded
  obtain ⟨G, hG⟩ :=
    exists_empBridgeLaw_of_hasPolyUniformLinfEntropy (P := P) hℱ_meas hℱ_ent hc0 hc2
  refine ⟨G, hG, fun G' hG' ↦ ?_⟩
  rw [ProbabilityMeasure.eq_iff_forall_finset_subset_dense_map_evalFinset_eq
    (dense_range_toEmpQuot ℱ)]
  intro K_fin hK_sub
  classical
  have hmem : ∀ q : K_fin, ∃ g : ℱ, toEmpQuot ℱ (subset_closure g.2) = q.1 := by
    intro q
    obtain ⟨g, hg⟩ := hK_sub q.2
    exact ⟨g, hg⟩
  choose g_of hg_of using hmem
  let J : Finset ℱ := Finset.univ.image g_of
  let L : EuclideanSpace ℝ J → (K_fin → ℝ) :=
    fun v q ↦ v ⟨g_of q, Finset.mem_image_of_mem g_of (Finset.mem_univ q)⟩
  have hL_meas : Measurable L :=
    (continuous_pi fun q ↦ PiLp.continuous_apply 2 (fun _ : J ↦ ℝ)
      ⟨g_of q, Finset.mem_image_of_mem g_of (Finset.mem_univ q)⟩).measurable
  have hcomp : ContinuousMap.evalFinset K_fin =
      L ∘ (fun γ : C(EmpQuot ℱ, ℝ) ↦
        WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2))) := by
    ext γ q
    simp [L, hg_of q]
  have hmeas_J : Measurable (fun γ : C(EmpQuot ℱ, ℝ) ↦
      WithLp.toLp 2 fun j : J ↦ γ (toEmpQuot ℱ (subset_closure j.1.2))) :=
    (MeasurableEquiv.toLp 2 (J → ℝ)).measurable.comp
      (measurable_pi_iff.mpr fun j ↦ ((continuous_apply _).comp continuous_coeFun).measurable)
  ext1
  dsimp
  rw [hcomp, ← Measure.map_map hL_meas hmeas_J, ← Measure.map_map hL_meas hmeas_J,
    (hG' J).map_eq, (hG J).map_eq]

end GaussianBridgeLaw

end ProbabilityTheory
