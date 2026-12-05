module

public import PaperLib.Probability.SkorokhodSpace.HalfLine
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic
public import Mathlib.Probability.Martingale.Basic

import PaperLib.Probability.CentralLimitTheorem.MartingaleLindeberg
import PaperLib.Probability.FunctionalLimit.PathConvergence
import PaperLib.Probability.StochasticProcess.KolmogorovContinuity.Modification
import PaperLib.Probability.StochasticProcess.ProjectiveLimit.Gaussian
import Mathlib.Analysis.CStarAlgebra.Matrix
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import TauCeti.Probability.Distributions.Gaussian.Moments
import TauCeti.Probability.Martingale.MaximalInequality.L2

/-!
# Predictable Quadratic Variation, Bounded-Jump Quartic Inequality, and Gaussian Limit Realization

Foundational definitions and preliminary lemmas supporting Touati's multivariate martingale
functional central limit theorem (Touati 1992, *Theory Probab. Appl.* 36(4), Theorem 1 part 2):

1. **Matrix predictable quadratic variation and conditional Lindeberg sum**
   (`PaperLib.ProbabilityTheory.predictableQuadVarMatrix`,
   `PaperLib.ProbabilityTheory.condLindebergSum`), with definitional unfoldings, zero/succ
   recursions, symmetry, and a.e. positive semidefiniteness of increments
   (`PaperLib.ProbabilityTheory.posSemidef_sub_predictableQuadVarMatrix_ae`).
2. **Càdlàg and measurable rescaled martingale paths**
   (`PaperLib.ProbabilityTheory.isCadlag_comp_monotone_rightContinuous`,
   `PaperLib.ProbabilityTheory.rescaledMartingalePath`,
   `PaperLib.ProbabilityTheory.measurable_rescaledMartingalePath`)
   in `SkorokhodSpace (EuclideanSpace ℝ (Fin d))`.
3. **Quartic maximal inequality for bounded-jump martingale differences**
   (`PaperLib.ProbabilityTheory.integral_sq_partialSups_sq_le_of_bdd_jump`,
   `PaperLib.ProbabilityTheory.measureReal_exists_le_abs_sum_ge_le_of_bdd_jump`).
4. **Continuous centered Gaussian limit process realization**
   (`PaperLib.ProbabilityTheory.exists_continuous_centered_gaussianProcess`) for covariance
   $V_{s \wedge t}$ with continuous covariance and positive semidefinite increments.

## Main declarations

* `PaperLib.ProbabilityTheory.predictableQuadVarMatrix`: matrix predictable quadratic variation
  $\langle M \rangle_m$, with `_def`, `_apply`, `_zero`, `_succ`, symmetry, and a.e. positive
  semidefiniteness of increments.
* `PaperLib.ProbabilityTheory.condLindebergSum`: matrix-rescaled conditional Lindeberg sum, with
  `_def`, `_zero`, `_succ`, and a.e. nonnegativity.
* `PaperLib.ProbabilityTheory.isCadlag_comp_monotone_rightContinuous`,
  `PaperLib.ProbabilityTheory.isCadlag_comp_monotone_rightContinuous_mul`,
  `PaperLib.ProbabilityTheory.rescaledMartingalePath`,
  `PaperLib.ProbabilityTheory.measurable_rescaledMartingalePath`:
  càdlàg and measurable rescaled paths in `SkorokhodSpace (EuclideanSpace ℝ (Fin d))`.
* `PaperLib.ProbabilityTheory.integral_sq_partialSups_sq_le_of_bdd_jump`,
  `PaperLib.ProbabilityTheory.measureReal_exists_le_abs_sum_ge_le_of_bdd_jump`: quartic maximal
  inequality and Markov tail bound for bounded-jump martingale difference sequences.
* `PaperLib.ProbabilityTheory.posSemidef_sub_of_tendsto_predictableQuadVar`,
  `PaperLib.ProbabilityTheory.exists_continuous_centered_gaussianProcess`: positive semidefiniteness
  of limit increments and continuous centered Gaussian process realization for $V_{s \wedge t}$.
-/

public section

open Filter MeasureTheory ProbabilityTheory Set TopologicalSpace
open scoped ENNReal Matrix Nat NNReal RealInnerProductSpace Topology

namespace PaperLib.ProbabilityTheory

/-! ### 1. Matrix Predictable Quadratic Variation and Conditional Lindeberg Sum -/

section PredictableQuadVarAndLindeberg

variable {Ω : Type*} {mΩ : MeasurableSpace Ω} {d : ℕ}

/-- Matrix predictable quadratic variation $\langle M \rangle_m$ of an $\mathbb{R}^d$-valued
discrete-time process `M` with respect to filtration `ℱ` and measure `P`. -/
@[expose] noncomputable def predictableQuadVarMatrix (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (m : ℕ) (ω : Ω) : Matrix (Fin d) (Fin d) ℝ :=
  Matrix.of fun a b ↦ ∑ k ∈ Finset.range m,
    (P[fun ω' ↦ (M (k + 1) ω' a - M k ω' a) * (M (k + 1) ω' b - M k ω' b) | ℱ k]) ω

/-- Definitional unfolding of `PaperLib.ProbabilityTheory.predictableQuadVarMatrix`. -/
theorem predictableQuadVarMatrix_def (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (m : ℕ) (ω : Ω) :
    predictableQuadVarMatrix M ℱ P m ω =
      Matrix.of fun a b ↦ ∑ k ∈ Finset.range m,
        (P[fun ω' ↦ (M (k + 1) ω' a - M k ω' a) * (M (k + 1) ω' b - M k ω' b) | ℱ k]) ω :=
  rfl

@[simp, grind =]
theorem predictableQuadVarMatrix_apply (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (m : ℕ) (ω : Ω) (a b : Fin d) :
    predictableQuadVarMatrix M ℱ P m ω a b =
      ∑ k ∈ Finset.range m,
        (P[fun ω' ↦ (M (k + 1) ω' a - M k ω' a) * (M (k + 1) ω' b - M k ω' b) | ℱ k]) ω :=
  rfl

@[simp, grind =]
theorem predictableQuadVarMatrix_zero (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (ω : Ω) :
    predictableQuadVarMatrix M ℱ P 0 ω = 0 := by
  ext a b; simp

@[simp, grind =]
theorem predictableQuadVarMatrix_succ (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (m : ℕ) (ω : Ω) :
    predictableQuadVarMatrix M ℱ P (m + 1) ω =
      predictableQuadVarMatrix M ℱ P m ω +
        Matrix.of fun a b ↦
          (P[fun ω' ↦ (M (m + 1) ω' a - M m ω' a) * (M (m + 1) ω' b - M m ω' b) | ℱ m]) ω := by
  ext a b; simp [Finset.sum_range_succ]

/-- Pointwise symmetry of `predictableQuadVarMatrix M ℱ P m ω`. -/
theorem isSymm_predictableQuadVarMatrix (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (m : ℕ) (ω : Ω) :
    (predictableQuadVarMatrix M ℱ P m ω).IsSymm := by
  ext a b
  simp only [Matrix.transpose_apply, predictableQuadVarMatrix_apply]
  refine Finset.sum_congr rfl fun k _ ↦ ?_
  simp_rw [mul_comm (M (k + 1) _ b - M k _ b)]

/-- Almost-everywhere symmetry of `predictableQuadVarMatrix M ℱ P m`. -/
theorem isSymm_predictableQuadVarMatrix_ae (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (m : ℕ) :
    ∀ᵐ ω ∂P, (predictableQuadVarMatrix M ℱ P m ω).IsSymm :=
  Eventually.of_forall (isSymm_predictableQuadVarMatrix M ℱ P m)

private lemma integrable_coord_sub_mul {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {P : Measure Ω}
    {k : ℕ} (hM : MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P) (a b : Fin d) :
    Integrable (fun ω ↦ (M (k + 1) ω a - M k ω a) * (M (k + 1) ω b - M k ω b)) P :=
  ((EuclideanSpace.proj (𝕜 := ℝ) a).comp_memLp' hM).integrable_mul
    ((EuclideanSpace.proj (𝕜 := ℝ) b).comp_memLp' hM)

/-- For `m₁ ≤ m₂` and square-integrable increments on `[m₁, m₂)`, the predictable quadratic
variation increment `⟨M⟩_{m₂} - ⟨M⟩_{m₁}` is `P`-almost surely positive semidefinite. -/
theorem posSemidef_sub_predictableQuadVarMatrix_ae {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    {ℱ : Filtration ℕ mΩ} {P : Measure Ω} {m₁ m₂ : ℕ} (hm : m₁ ≤ m₂)
    (hM : ∀ k ∈ Finset.Ico m₁ m₂, MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P) :
    ∀ᵐ ω ∂P,
      (predictableQuadVarMatrix M ℱ P m₂ ω - predictableQuadVarMatrix M ℱ P m₁ ω).PosSemidef := by
  have hq_nonneg : ∀ q : Fin d → ℚ, ∀ᵐ ω ∂P, 0 ≤ ∑ p : Fin d × Fin d,
      (q p.1 : ℝ) * (q p.2 : ℝ) *
        (predictableQuadVarMatrix M ℱ P m₂ ω p.1 p.2 -
          predictableQuadVarMatrix M ℱ P m₁ ω p.1 p.2) := by
    intro q
    have hk_nonneg : ∀ k : Finset.Ico m₁ m₂, ∀ᵐ ω ∂P,
        0 ≤ ∑ p : Fin d × Fin d, (q p.1 : ℝ) * (q p.2 : ℝ) *
          (P[fun ω' ↦ (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) *
            (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2) | ℱ k.1]) ω := by
      intro k
      have hprod (p : Fin d × Fin d) :
          Integrable (fun ω' ↦ (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) *
            (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2)) P :=
        integrable_coord_sub_mul (hM k.1 k.2) p.1 p.2
      let f (p : Fin d × Fin d) : Ω → ℝ := ((q p.1 : ℝ) * (q p.2 : ℝ)) • fun ω' ↦
        (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) * (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2)
      have hsum := condExp_finsetSum (μ := P) (m := ℱ k.1) (s := Finset.univ) (f := f)
        fun p _ ↦ (hprod p).const_mul _
      have hsm (p : Fin d × Fin d) : P[f p | ℱ k.1] =ᵐ[P] fun ω ↦ (q p.1 : ℝ) * (q p.2 : ℝ) *
          (P[fun ω' ↦ (M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) *
            (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2) | ℱ k.1]) ω :=
        (condExp_smul (E := ℝ) ((q p.1 : ℝ) * (q p.2 : ℝ))
          (fun ω' ↦ ((M (k.1 + 1) ω' p.1 - M k.1 ω' p.1) *
            (M (k.1 + 1) ω' p.2 - M k.1 ω' p.2) : ℝ)) (ℱ k.1)).mono fun ω hω ↦ by
          simpa only [f, Pi.smul_apply, smul_eq_mul] using hω
      have hsq_nn : 0 ≤ᵐ[P] P[∑ p : Fin d × Fin d, f p | ℱ k.1] := condExp_nonneg
        (.of_forall fun ω' ↦ by
          have heq : (∑ p : Fin d × Fin d, f p) ω' =
              (∑ a : Fin d, (q a : ℝ) * (M (k.1 + 1) ω' a - M k.1 ω' a)) ^ 2 := by
            rw [Finset.sum_apply, sq, Finset.sum_mul_sum, Fintype.sum_prod_type]
            refine Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ ?_
            simp only [f, Pi.smul_apply, smul_eq_mul]; ring
          change 0 ≤ (∑ p : Fin d × Fin d, f p) ω'
          rw [heq]; exact sq_nonneg _)
      filter_upwards [hsum, eventually_all.mpr hsm, hsq_nn] with ω h1 h2 h3
      rw [h1, Finset.sum_apply] at h3
      exact h3.trans_eq (Finset.sum_congr rfl fun p _ ↦ h2 p)
    filter_upwards [eventually_all.mpr hk_nonneg] with ω hω
    have hdiff (p : Fin d × Fin d) :
        predictableQuadVarMatrix M ℱ P m₂ ω p.1 p.2 -
          predictableQuadVarMatrix M ℱ P m₁ ω p.1 p.2 =
          ∑ k ∈ Finset.Ico m₁ m₂, (P[fun ω' ↦ (M (k + 1) ω' p.1 - M k ω' p.1) *
            (M (k + 1) ω' p.2 - M k ω' p.2) | ℱ k]) ω := by
      simp only [predictableQuadVarMatrix_apply]; exact (Finset.sum_Ico_eq_sub _ hm).symm
    simp_rw [hdiff, Finset.mul_sum]
    rw [Finset.sum_comm]
    exact Finset.sum_nonneg fun k hk ↦ hω ⟨k, hk⟩
  filter_upwards [ae_all_iff.mpr hq_nonneg] with ω hω
  let A : Matrix (Fin d) (Fin d) ℝ :=
    predictableQuadVarMatrix M ℱ P m₂ ω - predictableQuadVarMatrix M ℱ P m₁ ω
  have hA_symm : A.IsHermitian := by
    ext a b; simp only [A, Matrix.conjTranspose_apply, star_trivial, Matrix.sub_apply]
    have h2 := congrFun (congrFun (isSymm_predictableQuadVarMatrix M ℱ P m₂ ω) a) b
    have h1 := congrFun (congrFun (isSymm_predictableQuadVarMatrix M ℱ P m₁ ω) a) b
    simp only [Matrix.transpose_apply] at h2 h1; rw [h2, h1]
  refine Matrix.PosSemidef.of_dotProduct_mulVec_nonneg hA_symm fun x ↦ ?_
  have hdense : DenseRange (fun (q : Fin d → ℚ) (i : Fin d) ↦ (q i : ℝ)) :=
    DenseRange.piMap fun _ ↦ Rat.denseRange_cast
  have hcont : Continuous (fun y : Fin d → ℝ ↦ star y ⬝ᵥ A.mulVec y) := by
    simp only [star_trivial, dotProduct, Matrix.mulVec]; fun_prop
  have hclosed : IsClosed {y : Fin d → ℝ | 0 ≤ star y ⬝ᵥ A.mulVec y} :=
    isClosed_le continuous_const hcont
  have hsub : Set.range (fun (q : Fin d → ℚ) (i : Fin d) ↦ (q i : ℝ)) ⊆
      {y : Fin d → ℝ | 0 ≤ star y ⬝ᵥ A.mulVec y} := by
    rintro _ ⟨q, rfl⟩
    simp only [Set.mem_ofPred_eq, star_trivial, dotProduct, Matrix.mulVec, Finset.mul_sum]
    have heq : (∑ x : Fin d, ∑ y : Fin d, (q x : ℝ) * (A x y * (q y : ℝ))) =
        ∑ p : Fin d × Fin d, (q p.1 : ℝ) * (q p.2 : ℝ) * A p.1 p.2 := by
      rw [Fintype.sum_prod_type]
      refine Finset.sum_congr rfl fun _ _ ↦ Finset.sum_congr rfl fun _ _ ↦ by ring
    rw [heq]
    simpa only [A, Matrix.sub_apply] using hω q
  have hcl := closure_minimal hsub hclosed
  rw [hdense.closure_eq] at hcl
  exact hcl (Set.mem_univ x)

/-- Conditional Lindeberg sum for an $\mathbb{R}^d$-valued process `M` rescaled by matrix `A`
at horizon `m` and threshold `ε`. -/
@[expose] noncomputable def condLindebergSum (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (A : Matrix (Fin d) (Fin d) ℝ)
    (m : ℕ) (ε : ℝ) (ω : Ω) : ℝ :=
  ∑ k ∈ Finset.range m,
    (P[fun ω' ↦ ‖WithLp.toLp 2 (A.mulVec (M (k + 1) ω' - M k ω').ofLp)‖ ^ 2 *
      Set.indicator {ω'' | ε < ‖WithLp.toLp 2 (A.mulVec (M (k + 1) ω'' - M k ω'').ofLp)‖}
        (fun _ ↦ (1 : ℝ)) ω' | ℱ k]) ω

/-- Definitional unfolding of `PaperLib.ProbabilityTheory.condLindebergSum`. -/
theorem condLindebergSum_def (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (A : Matrix (Fin d) (Fin d) ℝ)
    (m : ℕ) (ε : ℝ) (ω : Ω) :
    condLindebergSum M ℱ P A m ε ω =
      ∑ k ∈ Finset.range m,
        (P[fun ω' ↦ ‖WithLp.toLp 2 (A.mulVec (M (k + 1) ω' - M k ω').ofLp)‖ ^ 2 *
          Set.indicator {ω'' | ε < ‖WithLp.toLp 2 (A.mulVec (M (k + 1) ω'' - M k ω'').ofLp)‖}
            (fun _ ↦ (1 : ℝ)) ω' | ℱ k]) ω :=
  rfl

@[simp, grind =]
theorem condLindebergSum_zero (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (A : Matrix (Fin d) (Fin d) ℝ) (ε : ℝ) (ω : Ω) :
    condLindebergSum M ℱ P A 0 ε ω = 0 := by
  simp [condLindebergSum_def]

@[simp, grind =]
theorem condLindebergSum_succ (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (A : Matrix (Fin d) (Fin d) ℝ)
    (m : ℕ) (ε : ℝ) (ω : Ω) :
    condLindebergSum M ℱ P A (m + 1) ε ω =
      condLindebergSum M ℱ P A m ε ω +
        (P[fun ω' ↦ ‖WithLp.toLp 2 (A.mulVec (M (m + 1) ω' - M m ω').ofLp)‖ ^ 2 *
          Set.indicator {ω'' | ε < ‖WithLp.toLp 2 (A.mulVec (M (m + 1) ω'' - M m ω'').ofLp)‖}
            (fun _ ↦ (1 : ℝ)) ω' | ℱ m]) ω := by
  simp [condLindebergSum_def, Finset.sum_range_succ]

/-- Almost-everywhere nonnegativity of `condLindebergSum`. -/
theorem condLindebergSum_nonneg_ae (M : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (ℱ : Filtration ℕ mΩ) (P : Measure Ω) (A : Matrix (Fin d) (Fin d) ℝ)
    (m : ℕ) (ε : ℝ) :
    ∀ᵐ ω ∂P, 0 ≤ condLindebergSum M ℱ P A m ε ω := by
  have hterm : ∀ k : Fin m, ∀ᵐ ω ∂P,
      0 ≤ (P[fun ω' ↦ ‖WithLp.toLp 2 (A.mulVec (M (k.1 + 1) ω' - M k.1 ω').ofLp)‖ ^ 2 *
        Set.indicator {ω'' | ε < ‖WithLp.toLp 2 (A.mulVec (M (k.1 + 1) ω'' - M k.1 ω'').ofLp)‖}
          (fun _ ↦ (1 : ℝ)) ω' | ℱ k.1]) ω := fun k ↦
    condExp_nonneg (.of_forall fun ω' ↦
      mul_nonneg (sq_nonneg _) (Set.indicator_nonneg (fun _ _ ↦ zero_le_one) _))
  filter_upwards [eventually_all.mpr hterm] with ω hω
  exact Finset.sum_nonneg fun k hk ↦ hω ⟨k, Finset.mem_range.mp hk⟩

end PredictableQuadVarAndLindeberg

/-! ### 2. Càdlàg and Measurable Rescaled Martingale Paths -/

section RescaledCadlagPaths

/-- Pre-composing any sequence `x : ℕ → E` with a monotone right-continuous time-change
`τ : ℝ≥0 → ℕ` produces a càdlàg path on `ℝ≥0`. -/
theorem isCadlag_comp_monotone_rightContinuous {E : Type*} [TopologicalSpace E] (x : ℕ → E)
    {τ : ℝ≥0 → ℕ} (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) :
    IsCadlag (fun t : ℝ≥0 ↦ x (τ t)) where
  isRightContinuous t := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hτ_rc t] with s hs
    exact congrArg x hs.symm
  tendsto_nhdsLT t := by
    rcases eq_or_lt_of_le (zero_le : (0 : ℝ≥0) ≤ t) with rfl | ht
    · refine ⟨x (τ 0), ?_⟩
      rw [show Iio (0 : ℝ≥0) = ∅ by ext s; simp, nhdsWithin_empty]
      exact tendsto_bot
    · let S : Set ℕ := τ '' Set.Iio t
      have hS_ne : S.Nonempty := ⟨τ 0, 0, ht, rfl⟩
      have hS_bdd : BddAbove S := ⟨τ t, by rintro _ ⟨s, hs, rfl⟩; exact hτ_mono hs.le⟩
      obtain ⟨s₀, hs₀_lt, hs₀_eq⟩ := Nat.sSup_mem hS_ne hS_bdd
      refine ⟨x (sSup S), tendsto_const_nhds.congr' ?_⟩
      filter_upwards [Ioo_mem_nhdsLT hs₀_lt] with s hs
      exact congrArg x (le_antisymm (le_csSup hS_bdd ⟨s, hs.2, rfl⟩)
        (hs₀_eq ▸ hτ_mono hs.1.le)).symm

/-- Pre-composing `x : ℕ → E` with the rescaled monotone right-continuous time-change
`t ↦ τ (n * t)` produces a càdlàg path on `ℝ≥0` for every `n : ℕ`. -/
theorem isCadlag_comp_monotone_rightContinuous_mul {E : Type*} [TopologicalSpace E] (x : ℕ → E)
    {τ : ℝ≥0 → ℕ} (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) (n : ℕ) :
    IsCadlag (fun t : ℝ≥0 ↦ x (τ ((n : ℝ≥0) * t))) := by
  rcases Nat.eq_zero_or_pos n with rfl | hn
  · simp [IsCadlag.const]
  · change IsCadlag ((fun s : ℝ≥0 ↦ x (τ s)) ∘ (fun t : ℝ≥0 ↦ (n : ℝ≥0) * t))
    exact isCadlag_comp_continuous_strictMono
      (isCadlag_comp_monotone_rightContinuous x hτ_mono hτ_rc)
      (continuous_const.mul continuous_id) fun _ _ hst ↦
        mul_lt_mul_of_pos_left hst (Nat.cast_pos.mpr hn)

/-- Rescaled càdlàg path `t ↦ V (M (τ (n * t)) ω)` in `SkorokhodSpace (EuclideanSpace ℝ (Fin d))`.
-/
@[expose] def rescaledMartingalePath {Ω : Type*} {d : ℕ} (V : Matrix (Fin d) (Fin d) ℝ)
    (M : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (τ : ℝ≥0 → ℕ) (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) (n : ℕ) (ω : Ω) :
    SkorokhodSpace (EuclideanSpace ℝ (Fin d)) :=
  ⟨fun t ↦ WithLp.toLp 2 (V.mulVec (M (τ ((n : ℝ≥0) * t)) ω).ofLp),
    isCadlag_comp_monotone_rightContinuous_mul
      (fun k ↦ WithLp.toLp 2 (V.mulVec (M k ω).ofLp)) hτ_mono hτ_rc n⟩

/-- Definitional unfolding of `PaperLib.ProbabilityTheory.rescaledMartingalePath`. -/
theorem rescaledMartingalePath_def {Ω : Type*} {d : ℕ} (V : Matrix (Fin d) (Fin d) ℝ)
    (M : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (τ : ℝ≥0 → ℕ) (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) (n : ℕ) (ω : Ω) (t : ℝ≥0) :
    rescaledMartingalePath V M τ hτ_mono hτ_rc n ω t =
      WithLp.toLp 2 (V.mulVec (M (τ ((n : ℝ≥0) * t)) ω).ofLp) :=
  rfl

@[simp, grind =]
theorem rescaledMartingalePath_apply {Ω : Type*} {d : ℕ} (V : Matrix (Fin d) (Fin d) ℝ)
    (M : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (τ : ℝ≥0 → ℕ) (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) (n : ℕ) (ω : Ω) (t : ℝ≥0) :
    rescaledMartingalePath V M τ hτ_mono hτ_rc n ω t =
      WithLp.toLp 2 (V.mulVec (M (τ ((n : ℝ≥0) * t)) ω).ofLp) :=
  rfl

private lemma continuous_skorokhod_comp_mul {E : Type*} [PseudoMetricSpace E]
    {τ : ℝ≥0 → ℕ} (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) (n : ℕ) :
    Continuous (fun x : ℕ → E ↦ (⟨fun t : ℝ≥0 ↦ x (τ ((n : ℝ≥0) * t)),
      isCadlag_comp_monotone_rightContinuous_mul x hτ_mono hτ_rc n⟩ : SkorokhodSpace E)) := by
  rw [continuous_iff_continuousAt]
  intro x
  refine SkorokhodSpace.tendsto_of_uniformOn_Iic fun T ε hε ↦ ?_
  have hev : ∀ᶠ y in 𝓝 x, ∀ k : Fin (τ ((n : ℝ≥0) * T) + 1), dist (y k.1) (x k.1) < ε :=
    Filter.eventually_all.mpr fun k ↦
      Metric.tendsto_nhds.mp (continuous_apply k.1).continuousAt.tendsto ε hε
  filter_upwards [hev] with y hy t ht
  exact hy ⟨τ ((n : ℝ≥0) * t), Nat.lt_succ_of_le (hτ_mono (mul_le_mul_of_nonneg_left ht bot_le))⟩

/-- Measurability of `rescaledMartingalePath` into `SkorokhodSpace (EuclideanSpace ℝ (Fin d))`
whenever each `M k` is measurable. -/
theorem measurable_rescaledMartingalePath {Ω : Type*} {mΩ : MeasurableSpace Ω} {d : ℕ}
    (V : Matrix (Fin d) (Fin d) ℝ) {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hM : ∀ k, Measurable (M k)) (τ : ℝ≥0 → ℕ) (hτ_mono : Monotone τ)
    (hτ_rc : ∀ t : ℝ≥0, ∀ᶠ s in 𝓝[>] t, τ s = τ t) (n : ℕ) :
    Measurable (rescaledMartingalePath V M τ hτ_mono hτ_rc n) := by
  have hΦ_meas : Measurable (fun x : ℕ → EuclideanSpace ℝ (Fin d) ↦
      (⟨fun t : ℝ≥0 ↦ x (τ ((n : ℝ≥0) * t)),
        isCadlag_comp_monotone_rightContinuous_mul x hτ_mono hτ_rc n⟩ :
        SkorokhodSpace (EuclideanSpace ℝ (Fin d)))) :=
    (continuous_skorokhod_comp_mul hτ_mono hτ_rc n).measurable
  let Y : Ω → ℕ → EuclideanSpace ℝ (Fin d) :=
    fun ω k ↦ WithLp.toLp 2 (V.mulVec (M k ω).ofLp)
  have hY_meas : Measurable Y := by
    refine measurable_pi_iff.mpr fun k ↦ ?_
    change Measurable (fun ω ↦ Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) V (M k ω))
    exact (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ) V).continuous.measurable.comp (hM k)
  exact hΦ_meas.comp hY_meas

end RescaledCadlagPaths

/-! ### 3. Stopped-QV Bounded-Jump Quartic Maximal Inequality -/

section QuarticMaximalInequality

private lemma memLp_of_sm_ae_bdd {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsFiniteMeasure P] {f : Ω → ℝ} (C : ℝ)
    (hf : StronglyMeasurable f) (hbdd : ∀ᵐ ω ∂P, |f ω| ≤ C) (p : ℝ≥0∞) :
    MemLp f p P :=
  MemLp.mono' (memLp_const C) hf.aestronglyMeasurable
    (hbdd.mono fun _ hω ↦ (Real.norm_eq_abs _).trans_le hω)

private lemma integrable_pow_mul_pow_of_bdd {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsFiniteMeasure P] {f g : Ω → ℝ} {Cf Cg : ℝ}
    (hCf : 0 ≤ Cf) (hf : StronglyMeasurable f) (hg : StronglyMeasurable g)
    (hfb : ∀ᵐ ω ∂P, |f ω| ≤ Cf) (hgb : ∀ᵐ ω ∂P, |g ω| ≤ Cg) (a b : ℕ) :
    Integrable (fun ω ↦ f ω ^ a * g ω ^ b) P := by
  have hsm : StronglyMeasurable (fun ω ↦ f ω ^ a * g ω ^ b) :=
    ((continuous_pow a).comp_stronglyMeasurable hf).mul
      ((continuous_pow b).comp_stronglyMeasurable hg)
  have hbdd : ∀ᵐ ω ∂P, |f ω ^ a * g ω ^ b| ≤ Cf ^ a * Cg ^ b := by
    filter_upwards [hfb, hgb] with ω hfa hgb'
    rw [abs_mul, abs_pow, abs_pow]
    exact mul_le_mul (pow_le_pow_left₀ (abs_nonneg _) hfa a)
      (pow_le_pow_left₀ (abs_nonneg _) hgb' b) (by positivity) (by positivity)
  exact (memLp_of_sm_ae_bdd (Cf ^ a * Cg ^ b) hsm hbdd 1).integrable le_rfl

private lemma memLp_two_pow_of_bdd {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsFiniteMeasure P] {f : Ω → ℝ} {C : ℝ}
    (hf : StronglyMeasurable f) (hfb : ∀ᵐ ω ∂P, |f ω| ≤ C) (a : ℕ) :
    MemLp (fun ω ↦ f ω ^ a) 2 P :=
  memLp_of_sm_ae_bdd (C ^ a) ((continuous_pow a).comp_stronglyMeasurable hf)
    (hfb.mono fun _ hω ↦ by rw [abs_pow]; exact pow_le_pow_left₀ (abs_nonneg _) hω a) 2

private lemma integral_sq_sum_range_eq {Ω : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω}
    [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {X : ℕ → Ω → ℝ} {N : ℕ}
    (hX_sm : ∀ k < N, StronglyMeasurable[ℱ (k + 1)] (X k))
    (hX_mem : ∀ k < N, MemLp (X k) 2 P)
    (hX_cond : ∀ k < N, P[X k | ℱ k] =ᵐ[P] 0) :
    ∫ ω, (∑ k ∈ Finset.range N, X k ω) ^ 2 ∂P =
      ∑ k ∈ Finset.range N, ∫ ω, (P[fun ω' ↦ X k ω' ^ 2 | ℱ k]) ω ∂P := by
  let X' : ℕ → ℕ → Ω → ℝ := fun _ k ω ↦ if k < N then X k ω else 0
  have hmda : IsMartingaleDiffArray X' (fun _ ↦ ℱ) (fun _ ↦ N) (fun _ ↦ P) :=
    isMartingaleDiffArray_iff.mpr fun _ k hk ↦ by
      have heq : X' 0 k = X k := funext fun ω ↦ by simp [X', hk]
      have hmem : MemLp (X' 0 k) 2 P := by simpa [X', hk] using hX_mem k hk
      exact ⟨by simpa [X', hk] using hX_sm k hk, hmem, hmem.integrable one_le_two,
        by rw [heq]; exact hX_cond k hk⟩
  have hsum_eq : (fun ω ↦ (∑ k ∈ Finset.range N, X k ω) ^ 2) =
      fun ω ↦ (∑ k ∈ Finset.range N, X' 0 k ω) ^ 2 := by
    ext ω; congr 1; exact Finset.sum_congr rfl fun k hk ↦ by simp [X', Finset.mem_range.mp hk]
  rw [hsum_eq, hmda.integral_sum_sq_eq 0]
  simp_rw [rowPredictableQuadVar_def]
  rw [integral_finsetSum _ fun _ _ ↦ integrable_condExp]
  refine Finset.sum_congr rfl fun k hk ↦ ?_
  have heq : (fun ω' ↦ X' 0 k ω' ^ 2) = fun ω' ↦ X k ω' ^ 2 :=
    funext fun ω' ↦ by simp [X', Finset.mem_range.mp hk]
  simp_rw [heq]

private lemma partialSups_sq_eq_sq_partialSups_norm {Ω : Type*} (S : ℕ → Ω → ℝ) (N : ℕ) :
    partialSups (fun r ω ↦ S r ω ^ 2) N =
      fun ω ↦ (partialSups (fun r ω' ↦ ‖S r ω'‖) N ω) ^ 2 := by
  ext ω
  simp only [partialSups_apply, Finset.sup'_apply, Real.norm_eq_abs]
  refine le_antisymm ?_ ?_
  · refine Finset.sup'_le _ _ fun r hr ↦ ?_
    rw [← sq_abs]
    exact pow_le_pow_left₀ (abs_nonneg _) (Finset.le_sup' (f := fun r ↦ |S r ω|) hr) 2
  · obtain ⟨r, hr, hmax⟩ := Finset.exists_mem_eq_sup' Finset.nonempty_Iic (fun r ↦ |S r ω|)
    rw [hmax, sq_abs]; exact Finset.le_sup' (f := fun r ↦ S r ω ^ 2) hr

private lemma martingale_and_submartingale_sq_of_diff {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {X : ℕ → Ω → ℝ} {M : ℝ}
    (hX_sm : ∀ k, StronglyMeasurable[ℱ (k + 1)] (X k))
    (hX_cond : ∀ k, P[X k | ℱ k] =ᵐ[P] 0)
    (hX_bdd : ∀ k, ∀ᵐ ω ∂P, |X k ω| ≤ M) :
    let S : ℕ → Ω → ℝ := fun r ω ↦ ∑ k ∈ Finset.range r, X k ω
    Martingale S ℱ P ∧ Submartingale (fun r ω ↦ S r ω ^ 2) ℱ P ∧
      ∀ r, ∀ᵐ ω ∂P, |S r ω| ≤ (r : ℝ) * M := by
  intro S
  have hX_amb (k : ℕ) : StronglyMeasurable (X k) := (hX_sm k).mono (ℱ.le (k + 1))
  have hX_mem (k : ℕ) : MemLp (X k) 2 P := memLp_of_sm_ae_bdd M (hX_amb k) (hX_bdd k) 2
  have hS_sm (r : ℕ) : StronglyMeasurable[ℱ r] (S r) :=
    Finset.stronglyMeasurable_fun_sum _ fun k hk ↦
      (hX_sm k).mono (ℱ.mono (Nat.succ_le_of_lt (Finset.mem_range.mp hk)))
  have hS_bdd (r : ℕ) : ∀ᵐ ω ∂P, |S r ω| ≤ (r : ℝ) * M := by
    filter_upwards [eventually_all.mpr fun k : Fin r ↦ hX_bdd k.1] with ω hω
    calc |S r ω| ≤ ∑ k ∈ Finset.range r, |X k ω| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ _ ∈ Finset.range r, M :=
        Finset.sum_le_sum fun k hk ↦ hω ⟨k, Finset.mem_range.mp hk⟩
      _ = (r : ℝ) * M := by simp
  have hS_mem (r : ℕ) : MemLp (S r) 2 P :=
    memLp_of_sm_ae_bdd ((r : ℝ) * M) ((hS_sm r).mono (ℱ.le r)) (hS_bdd r) 2
  have hS_mart : Martingale S ℱ P := by
    refine ⟨hS_sm, fun i j hij ↦ ?_⟩
    have hsplit : S j = S i + fun ω ↦ ∑ k ∈ Finset.Ico i j, X k ω := by
      ext ω; simp only [S, Pi.add_apply]; rw [Finset.sum_range_add_sum_Ico _ hij]
    rw [hsplit]
    have hIco_int : Integrable (fun ω ↦ ∑ k ∈ Finset.Ico i j, X k ω) P :=
      integrable_finsetSum _ fun k _ ↦ (hX_mem k).integrable one_le_two
    have hIco_cond : P[fun ω ↦ ∑ k ∈ Finset.Ico i j, X k ω | ℱ i] =ᵐ[P] 0 := by
      have hterm : ∀ k : Finset.Ico i j, P[X k.1 | ℱ i] =ᵐ[P] 0 := fun k ↦
        (condExp_condExp_of_le (ℱ.mono (Finset.mem_Ico.mp k.2).1) (ℱ.le k.1)).symm.trans
          ((condExp_congr_ae (hX_cond k.1)).trans (by rw [condExp_zero]))
      have heq : (fun ω ↦ ∑ k ∈ Finset.Ico i j, X k ω) = ∑ k ∈ Finset.Ico i j, X k := by
        ext ω; simp
      filter_upwards [condExp_finsetSum (μ := P) (m := ℱ i) (s := Finset.Ico i j)
        (fun k _ ↦ (hX_mem k).integrable one_le_two), eventually_all.mpr hterm] with ω h1 h2
      simp only [Pi.zero_apply]; rw [heq, h1, Finset.sum_apply]
      exact Finset.sum_eq_zero fun k hk ↦ h2 ⟨k, hk⟩
    have hself : P[S i | ℱ i] = S i :=
      condExp_of_stronglyMeasurable (ℱ.le i) (hS_sm i) ((hS_mem i).integrable one_le_two)
    filter_upwards [condExp_add ((hS_mem i).integrable one_le_two) hIco_int (ℱ i),
      hIco_cond] with ω ha hc
    simp only [Pi.add_apply, Pi.zero_apply] at ha hc; rw [ha, hself, hc, add_zero]
  refine ⟨hS_mart, ⟨fun r ↦ (continuous_pow 2).comp_stronglyMeasurable (hS_sm r),
    fun i j hij ↦ ?_, fun r ↦ (hS_mem r).integrable_sq⟩, hS_bdd⟩
  change (fun ω ↦ S i ω ^ 2) ≤ᵐ[P] P[fun ω ↦ S j ω ^ 2 | ℱ i]
  have hsplit : (fun ω ↦ S j ω ^ 2) = (fun ω ↦ S i ω ^ 2) +
      (fun ω ↦ (2 * S i ω) * (S j ω - S i ω)) + (fun ω ↦ (S j ω - S i ω) ^ 2) := by
    ext ω; simp only [Pi.add_apply]; ring
  rw [hsplit]
  have hdiff_mem : MemLp (fun ω ↦ S j ω - S i ω) 2 P := (hS_mem j).sub (hS_mem i)
  have hcross_int : Integrable (fun ω ↦ (2 * S i ω) * (S j ω - S i ω)) P :=
    ((hS_mem i).const_mul 2).integrable_mul hdiff_mem
  have hdiff_cond : P[fun ω ↦ S j ω - S i ω | ℱ i] =ᵐ[P] 0 := by
    have h1 := condExp_sub ((hS_mem j).integrable one_le_two)
      ((hS_mem i).integrable one_le_two) (ℱ i)
    have hself : P[S i | ℱ i] = S i :=
      condExp_of_stronglyMeasurable (ℱ.le i) (hS_sm i) ((hS_mem i).integrable one_le_two)
    have heq : (fun ω ↦ S j ω - S i ω) = S j - S i := rfl
    filter_upwards [h1, hS_mart.condExp_ae_eq hij] with ω ha hm
    simp only [Pi.zero_apply]; rw [heq, ha]; simp only [Pi.sub_apply]; rw [hm, hself, sub_self]
  have hcross_cond : P[fun ω ↦ (2 * S i ω) * (S j ω - S i ω) | ℱ i] =ᵐ[P] 0 :=
    (condExp_mul_of_stronglyMeasurable_left ((hS_sm i).const_mul 2)
      hcross_int (hdiff_mem.integrable one_le_two)).trans
      (hdiff_cond.mono fun _ hω ↦ by simp [hω])
  have hself : P[fun ω ↦ S i ω ^ 2 | ℱ i] = fun ω ↦ S i ω ^ 2 :=
    condExp_of_stronglyMeasurable (ℱ.le i) ((continuous_pow 2).comp_stronglyMeasurable (hS_sm i))
      (hS_mem i).integrable_sq
  have hadd1 := condExp_add ((hS_mem i).integrable_sq.add hcross_int) hdiff_mem.integrable_sq (ℱ i)
  have hadd2 := condExp_add (hS_mem i).integrable_sq hcross_int (ℱ i)
  filter_upwards [hadd1, hadd2, hcross_cond,
    condExp_nonneg (μ := P) (m := ℱ i) (.of_forall fun _ ↦ sq_nonneg (S j _ - S i _))]
    with ω ha1 ha2 hc hn
  simp only [Pi.add_apply, Pi.zero_apply] at ha1 ha2 hc hn; rw [ha1, ha2, hself, hc]; linarith

private lemma integral_pow_four_le_of_bdd_jump {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {X : ℕ → Ω → ℝ}
    {N : ℕ} {M B : ℝ} (hM : 0 ≤ M) (hB : 0 ≤ B)
    (hX_sm : ∀ k, StronglyMeasurable[ℱ (k + 1)] (X k))
    (hX_cond : ∀ k, P[X k | ℱ k] =ᵐ[P] 0)
    (hX_bdd : ∀ k, ∀ᵐ ω ∂P, |X k ω| ≤ M)
    (hV_bdd : ∀ᵐ ω ∂P, ∑ k ∈ Finset.range N, (P[fun ω' ↦ X k ω' ^ 2 | ℱ k]) ω ≤ B)
    (hU_le : ∫ ω, partialSups (fun r ω' ↦ (∑ k ∈ Finset.range r, X k ω') ^ 2) N ω ∂P ≤ 4 * B) :
    ∫ ω, (∑ k ∈ Finset.range N, X k ω) ^ 4 ∂P ≤ 32 * B ^ 2 + 3 * M ^ 2 * B := by
  let S : ℕ → Ω → ℝ := fun r ω ↦ ∑ k ∈ Finset.range r, X k ω
  let U : Ω → ℝ := partialSups (fun r ω' ↦ S r ω' ^ 2) N
  let v : ℕ → Ω → ℝ := fun k ω ↦ max 0 ((P[fun ω' ↦ X k ω' ^ 2 | ℱ k]) ω)
  have hX_amb (k : ℕ) : StronglyMeasurable (X k) := (hX_sm k).mono (ℱ.le (k + 1))
  have hX_mem (k : ℕ) : MemLp (X k) 2 P := memLp_of_sm_ae_bdd M (hX_amb k) (hX_bdd k) 2
  have hS_sm (r : ℕ) : StronglyMeasurable[ℱ r] (S r) :=
    Finset.stronglyMeasurable_fun_sum _ fun k hk ↦
      (hX_sm k).mono (ℱ.mono (Nat.succ_le_of_lt (Finset.mem_range.mp hk)))
  have hS_amb (r : ℕ) : StronglyMeasurable (S r) := (hS_sm r).mono (ℱ.le r)
  have hS_bdd (r : ℕ) : ∀ᵐ ω ∂P, |S r ω| ≤ (r : ℝ) * M := by
    filter_upwards [eventually_all.mpr fun k : Fin r ↦ hX_bdd k.1] with ω hω
    calc |S r ω| ≤ ∑ k ∈ Finset.range r, |X k ω| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ _ ∈ Finset.range r, M := Finset.sum_le_sum fun k hk ↦ hω ⟨k, Finset.mem_range.mp hk⟩
      _ = (r : ℝ) * M := by simp
  have hv_ae (k : ℕ) : v k =ᵐ[P] P[fun ω' ↦ X k ω' ^ 2 | ℱ k] :=
    (condExp_nonneg (μ := P) (m := ℱ k) (.of_forall fun _ ↦ sq_nonneg _)).mono
      fun _ hω ↦ max_eq_right hω
  have hU_int_mem : MemLp U 2 P := by
    dsimp only [U]; rw [partialSups_apply]
    exact Finset.sup'_induction _ _ (p := fun f ↦ MemLp f 2 P) (fun _ hf _ hg ↦ hf.sup hg)
      fun r _ ↦ memLp_two_pow_of_bdd (hS_amb r) (hS_bdd r) 2
  have hstep_all (r : ℕ) :
      Integrable (fun ω ↦ (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω) P ∧
        ∫ ω, (S (r + 1) ω ^ 4 - S r ω ^ 4) ∂P ≤
          ∫ ω, (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω ∂P := by
    have hi_pow (a b : ℕ) := integrable_pow_mul_pow_of_bdd (mul_nonneg (Nat.cast_nonneg r) hM)
      (hS_amb r) (hX_amb r) (hS_bdd r) (hX_bdd r) a b
    have hcoeff_sm : StronglyMeasurable[ℱ r] (fun ω ↦ 8 * S r ω ^ 2 + 3 * M ^ 2) :=
      (((continuous_pow 2).comp_stronglyMeasurable (hS_sm r)).const_mul 8).add
        stronglyMeasurable_const
    have hprod_int : Integrable (fun ω ↦ (8 * S r ω ^ 2 + 3 * M ^ 2) * X r ω ^ 2) P :=
      (((hi_pow 2 2).const_mul 8).add ((hi_pow 0 2).const_mul (3 * M ^ 2))).congr
        (.of_forall fun ω ↦ by simp only [Pi.add_apply, pow_zero, one_mul]; ring)
    have hpull : P[fun ω ↦ (8 * S r ω ^ 2 + 3 * M ^ 2) * X r ω ^ 2 | ℱ r] =ᵐ[P]
        fun ω ↦ (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω := by
      have hprod_eq : (fun ω ↦ (8 * S r ω ^ 2 + 3 * M ^ 2) * X r ω ^ 2) =
          (fun ω ↦ 8 * S r ω ^ 2 + 3 * M ^ 2) * fun ω ↦ X r ω ^ 2 := rfl
      have hp := condExp_mul_of_stronglyMeasurable_left hcoeff_sm (hprod_eq ▸ hprod_int)
        (hX_mem r).integrable_sq
      rw [hprod_eq]
      filter_upwards [hp, hv_ae r] with ω h1 h2
      dsimp only [Pi.mul_apply] at h1; rw [h1, h2]
    refine ⟨integrable_condExp.congr hpull, ?_⟩
    have hcube_sm : StronglyMeasurable[ℱ r] (fun ω ↦ 4 * S r ω ^ 3) :=
      ((continuous_pow 3).comp_stronglyMeasurable (hS_sm r)).const_mul 4
    have hcube_mem : MemLp (fun ω ↦ 4 * S r ω ^ 3) 2 P :=
      (memLp_two_pow_of_bdd (hS_amb r) (hS_bdd r) 3).const_mul 4
    have hcube_int : Integrable (fun ω ↦ (4 * S r ω ^ 3) * X r ω) P :=
      hcube_mem.integrable_mul (hX_mem r)
    have hcube_zero : ∫ ω, (4 * S r ω ^ 3) * X r ω ∂P = 0 := by
      let F : Ω → ℝ := fun ω ↦ 4 * S r ω ^ 3
      have hp : P[F * X r | ℱ r] =ᵐ[P] 0 :=
        (condExp_mul_of_stronglyMeasurable_left hcube_sm hcube_int
          ((hX_mem r).integrable one_le_two)).trans
          ((hX_cond r).mono fun _ hω ↦ by
            simp only [Pi.mul_apply, Pi.zero_apply] at hω ⊢; simp [hω])
      change ∫ ω, (F * X r) ω ∂P = 0
      rw [← integral_condExp (ℱ.le r), integral_congr_ae hp]; simp
    have hrem_int : Integrable (fun ω ↦ 6 * S r ω ^ 2 * X r ω ^ 2 +
        4 * S r ω * X r ω ^ 3 + X r ω ^ 4) P :=
      ((((hi_pow 2 2).const_mul 6).add ((hi_pow 1 3).const_mul 4)).add (hi_pow 0 4)).congr
        (.of_forall fun ω ↦ by simp only [Pi.add_apply, pow_zero, one_mul, pow_one]; ring)
    have hdiff_eq : (fun ω ↦ S (r + 1) ω ^ 4 - S r ω ^ 4) =
        (fun ω ↦ (4 * S r ω ^ 3) * X r ω) +
          (fun ω ↦ 6 * S r ω ^ 2 * X r ω ^ 2 + 4 * S r ω * X r ω ^ 3 + X r ω ^ 4) := by
      ext ω; have hs : S (r + 1) ω = S r ω + X r ω := Finset.sum_range_succ _ r
      simp only [Pi.add_apply, hs]; ring
    have hpt_ae : ∀ᵐ ω ∂P,
        6 * S r ω ^ 2 * X r ω ^ 2 + 4 * S r ω * X r ω ^ 3 + X r ω ^ 4 ≤
          (8 * S r ω ^ 2 + 3 * M ^ 2) * X r ω ^ 2 := by
      filter_upwards [hX_bdd r] with ω hω
      have h4 : 4 * S r ω * X r ω ≤ 2 * S r ω ^ 2 + 2 * M ^ 2 := by
        have habs : |S r ω * X r ω| ≤ |S r ω| * M := by
          rw [abs_mul]; exact mul_le_mul_of_nonneg_left hω (abs_nonneg _)
        nlinarith [le_abs_self (S r ω * X r ω), sq_abs (S r ω), sq_nonneg (|S r ω| - M)]
      have h1 : 4 * S r ω * X r ω ^ 3 ≤ (2 * S r ω ^ 2 + 2 * M ^ 2) * X r ω ^ 2 := by
        calc 4 * S r ω * X r ω ^ 3 = (4 * S r ω * X r ω) * X r ω ^ 2 := by ring
          _ ≤ (2 * S r ω ^ 2 + 2 * M ^ 2) * X r ω ^ 2 :=
            mul_le_mul_of_nonneg_right h4 (sq_nonneg _)
      have hsq : X r ω ^ 2 ≤ M ^ 2 := (sq_abs (X r ω)).symm ▸ pow_le_pow_left₀ (abs_nonneg _) hω 2
      have h2 : X r ω ^ 4 ≤ M ^ 2 * X r ω ^ 2 := by
        calc X r ω ^ 4 = X r ω ^ 2 * X r ω ^ 2 := by ring
          _ ≤ M ^ 2 * X r ω ^ 2 := mul_le_mul_of_nonneg_right hsq (sq_nonneg _)
      linarith
    calc ∫ ω, (S (r + 1) ω ^ 4 - S r ω ^ 4) ∂P
        = ∫ ω, (4 * S r ω ^ 3) * X r ω ∂P +
            ∫ ω, (6 * S r ω ^ 2 * X r ω ^ 2 + 4 * S r ω * X r ω ^ 3 + X r ω ^ 4) ∂P := by
          rw [hdiff_eq]; exact integral_add hcube_int hrem_int
      _ = ∫ ω, (6 * S r ω ^ 2 * X r ω ^ 2 + 4 * S r ω * X r ω ^ 3 + X r ω ^ 4) ∂P := by
          rw [hcube_zero, zero_add]
      _ ≤ ∫ ω, (8 * S r ω ^ 2 + 3 * M ^ 2) * X r ω ^ 2 ∂P :=
          integral_mono_ae hrem_int hprod_int hpt_ae
      _ = ∫ ω, (P[fun ω' ↦ (8 * S r ω' ^ 2 + 3 * M ^ 2) * X r ω' ^ 2 | ℱ r]) ω ∂P :=
          (integral_condExp (ℱ.le r)).symm
      _ = ∫ ω, (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω ∂P := integral_congr_ae hpull
  have htele : (fun ω ↦ S N ω ^ 4) =
      fun ω ↦ ∑ r ∈ Finset.range N, (S (r + 1) ω ^ 4 - S r ω ^ 4) := by
    ext ω; rw [Finset.sum_range_sub (fun r ↦ S r ω ^ 4) N]; simp [S]
  have hS4_int (r : ℕ) : Integrable (fun ω ↦ S r ω ^ 4) P := by
    simpa only [pow_zero, mul_one] using
      integrable_pow_mul_pow_of_bdd (mul_nonneg (Nat.cast_nonneg r) hM)
        (hS_amb r) (hX_amb r) (hS_bdd r) (hX_bdd r) 4 0
  have hsum_ae : ∀ᵐ ω ∂P, (∑ r ∈ Finset.range N, (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω) ≤
      8 * B * U ω + 3 * M ^ 2 * B := by
    have hV_ae : ∀ᵐ ω ∂P, ∑ r ∈ Finset.range N, v r ω ≤ B := by
      filter_upwards [hV_bdd, eventually_all.mpr fun r : Fin N ↦ hv_ae r.1] with ω hB' heq
      exact (Finset.sum_congr rfl fun r hr ↦ heq ⟨r, Finset.mem_range.mp hr⟩).trans_le hB'
    filter_upwards [hV_ae] with ω hVω
    calc ∑ r ∈ Finset.range N, (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω
        ≤ ∑ r ∈ Finset.range N, (8 * U ω + 3 * M ^ 2) * v r ω := by
          refine Finset.sum_le_sum fun r hr ↦ mul_le_mul_of_nonneg_right ?_ (le_max_left _ _)
          have hle_U : S r ω ^ 2 ≤ U ω := by
            dsimp only [U]; simp only [partialSups_apply, Finset.sup'_apply]
            exact Finset.le_sup' (f := fun k ↦ S k ω ^ 2)
              (Finset.mem_Iic.mpr (Finset.mem_range.mp hr).le)
          linarith
      _ = (8 * U ω + 3 * M ^ 2) * ∑ r ∈ Finset.range N, v r ω := (Finset.mul_sum _ _ _).symm
      _ ≤ (8 * U ω + 3 * M ^ 2) * B := by
          refine mul_le_mul_of_nonneg_left hVω ?_
          have hU_nn : 0 ≤ U ω := by
            dsimp only [U]; simp only [partialSups_apply, Finset.sup'_apply]
            exact (sq_nonneg (S 0 ω)).trans
              (Finset.le_sup' (f := fun k ↦ S k ω ^ 2) (Finset.mem_Iic.mpr (Nat.zero_le N)))
          positivity
      _ = 8 * B * U ω + 3 * M ^ 2 * B := by ring
  calc ∫ ω, S N ω ^ 4 ∂P
      = ∑ r ∈ Finset.range N, ∫ ω, (S (r + 1) ω ^ 4 - S r ω ^ 4) ∂P := by
        rw [htele]; exact integral_finsetSum _ fun r _ ↦ (hS4_int (r + 1)).sub (hS4_int r)
    _ ≤ ∑ r ∈ Finset.range N, ∫ ω, (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω ∂P :=
        Finset.sum_le_sum fun r _ ↦ (hstep_all r).2
    _ = ∫ ω, ∑ r ∈ Finset.range N, (8 * S r ω ^ 2 + 3 * M ^ 2) * v r ω ∂P :=
        (integral_finsetSum _ fun r _ ↦ (hstep_all r).1).symm
    _ ≤ ∫ ω, (8 * B * U ω + 3 * M ^ 2 * B) ∂P :=
        integral_mono_ae (integrable_finsetSum _ fun r _ ↦ (hstep_all r).1)
          (((hU_int_mem.integrable one_le_two).const_mul (8 * B)).add (integrable_const _)) hsum_ae
    _ = 8 * B * ∫ ω, U ω ∂P + 3 * M ^ 2 * B := by
        rw [integral_add ((hU_int_mem.integrable one_le_two).const_mul (8 * B))
          (integrable_const _), integral_const_mul, integral_const]; simp
    _ ≤ 8 * B * (4 * B) + 3 * M ^ 2 * B := by gcongr
    _ = 32 * B ^ 2 + 3 * M ^ 2 * B := by ring

/-- **Quartic maximal inequality for bounded-jump martingale differences with bounded predictable
quadratic variation**: if `X 0, ..., X (N - 1)` is a martingale difference sequence with
`|X k| ≤ M` a.e. (`0 ≤ M`) and `∑ k < N, P[(X k)^2 | ℱ k] ≤ B` a.e. (`0 ≤ B`), then
`E[(max_{r ≤ N} S_r^2)^2] ≤ 4 * (32 * B^2 + 3 * M^2 * B)`. -/
theorem integral_sq_partialSups_sq_le_of_bdd_jump {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {X : ℕ → Ω → ℝ}
    {N : ℕ} {M B : ℝ} (hM : 0 ≤ M) (hB : 0 ≤ B)
    (hX_sm : ∀ k < N, StronglyMeasurable[ℱ (k + 1)] (X k))
    (hX_cond : ∀ k < N, P[X k | ℱ k] =ᵐ[P] 0)
    (hX_bdd : ∀ k < N, ∀ᵐ ω ∂P, |X k ω| ≤ M)
    (hV_bdd : ∀ᵐ ω ∂P, ∑ k ∈ Finset.range N, (P[fun ω' ↦ X k ω' ^ 2 | ℱ k]) ω ≤ B) :
    ∫ ω, (partialSups (fun r ω' ↦ (∑ k ∈ Finset.range r, X k ω') ^ 2) N ω) ^ 2 ∂P ≤
      4 * (32 * B ^ 2 + 3 * M ^ 2 * B) := by
  let X' : ℕ → Ω → ℝ := fun k ω ↦ if k < N then X k ω else 0
  let S' : ℕ → Ω → ℝ := fun r ω ↦ ∑ k ∈ Finset.range r, X' k ω
  have hX'_sm (k : ℕ) : StronglyMeasurable[ℱ (k + 1)] (X' k) := by
    by_cases hk : k < N <;> [simpa [X', hk] using hX_sm k hk;
      simpa [X', hk] using stronglyMeasurable_const]
  have hX'_cond (k : ℕ) : P[X' k | ℱ k] =ᵐ[P] 0 := by
    by_cases hk : k < N
    · have heq : X' k = X k := funext fun ω ↦ by simp [X', hk]
      rw [heq]; exact hX_cond k hk
    · have heq : X' k = 0 := funext fun ω ↦ by simp [X', hk]
      rw [heq, condExp_zero]
  have hX'_bdd (k : ℕ) : ∀ᵐ ω ∂P, |X' k ω| ≤ M := by
    by_cases hk : k < N
    · exact (hX_bdd k hk).mono fun ω hω ↦ by simpa [X', hk] using hω
    · exact Eventually.of_forall fun ω ↦ by simp [X', hk, hM]
  obtain ⟨hS'_mart, hS'_sq_sub, hS'_bdd⟩ :=
    martingale_and_submartingale_sq_of_diff hX'_sm hX'_cond hX'_bdd
  have hS'_eq (r : ℕ) (hr : r ≤ N) (ω : Ω) : S' r ω = ∑ k ∈ Finset.range r, X k ω :=
    Finset.sum_congr rfl fun k hk ↦ by simp [X', (Finset.mem_range.mp hk).trans_le hr]
  have hpart_eq : partialSups (fun r ω' ↦ (∑ k ∈ Finset.range r, X k ω') ^ 2) N =
      partialSups (fun r ω' ↦ S' r ω' ^ 2) N := by
    ext ω; simp only [partialSups_apply, Finset.sup'_apply]
    exact Finset.sup'_congr _ rfl fun r hr ↦ by rw [hS'_eq r (Finset.mem_Iic.mp hr) ω]
  have hS_sq_int : ∫ ω, S' N ω ^ 2 ∂P ≤ B := by
    have h1 := integral_sq_sum_range_eq hX_sm
      (fun k hk ↦ memLp_of_sm_ae_bdd M ((hX_sm k hk).mono (ℱ.le (k + 1))) (hX_bdd k hk) 2) hX_cond
    have heq : (fun ω ↦ S' N ω ^ 2) = fun ω ↦ (∑ k ∈ Finset.range N, X k ω) ^ 2 := by
      ext ω; rw [hS'_eq N le_rfl ω]
    rw [heq, h1, ← integral_finsetSum _ fun _ _ ↦ integrable_condExp]
    exact (integral_mono_ae (integrable_finsetSum _ fun _ _ ↦ integrable_condExp)
      (integrable_const B) hV_bdd).trans_eq (by simp)
  have hU_le : ∫ ω, partialSups (fun r ω' ↦ S' r ω' ^ 2) N ω ∂P ≤ 4 * B := by
    rw [partialSups_sq_eq_sq_partialSups_norm]
    exact (hS'_mart.integral_sq_partialSups_norm_le N
      (memLp_of_sm_ae_bdd ((N : ℝ) * M) ((hS'_mart.stronglyAdapted N).mono (ℱ.le N))
        (hS'_bdd N) 2)).trans
      (mul_le_mul_of_nonneg_left (by simpa only [Real.norm_eq_abs, sq_abs] using hS_sq_int)
        (by norm_num))
  have hV'_bdd : ∀ᵐ ω ∂P, ∑ k ∈ Finset.range N, (P[fun ω' ↦ X' k ω' ^ 2 | ℱ k]) ω ≤ B := by
    have hall : ∀ k : Fin N, ∀ᵐ ω ∂P,
        (P[fun ω' ↦ X' k.1 ω' ^ 2 | ℱ k.1]) ω = (P[fun ω' ↦ X k.1 ω' ^ 2 | ℱ k.1]) ω :=
      fun k ↦ condExp_congr_ae (.of_forall fun ω' ↦ by simp [X', k.2])
    filter_upwards [hV_bdd, eventually_all.mpr hall] with ω hB' heq
    exact (Finset.sum_congr rfl fun k hk ↦ heq ⟨k, Finset.mem_range.mp hk⟩).trans_le hB'
  have h4 := integral_pow_four_le_of_bdd_jump hM hB hX'_sm hX'_cond hX'_bdd hV'_bdd hU_le
  rw [hpart_eq]
  refine (hS'_sq_sub.integral_sq_partialSups_le (fun _ ↦ .of_forall fun _ ↦ sq_nonneg _) N
    (memLp_two_pow_of_bdd ((hS'_mart.stronglyAdapted N).mono (ℱ.le N)) (hS'_bdd N) 2)).trans ?_
  refine mul_le_mul_of_nonneg_left ?_ (by norm_num)
  simpa only [show ∀ x : ℝ, (x ^ 2) ^ 2 = x ^ 4 from fun x ↦ by ring] using h4

/-- Markov tail consequence of `integral_sq_partialSups_sq_le_of_bdd_jump`. -/
theorem measureReal_exists_le_abs_sum_ge_le_of_bdd_jump {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {X : ℕ → Ω → ℝ}
    {N : ℕ} {M B η : ℝ} (hM : 0 ≤ M) (hB : 0 ≤ B) (hη : 0 < η)
    (hX_sm : ∀ k < N, StronglyMeasurable[ℱ (k + 1)] (X k))
    (hX_cond : ∀ k < N, P[X k | ℱ k] =ᵐ[P] 0)
    (hX_bdd : ∀ k < N, ∀ᵐ ω ∂P, |X k ω| ≤ M)
    (hV_bdd : ∀ᵐ ω ∂P, ∑ k ∈ Finset.range N, (P[fun ω' ↦ X k ω' ^ 2 | ℱ k]) ω ≤ B) :
    P.real {ω | ∃ r ≤ N, η ≤ |∑ k ∈ Finset.range r, X k ω|} ≤
      4 * (32 * B ^ 2 + 3 * M ^ 2 * B) / η ^ 4 := by
  let U : Ω → ℝ := fun ω ↦ (partialSups (fun r ω' ↦ (∑ k ∈ Finset.range r, X k ω') ^ 2) N ω) ^ 2
  have hU_mem : Integrable U P := by
    let X' : ℕ → Ω → ℝ := fun k ω ↦ if k < N then X k ω else 0
    have hX'_sm (k : ℕ) : StronglyMeasurable (X' k) := by
      by_cases hk : k < N
      · have heq : X' k = X k := funext fun ω ↦ by simp [X', hk]
        rw [heq]; exact (hX_sm k hk).mono (ℱ.le (k + 1))
      · have heq : X' k = fun _ ↦ 0 := funext fun ω ↦ by simp [X', hk]
        rw [heq]; exact stronglyMeasurable_const
    have hX'_bdd (k : ℕ) : ∀ᵐ ω ∂P, |X' k ω| ≤ M := by
      by_cases hk : k < N
      · exact (hX_bdd k hk).mono fun ω hω ↦ by simpa [X', hk] using hω
      · exact Eventually.of_forall fun ω ↦ by simp [X', hk, hM]
    have hS'_bdd (r : ℕ) : ∀ᵐ ω ∂P, |∑ k ∈ Finset.range r, X' k ω| ≤ (r : ℝ) * M := by
      filter_upwards [eventually_all.mpr fun k : Fin r ↦ hX'_bdd k.1] with ω hω
      calc |∑ k ∈ Finset.range r, X' k ω| ≤ ∑ k ∈ Finset.range r, |X' k ω| :=
            Finset.abs_sum_le_sum_abs _ _
        _ ≤ ∑ _ ∈ Finset.range r, M :=
            Finset.sum_le_sum fun k hk ↦ hω ⟨k, Finset.mem_range.mp hk⟩
        _ = (r : ℝ) * M := by simp
    have hU_eq : U =
        fun ω ↦ (partialSups (fun r ω' ↦ (∑ k ∈ Finset.range r, X' k ω') ^ 2) N ω) ^ 2 := by
      ext ω; dsimp only [U]; simp only [partialSups_apply, Finset.sup'_apply]; congr 1
      exact Finset.sup'_congr _ rfl fun r hr ↦ by
        congr 1; exact Finset.sum_congr rfl fun k hk ↦ by
          simp [X', (Finset.mem_range.mp hk).trans_le (Finset.mem_Iic.mp hr)]
    rw [hU_eq]; refine MemLp.integrable_sq ?_; rw [partialSups_apply]
    refine Finset.sup'_induction _ _ (p := fun f ↦ MemLp f 2 P) (fun _ hf _ hg ↦ hf.sup hg)
      fun r _ ↦ memLp_two_pow_of_bdd
        (Finset.stronglyMeasurable_fun_sum _ fun k _ ↦ hX'_sm k) (hS'_bdd r) 2
  have hsub : {ω | ∃ r ≤ N, η ≤ |∑ k ∈ Finset.range r, X k ω|} ⊆ {ω | η ^ 4 ≤ U ω} := by
    rintro ω ⟨r, hr, hηr⟩
    have h1 : η ^ 2 ≤ (∑ k ∈ Finset.range r, X k ω) ^ 2 := by
      rw [← sq_abs (∑ k ∈ Finset.range r, X k ω)]; exact pow_le_pow_left₀ hη.le hηr 2
    have h2 : (∑ k ∈ Finset.range r, X k ω) ^ 2 ≤
        partialSups (fun r' ω' ↦ (∑ k ∈ Finset.range r', X k ω') ^ 2) N ω := by
      simp only [partialSups_apply, Finset.sup'_apply]
      exact Finset.le_sup' (f := fun r' ↦ (∑ k ∈ Finset.range r', X k ω) ^ 2)
        (Finset.mem_Iic.mpr hr)
    change η ^ 4 ≤ (partialSups (fun r' ω' ↦ (∑ k ∈ Finset.range r', X k ω') ^ 2) N ω) ^ 2
    rw [show η ^ 4 = (η ^ 2) ^ 2 by ring]; exact pow_le_pow_left₀ (sq_nonneg η) (h1.trans h2) 2
  have hmarkov := mul_meas_ge_le_integral_of_nonneg (.of_forall fun _ ↦ sq_nonneg _) hU_mem (η ^ 4)
  refine (measureReal_mono hsub).trans ?_
  rw [le_div_iff₀' (pow_pos hη 4)]
  exact hmarkov.trans (integral_sq_partialSups_sq_le_of_bdd_jump hM hB hX_sm hX_cond hX_bdd hV_bdd)

end QuarticMaximalInequality

/-! ### 4. Continuous Centered Gaussian Limit Process -/

section GaussianLimitProcess

/-- Under hypothesis (H1) (`V n * ⟨M⟩_{τ(nt)} * V n^T → Vlim t` in probability) and
square-integrable increments, the limit matrix differences `Vlim t - Vlim s` (`s ≤ t`) are
positive semidefinite. -/
theorem posSemidef_sub_of_tendsto_predictableQuadVar {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {ℱ : Filtration ℕ mΩ} {d : ℕ}
    {M : ℕ → Ω → EuclideanSpace ℝ (Fin d)}
    (hM_L2 : ∀ k, MemLp (fun ω ↦ M (k + 1) ω - M k ω) 2 P)
    {V : ℕ → Matrix (Fin d) (Fin d) ℝ} {τ : ℝ≥0 → ℕ} (hτ_mono : Monotone τ)
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hH1 : ∀ (t : ℝ≥0) (a b : Fin d) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ P.real {ω | ε ≤ |(V n * predictableQuadVarMatrix M ℱ P
        (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) a b - Vlim t a b|}) atTop (𝓝 0)) :
    ∀ s t : ℝ≥0, s ≤ t → (Vlim t - Vlim s).PosSemidef := by
  intro s t hst
  let B : Matrix (Fin d) (Fin d) ℝ := Vlim t - Vlim s
  have happrox : ∀ ε : ℝ, 0 < ε →
      ∃ A : Matrix (Fin d) (Fin d) ℝ, A.PosSemidef ∧ ∀ a b : Fin d, |A a b - B a b| < ε := by
    intro ε hε
    let D (n : ℕ) (ω : Ω) : Matrix (Fin d) (Fin d) ℝ :=
      V n * (predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω -
        predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω) * (V n)ᵀ
    have hD_psd (n : ℕ) : ∀ᵐ ω ∂P, (D n ω).PosSemidef := by
      have hsub_ae := posSemidef_sub_predictableQuadVarMatrix_ae (M := M) (ℱ := ℱ) (P := P)
        (hτ_mono (mul_le_mul_of_nonneg_left hst (zero_le : (0 : ℝ≥0) ≤ n))) fun k _ ↦ hM_L2 k
      filter_upwards [hsub_ae] with ω hω
      simpa only [D, Matrix.conjTranspose_eq_transpose_of_trivial] using
        hω.mul_mul_conjTranspose_same (V n)
    have hD_prob (p : Fin d × Fin d) :
        Tendsto (fun n ↦ P.real {ω | ε ≤ |D n ω p.1 p.2 - B p.1 p.2|}) atTop (𝓝 0) := by
      have ht := hH1 t p.1 p.2 (ε / 2) (half_pos hε)
      have hs := hH1 s p.1 p.2 (ε / 2) (half_pos hε)
      refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_)
        (by simpa only [add_zero] using Tendsto.add ht hs)
      refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
      simp only [Set.mem_union, Set.mem_ofPred_eq] at hω ⊢
      by_contra hnot; push Not at hnot
      have hDeq : D n ω = V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ -
          V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ := by
        simp only [D, Matrix.mul_sub, Matrix.sub_mul]
      have htri : |D n ω p.1 p.2 - B p.1 p.2| ≤
          |(V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) p.1 p.2 -
            Vlim t p.1 p.2| +
          |(V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) p.1 p.2 -
            Vlim s p.1 p.2| := by
        rw [hDeq, Matrix.sub_apply, show B p.1 p.2 = Vlim t p.1 p.2 - Vlim s p.1 p.2 from rfl]
        have hsub : ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω *
            (V n)ᵀ) p.1 p.2 - (V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω *
            (V n)ᵀ) p.1 p.2) - (Vlim t p.1 p.2 - Vlim s p.1 p.2) =
            ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * t)) ω * (V n)ᵀ) p.1 p.2 -
              Vlim t p.1 p.2) -
            ((V n * predictableQuadVarMatrix M ℱ P (τ ((n : ℝ≥0) * s)) ω * (V n)ᵀ) p.1 p.2 -
              Vlim s p.1 p.2) := by ring
        rw [hsub]; exact abs_sub _ _
      linarith [hnot.1, hnot.2]
    have hsum_prob : Tendsto (fun n ↦ ∑ p : Fin d × Fin d,
        P.real {ω | ε ≤ |D n ω p.1 p.2 - B p.1 p.2|}) atTop (𝓝 0) := by
      simpa using tendsto_finsetSum Finset.univ fun p _ ↦ hD_prob p
    obtain ⟨n, hn⟩ := (hsum_prob.eventually (gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1))).exists
    have hbad_lt : P {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} < 1 := by
      have hle : P.real {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} < 1 :=
        calc P.real {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|}
            = P.real (⋃ p : Fin d × Fin d, {ω | ε ≤ |D n ω p.1 p.2 - B p.1 p.2|}) := by
              congr 1; ext ω; simp
          _ ≤ ∑ p : Fin d × Fin d, P.real {ω | ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} :=
              measureReal_iUnion_fintype_le _
          _ < 1 := hn
      rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, ← ENNReal.ofReal_one]
      exact (ENNReal.ofReal_lt_ofReal_iff zero_lt_one).mpr hle
    have hgood_nonempty : ({ω | (D n ω).PosSemidef} ∩
        {ω | ∀ p : Fin d × Fin d, |D n ω p.1 p.2 - B p.1 p.2| < ε}).Nonempty := by
      by_contra hemp; rw [Set.not_nonempty_iff_eq_empty] at hemp
      have hsub : Set.univ ⊆ {ω | ¬ (D n ω).PosSemidef} ∪
          {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} := fun ω _ ↦ by
        by_cases hpsd : (D n ω).PosSemidef
        · right; by_contra hnot; simp only [Set.mem_ofPred_eq, not_exists, not_le] at hnot
          exact Set.eq_empty_iff_forall_notMem.mp hemp ω ⟨hpsd, hnot⟩
        · exact Or.inl hpsd
      have h1 : (1 : ℝ≥0∞) ≤ P {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} := by
        calc (1 : ℝ≥0∞) = P Set.univ := measure_univ.symm
          _ ≤ P {ω | ¬ (D n ω).PosSemidef} +
              P {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} :=
            (measure_mono hsub).trans (measure_union_le _ _)
          _ = P {ω | ∃ p : Fin d × Fin d, ε ≤ |D n ω p.1 p.2 - B p.1 p.2|} := by
            rw [ae_iff.mp (hD_psd n), zero_add]
      exact h1.not_gt hbad_lt
    obtain ⟨ω, hω_psd, hω_close⟩ := hgood_nonempty
    exact ⟨D n ω, hω_psd, fun a b ↦ hω_close (a, b)⟩
  have hB_symm : B.IsHermitian := by
    ext a b; simp only [Matrix.conjTranspose_apply, star_trivial]
    refine eq_of_abs_sub_le_all fun ε hε ↦ ?_
    obtain ⟨A, hA_psd, hA_close⟩ := happrox (ε / 2) (half_pos hε)
    have hAsymm : A b a = A a b := by simpa using congrFun (congrFun hA_psd.isHermitian a) b
    have htri : |B b a - B a b| ≤ |A b a - B b a| + |A a b - B a b| := by
      rw [show B b a - B a b = (A a b - B a b) - (A b a - B b a) by rw [hAsymm]; ring]
      exact (abs_sub _ _).trans_eq (add_comm _ _)
    linarith [hA_close b a, hA_close a b]
  refine Matrix.PosSemidef.of_dotProduct_mulVec_nonneg hB_symm fun x ↦ ?_
  by_contra hneg; push Not at hneg
  let Sx : ℝ := (∑ a : Fin d, |x a|) ^ 2 + 1
  have hSx : 0 < Sx := by positivity
  let ε : ℝ := (-(star x ⬝ᵥ B.mulVec x)) / (2 * Sx)
  have hε : 0 < ε := div_pos (neg_pos.mpr hneg) (by positivity)
  obtain ⟨A, hA_psd, hA_close⟩ := happrox ε hε
  have hA_quad : 0 ≤ star x ⬝ᵥ A.mulVec x := hA_psd.dotProduct_mulVec_nonneg x
  have hdiff : star x ⬝ᵥ A.mulVec x - star x ⬝ᵥ B.mulVec x ≤ ε * (∑ a : Fin d, |x a|) ^ 2 := by
    simp only [star_trivial, dotProduct, Matrix.mulVec, Finset.mul_sum, ← Finset.sum_sub_distrib]
    calc ∑ a : Fin d, ∑ b : Fin d, (x a * (A a b * x b) - x a * (B a b * x b))
        = ∑ a : Fin d, ∑ b : Fin d, x a * x b * (A a b - B a b) :=
          Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ by ring
      _ ≤ ∑ a : Fin d, ∑ b : Fin d, |x a| * |x b| * ε := by
          refine Finset.sum_le_sum fun a _ ↦ Finset.sum_le_sum fun b _ ↦ ?_
          have h1 : x a * x b * (A a b - B a b) ≤ |x a * x b * (A a b - B a b)| := le_abs_self _
          rw [abs_mul, abs_mul] at h1
          exact h1.trans (mul_le_mul_of_nonneg_left (hA_close a b).le (by positivity))
      _ = ε * (∑ a : Fin d, |x a|) ^ 2 := by
          rw [sq, Finset.sum_mul_sum, Finset.mul_sum]
          refine Finset.sum_congr rfl fun a _ ↦ ?_
          rw [Finset.mul_sum]; exact Finset.sum_congr rfl fun b _ ↦ by ring
  have hle_half : ε * (∑ a : Fin d, |x a|) ^ 2 < -(star x ⬝ᵥ B.mulVec x) := by
    calc ε * (∑ a : Fin d, |x a|) ^ 2 < ε * Sx :=
          mul_lt_mul_of_pos_left (by dsimp [Sx]; linarith) hε
      _ = (-(star x ⬝ᵥ B.mulVec x)) / 2 := by dsimp [ε]; field_simp
      _ < -(star x ⬝ᵥ B.mulVec x) := by linarith
  linarith

private lemma isCovarianceKernel_matrixMin {d : ℕ} (Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ)
    (hV0 : Vlim 0 = 0) (hV_psd : ∀ s t : ℝ≥0, s ≤ t → (Vlim t - Vlim s).PosSemidef) :
    IsCovarianceKernel (fun p q : Fin d × ℝ≥0 ↦ Vlim (min p.2 q.2) p.1 q.1) := by
  classical
  intro I
  let T : Finset ℝ≥0 := insert 0 (I.image Prod.snd)
  let m : ℕ := T.card - 1
  have hm : m + 1 = T.card :=
    Nat.sub_add_cancel (Finset.card_pos.mpr ⟨0, Finset.mem_insert_self 0 _⟩)
  let e : Fin (m + 1) ≃o T := (Fin.castOrderIso hm).trans (T.orderIsoOfFin rfl)
  have he0 : (e 0).1 = 0 := by
    have hle : e.symm ⟨0, Finset.mem_insert_self 0 _⟩ ≤ 0 := by
      by_contra hlt; push Not at hlt
      have h2 := e.strictMono hlt
      rw [OrderIso.apply_symm_apply] at h2
      exact (Subtype.coe_lt_coe.mpr h2).not_ge (zero_le : (0 : ℝ≥0) ≤ (e 0).1)
    rw [Fin.le_zero_iff] at hle
    exact congrArg Subtype.val ((OrderIso.symm_apply_eq e).mp hle).symm
  have htele : ∀ k : Fin (m + 1),
      Vlim (e k).1 = ∑ ℓ ∈ Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < k),
        (Vlim (e ℓ.succ).1 - Vlim (e ℓ.castSucc).1) :=
    Fin.induction (by simp [he0, hV0]) fun q ih ↦ by
      have hf : Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.succ) =
          insert q (Finset.univ.filter (fun ℓ : Fin m ↦ ℓ.castSucc < q.castSucc)) := by
        ext ℓ; simp [Fin.castSucc_lt_succ_iff, le_iff_eq_or_lt]
      rw [hf, Finset.sum_insert (by simp), ih, sub_add_cancel]
  have hsymm_V : ∀ t : ℝ≥0, (Vlim t).IsHermitian := fun t ↦ by
    have h := hV_psd 0 t zero_le; rw [hV0, sub_zero] at h; exact h.isHermitian
  refine Matrix.PosSemidef.of_dotProduct_mulVec_nonneg (Matrix.IsHermitian.ext fun p q ↦ ?_)
    fun c ↦ ?_
  · simp only [Matrix.of_apply, star_trivial]
    have h := (hsymm_V (min p.1.2 q.1.2)).apply q.1.1 p.1.1
    simp only [star_trivial] at h
    rw [min_comm q.1.2 p.1.2]
    exact h.symm
  · let k (p : I) : Fin (m + 1) :=
      e.symm ⟨p.1.2, Finset.mem_insert_of_mem (Finset.mem_image_of_mem Prod.snd p.2)⟩
    have hk_min (p q : I) : min p.1.2 q.1.2 = (e (min (k p) (k q))).1 := by
      rcases le_total (k p) (k q) with hpq | hqp
      · rw [min_eq_left hpq, min_eq_left (by simpa [k] using e.monotone hpq)]; simp [k]
      · rw [min_eq_right hqp, min_eq_right (by simpa [k] using e.monotone hqp)]; simp [k]
    have hquad :
        star c ⬝ᵥ (Matrix.of fun p q : I ↦ Vlim (min p.1.2 q.1.2) p.1.1 q.1.1).mulVec c =
          ∑ ℓ : Fin m,
            let w : Fin d → ℝ := fun a ↦
              ∑ p ∈ Finset.univ.filter (fun p : I ↦ p.1.1 = a ∧ ℓ.castSucc < k p), c p
            w ⬝ᵥ (Vlim (e ℓ.succ).1 - Vlim (e ℓ.castSucc).1).mulVec w := by
      simp only [star_trivial, dotProduct, Matrix.mulVec, Matrix.of_apply]
      have hterm (p q : I) : c p * (Vlim (min p.1.2 q.1.2) p.1.1 q.1.1 * c q) =
          ∑ ℓ : Fin m, if ℓ.castSucc < k p ∧ ℓ.castSucc < k q then
            c p * c q * (Vlim (e ℓ.succ).1 - Vlim (e ℓ.castSucc).1) p.1.1 q.1.1 else 0 := by
        rw [hk_min, htele (min (k p) (k q)), Matrix.sum_apply]
        simp only [Matrix.sub_apply]
        simp_rw [Finset.sum_mul, Finset.mul_sum, Finset.sum_filter, lt_min_iff]
        refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
        split_ifs
        · ring
        · simp
      have hlhs : (∑ p : I, c p * ∑ q : I, Vlim (min p.1.2 q.1.2) p.1.1 q.1.1 * c q) =
          ∑ ℓ : Fin m, ∑ p : I, ∑ q : I, if ℓ.castSucc < k p ∧ ℓ.castSucc < k q then
            c p * c q * (Vlim (e ℓ.succ).1 - Vlim (e ℓ.castSucc).1) p.1.1 q.1.1 else 0 := by
        simp_rw [Finset.mul_sum, hterm]
        conv_lhs => arg 2; ext p; rw [Finset.sum_comm]
        rw [Finset.sum_comm]
      rw [hlhs]
      refine Finset.sum_congr rfl fun ℓ _ ↦ ?_
      simp_rw [Finset.sum_filter]
      let f (a : Fin d) (p : I) : ℝ := if p.1.1 = a ∧ ℓ.castSucc < k p then c p else 0
      let M_ℓ : Matrix (Fin d) (Fin d) ℝ := Vlim (e ℓ.succ).1 - Vlim (e ℓ.castSucc).1
      have hgroup : (∑ a : Fin d, (∑ p : I, f a p) * ∑ b : Fin d, M_ℓ a b * ∑ q : I, f b q) =
          ∑ p : I, ∑ q : I, if ℓ.castSucc < k p ∧ ℓ.castSucc < k q then
            c p * c q * M_ℓ p.1.1 q.1.1 else 0 := by
        calc ∑ a : Fin d, (∑ p : I, f a p) * ∑ b : Fin d, M_ℓ a b * ∑ q : I, f b q
            = ∑ a : Fin d, ∑ p : I, f a p * ∑ b : Fin d, M_ℓ a b * ∑ q : I, f b q :=
              Finset.sum_congr rfl fun a _ ↦ Finset.sum_mul _ _ _
          _ = ∑ p : I, ∑ a : Fin d, ∑ b : Fin d, ∑ q : I, f a p * (M_ℓ a b * f b q) := by
              rw [Finset.sum_comm]
              refine Finset.sum_congr rfl fun p _ ↦ Finset.sum_congr rfl fun a _ ↦ ?_
              rw [Finset.mul_sum]; refine Finset.sum_congr rfl fun b _ ↦ ?_
              rw [Finset.mul_sum (s := Finset.univ) (a := M_ℓ a b), Finset.mul_sum]
          _ = ∑ p : I, ∑ q : I, ∑ a : Fin d, ∑ b : Fin d, f a p * (M_ℓ a b * f b q) := by
              refine Finset.sum_congr rfl fun p _ ↦ ?_
              conv_lhs => arg 2; ext a; rw [Finset.sum_comm]
              rw [Finset.sum_comm]
          _ = ∑ p : I, ∑ q : I, if ℓ.castSucc < k p ∧ ℓ.castSucc < k q then
                c p * c q * M_ℓ p.1.1 q.1.1 else 0 := by
              refine Finset.sum_congr rfl fun p _ ↦ Finset.sum_congr rfl fun q _ ↦ ?_
              rw [Finset.sum_eq_single p.1.1 (fun a _ ha ↦ Finset.sum_eq_zero fun b _ ↦ by
                simp [f, Ne.symm ha]) (fun h ↦ (h (Finset.mem_univ _)).elim)]
              rw [Finset.sum_eq_single q.1.1 (fun b _ hb ↦ by simp [f, Ne.symm hb])
                (fun h ↦ (h (Finset.mem_univ _)).elim)]
              by_cases hp : ℓ.castSucc < k p <;> by_cases hq : ℓ.castSucc < k q <;>
                simp [f, hp, hq]
              ring
      exact hgroup.symm
    rw [hquad]
    refine Finset.sum_nonneg fun ℓ _ ↦ ?_
    simpa only [star_trivial] using (hV_psd (e ℓ.castSucc).1 (e ℓ.succ).1
      (Subtype.coe_le_coe.mpr (e.monotone ℓ.castSucc_le_succ))).dotProduct_mulVec_nonneg _

private lemma two_mul_abs_le_diag_add_diag_of_posSemidef {d : ℕ}
    {A : Matrix (Fin d) (Fin d) ℝ} (hA : A.PosSemidef) (a b : Fin d) :
    2 * |A a b| ≤ A a a + A b b := by
  have hsymm : A b a = A a b := by
    simpa only [Matrix.conjTranspose_apply, star_trivial] using
      congrFun (congrFun hA.isHermitian a) b
  have hquad (c : ℝ) : 0 ≤ A a a + 2 * c * A a b + c ^ 2 * A b b := by
    let x : Fin d → ℝ := Pi.single a 1 + Pi.single b c
    have hx := hA.dotProduct_mulVec_nonneg x
    have hval : star x ⬝ᵥ A.mulVec x = A a a + 2 * c * A a b + c ^ 2 * A b b := by
      simp only [x, star_trivial, dotProduct, Matrix.mulVec, Pi.add_apply, Pi.single_apply,
        add_mul, mul_add, ite_mul, zero_mul, one_mul, mul_ite, mul_zero,
        Finset.sum_add_distrib, Finset.sum_ite_eq', Finset.mem_univ, ↓reduceIte]
      rw [hsymm]; ring
    linarith
  have hpos := hquad 1
  have hneg := hquad (-1)
  exact le_of_not_gt fun h ↦ by
    rcases abs_cases (A a b) with ⟨h1, _⟩ | ⟨h1, _⟩ <;> linarith

private lemma abs_entry_le_trace_of_posSemidef {d : ℕ}
    {A : Matrix (Fin d) (Fin d) ℝ} (hA : A.PosSemidef) (a b : Fin d) :
    |A a b| ≤ ∑ i : Fin d, A i i := by
  have hdiag (i : Fin d) : A i i ≤ ∑ j : Fin d, A j j :=
    Finset.single_le_sum (fun j _ ↦ hA.diag_nonneg (i := j)) (Finset.mem_univ i)
  linarith [two_mul_abs_le_diag_add_diag_of_posSemidef hA a b, hdiag a, hdiag b]

private lemma posSemidef_of_tendsto {d : ℕ} {α : Type*} {l : Filter α} [l.NeBot]
    {F : α → Matrix (Fin d) (Fin d) ℝ} {L : Matrix (Fin d) (Fin d) ℝ}
    (hF : Tendsto F l (𝓝 L)) (hF_psd : ∀ᶠ t in l, (F t).PosSemidef) :
    L.PosSemidef := by
  have hL_herm : L.IsHermitian := by
    ext a b; simp only [Matrix.conjTranspose_apply, star_trivial]
    have hba : Tendsto (fun t ↦ F t b a) l (𝓝 (L b a)) :=
      (continuous_apply a).continuousAt.tendsto.comp
        ((continuous_apply b).continuousAt.tendsto.comp hF)
    have hab : Tendsto (fun t ↦ F t a b) l (𝓝 (L a b)) :=
      (continuous_apply b).continuousAt.tendsto.comp
        ((continuous_apply a).continuousAt.tendsto.comp hF)
    have hev : (fun t ↦ F t b a) =ᶠ[l] (fun t ↦ F t a b) := by
      filter_upwards [hF_psd] with t ht
      simpa only [Matrix.conjTranspose_apply, star_trivial] using
        congrFun (congrFun ht.isHermitian a) b
    exact tendsto_nhds_unique (hba.congr' hev) hab
  refine Matrix.PosSemidef.of_dotProduct_mulVec_nonneg hL_herm fun x ↦ ?_
  have hcont : Continuous (fun M : Matrix (Fin d) (Fin d) ℝ ↦ star x ⬝ᵥ M.mulVec x) := by
    simp only [star_trivial, dotProduct, Matrix.mulVec]; fun_prop
  exact ge_of_tendsto (hcont.continuousAt.tendsto.comp hF)
    (hF_psd.mono fun _ ht ↦ ht.dotProduct_mulVec_nonneg x)

private lemma tendsto_of_trace_bddAbove {d : ℕ}
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hV_psd : ∀ s t : ℝ≥0, s ≤ t → (Vlim t - Vlim s).PosSemidef)
    {clock : ℝ≥0 → ℝ≥0} (hclock_eq : ∀ t, (clock t : ℝ) = ∑ a : Fin d, Vlim t a a)
    (hclock_mono : Monotone clock) (hbdd : BddAbove (Set.range clock)) :
    ∃ V_inf : Matrix (Fin d) (Fin d) ℝ, Tendsto Vlim atTop (𝓝 V_inf) := by
  let clockR : ℝ≥0 → ℝ := fun t ↦ (clock t : ℝ)
  have hbdd_r : BddAbove (Set.range clockR) := by
    obtain ⟨M, hM⟩ := hbdd
    exact ⟨(M : ℝ), by rintro _ ⟨t, rfl⟩; exact NNReal.coe_le_coe.mpr (hM ⟨t, rfl⟩)⟩
  let L : ℝ := sSup (Set.range clockR)
  have h_entry (a b : Fin d) : ∃ c : ℝ, Tendsto (fun t ↦ Vlim t a b) atTop (𝓝 c) := by
    have hcauchy : Cauchy (atTop.map (fun t ↦ Vlim t a b)) := by
      rw [Metric.cauchy_iff]; refine ⟨inferInstance, fun ε hε ↦ ?_⟩
      obtain ⟨_, ⟨t₀, rfl⟩, ht₀⟩ :=
        exists_lt_of_lt_csSup (Set.range_nonempty clockR) (sub_lt_self L hε)
      refine ⟨(fun t ↦ Vlim t a b) '' Set.Ici t₀, image_mem_map (Ici_mem_atTop t₀), ?_⟩
      rintro _ ⟨t₁, ht₁, rfl⟩ _ ⟨t₂, ht₂, rfl⟩
      have hbound {u v : ℝ≥0} (h₀ : t₀ ≤ u) (huv : u ≤ v) :
          |Vlim v a b - Vlim u a b| ≤ L - clockR t₀ := by
        have h1 := abs_entry_le_trace_of_posSemidef (hV_psd u v huv) a b
        have htr_eq : ∑ i : Fin d, (Vlim v - Vlim u) i i = clockR v - clockR u := by
          simp only [Matrix.sub_apply, Finset.sum_sub_distrib, clockR, hclock_eq]
        rw [htr_eq, Matrix.sub_apply] at h1
        have hvL : clockR v ≤ L := le_csSup hbdd_r ⟨v, rfl⟩
        have h₀u : clockR t₀ ≤ clockR u := NNReal.coe_le_coe.mpr (hclock_mono h₀)
        linarith
      rw [Real.dist_eq]
      rcases le_total t₁ t₂ with h12 | h21
      · rw [abs_sub_comm]; exact (hbound ht₁ h12).trans_lt (by linarith)
      · exact (hbound ht₂ h21).trans_lt (by linarith)
    exact CompleteSpace.complete hcauchy
  choose V_inf_fn hV_inf_fn using h_entry
  exact ⟨Matrix.of V_inf_fn, tendsto_pi_nhds.mpr fun a ↦ tendsto_pi_nhds.mpr fun b ↦ hV_inf_fn a b⟩

private lemma exists_diagLipschitz_reparam {d : ℕ}
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hV0 : Vlim 0 = 0)
    (hV_psd : ∀ s t : ℝ≥0, s ≤ t → (Vlim t - Vlim s).PosSemidef)
    (hV_cont : Continuous Vlim) :
    ∃ (clock : ℝ≥0 → ℝ≥0) (W : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ),
      Continuous clock ∧ clock 0 = 0 ∧ Monotone clock ∧
      W 0 = 0 ∧ (∀ t : ℝ≥0, W (clock t) = Vlim t) ∧
      (∀ u v : ℝ≥0, u ≤ v → (W v - W u).PosSemidef) ∧
      (∀ u v : ℝ≥0, ∀ a : Fin d, |W v a a - W u a a| ≤ dist u v) := by
  classical
  have hclock_nn (t : ℝ≥0) : 0 ≤ ∑ a : Fin d, Vlim t a a :=
    Finset.sum_nonneg fun a _ ↦ by
      have h := (hV_psd 0 t zero_le).diag_nonneg (i := a)
      simpa only [Matrix.sub_apply, hV0, Matrix.zero_apply, sub_zero] using h
  let clock : ℝ≥0 → ℝ≥0 := fun t ↦ ⟨∑ a : Fin d, Vlim t a a, hclock_nn t⟩
  have hclock_coe (t : ℝ≥0) : (clock t : ℝ) = ∑ a : Fin d, Vlim t a a := rfl
  have hclock_cont : Continuous clock := Continuous.subtype_mk (by fun_prop) _
  have hclock0 : clock 0 = 0 := by
    ext; simp only [hclock_coe, hV0, Matrix.zero_apply, Finset.sum_const_zero, NNReal.coe_zero]
  have hclock_mono : Monotone clock := fun s t hst ↦ by
    rw [← NNReal.coe_le_coe, hclock_coe, hclock_coe]
    refine Finset.sum_le_sum fun a _ ↦ ?_
    have h := (hV_psd s t hst).diag_nonneg (i := a)
    simp only [Matrix.sub_apply, sub_nonneg] at h; exact h
  have hplateau {t₁ t₂ : ℝ≥0} (h12 : t₁ ≤ t₂) (hclock_eq : clock t₁ = clock t₂) :
      Vlim t₁ = Vlim t₂ := by
    ext a b
    have h1 := abs_entry_le_trace_of_posSemidef (hV_psd t₁ t₂ h12) a b
    have htr : ∑ i : Fin d, (Vlim t₂ - Vlim t₁) i i = 0 := by
      simp only [Matrix.sub_apply, Finset.sum_sub_distrib, ← hclock_coe, hclock_eq, sub_self]
    rw [htr, Matrix.sub_apply] at h1
    linarith [abs_nonpos_iff.mp h1]
  have hex_lim : BddAbove (Set.range clock) →
      ∃ V_inf : Matrix (Fin d) (Fin d) ℝ, Tendsto Vlim atTop (𝓝 V_inf) :=
    tendsto_of_trace_bddAbove hV_psd hclock_coe hclock_mono
  let V_inf : Matrix (Fin d) (Fin d) ℝ :=
    if hbdd : BddAbove (Set.range clock) then (hex_lim hbdd).choose else 0
  have hV_inf_tendsto {u : ℝ≥0} (hu : ¬ ∃ t, u ≤ clock t) : Tendsto Vlim atTop (𝓝 V_inf) := by
    have hbdd : BddAbove (Set.range clock) :=
      ⟨u, by rintro _ ⟨t, rfl⟩; by_contra hlt; push Not at hlt; exact hu ⟨t, hlt.le⟩⟩
    change Tendsto Vlim atTop
      (𝓝 (if h : BddAbove (Set.range clock) then (hex_lim h).choose else 0))
    rw [dite_eq_left hbdd]; exact (hex_lim hbdd).choose_spec
  let τclock : ℝ≥0 → ℝ≥0 := fun u ↦ sInf {t : ℝ≥0 | u ≤ clock t}
  let W : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ :=
    fun u ↦ if ∃ t, u ≤ clock t then Vlim (τclock u) else V_inf
  have hclock_τclock {u : ℝ≥0} (hu : ∃ t, u ≤ clock t) : clock (τclock u) = u := by
    have hclosed : IsClosed {t : ℝ≥0 | u ≤ clock t} := isClosed_Ici.preimage hclock_cont
    refine le_antisymm ?_ (hclosed.csInf_mem hu (OrderBot.bddBelow _))
    rcases eq_or_lt_of_le (zero_le : (0 : ℝ≥0) ≤ τclock u) with h0 | hpos
    · rw [← h0, hclock0]; exact zero_le
    · let tseq : ℕ → ℝ≥0 := fun n ↦ ((n : ℝ≥0) / ((n : ℝ≥0) + 1)) * τclock u
      have htseq_le (n : ℕ) : clock (tseq n) ≤ u := by
        have hfrac : (n : ℝ≥0) / ((n : ℝ≥0) + 1) < 1 := by
          rw [div_lt_one (by positivity)]; exact_mod_cast Nat.lt_succ_self n
        have hlt : tseq n < τclock u := by
          simpa only [one_mul] using mul_lt_mul_of_pos_right hfrac hpos
        by_contra hgt; push Not at hgt
        exact hlt.not_ge (csInf_le (OrderBot.bddBelow _) hgt.le)
      have htseq_tendsto : Tendsto tseq atTop (𝓝 (τclock u)) := by
        have hfrac_r : Tendsto (fun n : ℕ ↦ (n : ℝ) / ((n : ℝ) + 1)) atTop (𝓝 1) := by
          have h1 : (fun n : ℕ ↦ (n : ℝ) / ((n : ℝ) + 1)) =
              fun n : ℕ ↦ 1 - 1 / ((n : ℝ) + 1) := by
            ext n
            have hn1 : (n : ℝ) + 1 ≠ 0 := by positivity
            field_simp; ring
          rw [h1]
          have hsub : Tendsto (fun n : ℕ ↦ (1 : ℝ) - 1 / ((n : ℝ) + 1)) atTop (𝓝 (1 - 0)) :=
            tendsto_const_nhds.sub tendsto_one_div_add_atTop_nhds_zero_nat
          simpa only [sub_zero] using hsub
        have hfrac_nn : Tendsto (fun n : ℕ ↦ (n : ℝ≥0) / ((n : ℝ≥0) + 1)) atTop (𝓝 1) := by
          rw [← NNReal.tendsto_coe]; simpa using hfrac_r
        simpa only [tseq, one_mul] using hfrac_nn.mul tendsto_const_nhds
      exact le_of_tendsto (hclock_cont.continuousAt.tendsto.comp htseq_tendsto)
        (.of_forall htseq_le)
  have hW0 : W 0 = 0 := by
    have hτ0 : τclock 0 = 0 :=
      le_antisymm (csInf_le (OrderBot.bddBelow _) (zero_le : (0 : ℝ≥0) ≤ clock 0)) zero_le
    simp [W, hτ0, hV0]
  have hW_comp (t : ℝ≥0) : W (clock t) = Vlim t := by
    have ht : ∃ s, clock t ≤ clock s := ⟨t, le_rfl⟩
    have hτ_le : τclock (clock t) ≤ t :=
      csInf_le (OrderBot.bddBelow _) (le_rfl : clock t ≤ clock t)
    simp only [W, ht, ↓reduceIte]; exact hplateau hτ_le (hclock_τclock ht)
  have hW_psd (u v : ℝ≥0) (huv : u ≤ v) : (W v - W u).PosSemidef := by
    by_cases hv : ∃ t, v ≤ clock t
    · have hu : ∃ t, u ≤ clock t := let ⟨t, ht⟩ := hv; ⟨t, huv.trans ht⟩
      simp only [W, hv, hu, ↓reduceIte]
      exact hV_psd (τclock u) (τclock v)
        (csInf_le_csInf (OrderBot.bddBelow _) hv fun t ht ↦ huv.trans ht)
    · by_cases hu : ∃ t, u ≤ clock t
      · simp only [W, hv, hu, ↓reduceIte]
        exact posSemidef_of_tendsto ((hV_inf_tendsto hv).sub tendsto_const_nhds)
          (eventually_atTop.mpr ⟨τclock u, fun t ht ↦ hV_psd (τclock u) t ht⟩)
      · simp only [W, hv, hu, ↓reduceIte, sub_self]; exact Matrix.PosSemidef.zero
  have hW_diag (u v : ℝ≥0) (a : Fin d) : |W v a a - W u a a| ≤ dist u v := by
    wlog huv : u ≤ v generalizing u v
    · rw [abs_sub_comm, dist_comm]; exact this v u (le_of_not_ge huv)
    have hdiff_nn (b : Fin d) : 0 ≤ W v b b - W u b b := by
      have h := (hW_psd u v huv).diag_nonneg (i := b); simpa only [Matrix.sub_apply] using h
    have hle_sum : |W v a a - W u a a| ≤ ∑ b : Fin d, (W v b b - W u b b) := by
      rw [abs_of_nonneg (hdiff_nn a)]
      exact Finset.single_le_sum (fun b _ ↦ hdiff_nn b) (Finset.mem_univ a)
    have hsum_le : ∑ b : Fin d, (W v b b - W u b b) ≤ dist u v := by
      rw [NNReal.dist_eq, abs_sub_comm,
        abs_of_nonneg (sub_nonneg.mpr (NNReal.coe_le_coe.mpr huv))]
      by_cases hv : ∃ t, v ≤ clock t
      · have hu : ∃ t, u ≤ clock t := let ⟨t, ht⟩ := hv; ⟨t, huv.trans ht⟩
        have hsum_u : ∑ b : Fin d, W u b b = (u : ℝ) := by
          simp only [W, hu, ↓reduceIte, ← hclock_coe, hclock_τclock hu]
        have hsum_v : ∑ b : Fin d, W v b b = (v : ℝ) := by
          simp only [W, hv, ↓reduceIte, ← hclock_coe, hclock_τclock hv]
        rw [Finset.sum_sub_distrib, hsum_v, hsum_u]
      · by_cases hu : ∃ t, u ≤ clock t
        · have hsum_u : ∑ b : Fin d, W u b b = (u : ℝ) := by
            simp only [W, hu, ↓reduceIte, ← hclock_coe, hclock_τclock hu]
          have hsum_v : ∑ b : Fin d, W v b b ≤ (v : ℝ) := by
            simp only [W, hv, ↓reduceIte]
            have hcont : Continuous (fun M : Matrix (Fin d) (Fin d) ℝ ↦ ∑ b : Fin d, M b b) := by
              change Continuous (fun M : Fin d → Fin d → ℝ ↦ ∑ b : Fin d, M b b); fun_prop
            refine le_of_tendsto (hcont.continuousAt.tendsto.comp (hV_inf_tendsto hv))
              (.of_forall fun t ↦ ?_)
            dsimp only [Function.comp_apply]
            rw [← hclock_coe, NNReal.coe_le_coe]
            by_contra hlt; push Not at hlt; exact hv ⟨t, hlt.le⟩
          rw [Finset.sum_sub_distrib, hsum_u]; linarith
        · simp only [W, hv, hu, ↓reduceIte, sub_self, Finset.sum_const_zero]
          exact sub_nonneg.mpr (NNReal.coe_le_coe.mpr huv)
    exact hle_sum.trans hsum_le
  exact ⟨clock, W, hclock_cont, hclock0, hclock_mono, hW0, hW_comp, hW_psd, hW_diag⟩

private lemma kolmogorovMoment_gaussianProcessCoord {d : ℕ}
    {W : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hW_psd : ∀ u v : ℝ≥0, u ≤ v → (W v - W u).PosSemidef)
    (hK_G : IsCovarianceKernel (fun p q : Fin d × ℝ≥0 ↦ W (min p.2 q.2) p.1 q.1))
    (hW_diag : ∀ u v : ℝ≥0, ∀ a : Fin d, |W v a a - W u a a| ≤ dist u v) (a : Fin d) :
    ∃ Y : ℝ≥0 → ((Fin d × ℝ≥0) → ℝ) → ℝ,
      IsModification (gaussianProcessLaw 0 _ hK_G) (fun t ω' ↦ ω' (a, t)) Y ∧
        ∀ ω', Continuous (Y · ω') := by
  let K_G : (Fin d × ℝ≥0) → (Fin d × ℝ≥0) → ℝ := fun p q ↦ W (min p.2 q.2) p.1 q.1
  let P' : Measure ((Fin d × ℝ≥0) → ℝ) := gaussianProcessLaw 0 K_G hK_G
  let G₀ : ℝ≥0 → ((Fin d × ℝ≥0) → ℝ) → ℝ := fun t ω' ↦ ω' (a, t)
  obtain ⟨Y, hY_mod, hY_cont, _, _, _⟩ :=
    exists_locallyHolder_modification_nnreal (Ω := (Fin d × ℝ≥0) → ℝ) (E := ℝ) (P := P') (X := G₀)
      (p := 4) (q := 2) one_lt_two fun _ _ ↦ by
    refine ⟨3, IsKolmogorovProcess.IsAEKolmogorovProcess
      (IsKolmogorovProcess.mk_of_secondCountableTopology
        (fun s ↦ measurable_pi_apply (a, s.1)) (fun s t ↦ ?_) (by norm_num) (by norm_num))⟩
    let Z : ((Fin d × ℝ≥0) → ℝ) → ℝ := fun ω' ↦ G₀ t.1 ω' - G₀ s.1 ω'
    have hgp := isGaussianProcess_eval_gaussianProcessLaw (0 : Fin d × ℝ≥0 → ℝ) K_G hK_G
    have hZ_gauss : HasGaussianLaw Z P' := hgp.hasGaussianLaw_fun_sub
    have hZ_mean : ∫ ω', Z ω' ∂P' = 0 := by
      rw [integral_sub (hgp.hasGaussianLaw_eval (a, t.1)).integrable
          (hgp.hasGaussianLaw_eval (a, s.1)).integrable,
        integral_eval_gaussianProcessLaw, integral_eval_gaussianProcessLaw]
      simp only [Pi.zero_apply, sub_self]
    have hW_diff : Var[Z; P'] = |W t.1 a a - W s.1 a a| := by
      have ht_mem : MemLp (fun ω' : (Fin d × ℝ≥0) → ℝ ↦ ω' (a, t.1)) 2 P' :=
        (hgp.hasGaussianLaw_eval (a, t.1)).memLp_two
      have hs_mem : MemLp (fun ω' : (Fin d × ℝ≥0) → ℝ ↦ ω' (a, s.1)) 2 P' :=
        (hgp.hasGaussianLaw_eval (a, s.1)).memLp_two
      have hvar_sub : Var[Z; P'] = Var[fun ω' ↦ ω' (a, t.1); P'] -
          2 * cov[fun ω' ↦ ω' (a, t.1), fun ω' ↦ ω' (a, s.1); P'] +
          Var[fun ω' ↦ ω' (a, s.1); P'] := variance_sub ht_mem hs_mem
      have hv_t : Var[fun ω' ↦ ω' (a, t.1); P'] = K_G (a, t.1) (a, t.1) := by
        rw [← covariance_self ht_mem.aemeasurable]
        exact covariance_eval_gaussianProcessLaw 0 K_G hK_G _ _
      have hv_s : Var[fun ω' ↦ ω' (a, s.1); P'] = K_G (a, s.1) (a, s.1) := by
        rw [← covariance_self hs_mem.aemeasurable]
        exact covariance_eval_gaussianProcessLaw 0 K_G hK_G _ _
      have hc_ts : cov[fun ω' ↦ ω' (a, t.1), fun ω' ↦ ω' (a, s.1); P'] = K_G (a, t.1) (a, s.1) :=
        covariance_eval_gaussianProcessLaw 0 K_G hK_G _ _
      rw [hvar_sub, hv_t, hv_s, hc_ts]
      dsimp only [K_G]
      rcases le_total s.1 t.1 with hst | hts
      · rw [min_self, min_self, min_eq_right hst, abs_of_nonneg (by
          have := (hW_psd s.1 t.1 hst).diag_nonneg (i := a); simp at this; linarith)]; ring
      · rw [min_self, min_self, min_eq_left hts, abs_sub_comm, abs_of_nonneg (by
          have := (hW_psd t.1 s.1 hts).diag_nonneg (i := a); simp at this; linarith)]; ring
    have hZ_law : HasLaw Z (gaussianReal 0 (|W t.1 a a - W s.1 a a|).toNNReal) P' := by
      have h := hZ_gauss.map_eq_gaussianReal; rw [hZ_mean, hW_diff] at h
      exact ⟨hZ_gauss.aemeasurable, h⟩
    have hmom : ∫ ω', (G₀ t.1 ω' - G₀ s.1 ω') ^ 4 ∂P' = |W t.1 a a - W s.1 a a| ^ 2 * 3 := by
      change ∫ ω', (fun x : ℝ ↦ x ^ 4) (Z ω') ∂P' = _
      rw [← integral_map hZ_law.aemeasurable
          (continuous_pow 4).measurable.aestronglyMeasurable, hZ_law.map_eq]
      have htau := TauCeti.Probability.integral_sub_pow_two_mul_gaussianReal 0
        (|W t.1 a a - W s.1 a a|).toNNReal 2
      simpa [Real.coe_toNNReal _ (abs_nonneg _), show (2 * 2 - 1)‼ = 3 by decide] using htau
    have h_int : Integrable (fun ω' ↦ |G₀ s.1 ω' - G₀ t.1 ω'| ^ 4) P' := by
      refine (hZ_gauss.memLp (ENNReal.natCast_ne_top 4)).integrable_norm_pow'.congr
        (.of_forall fun ω' ↦ ?_)
      simp only [Z, Real.norm_eq_abs, abs_sub_comm]
    have h_edist : ∫⁻ ω', edist (G₀ s.1 ω') (G₀ t.1 ω') ^ (4 : ℝ) ∂P' =
        ENNReal.ofReal (∫ ω', (G₀ t.1 ω' - G₀ s.1 ω') ^ 4 ∂P') := by
      have h1 : (fun ω' ↦ edist (G₀ s.1 ω') (G₀ t.1 ω') ^ (4 : ℝ)) =
          fun ω' ↦ ENNReal.ofReal (|G₀ s.1 ω' - G₀ t.1 ω'| ^ 4) := by
        ext ω'
        rw [edist_dist, Real.dist_eq, show (4 : ℝ) = ((4 : ℕ) : ℝ) by norm_num,
          ENNReal.rpow_natCast, ENNReal.ofReal_pow (abs_nonneg _)]
      have h2 : (fun ω' ↦ |G₀ s.1 ω' - G₀ t.1 ω'| ^ 4) =
          fun ω' ↦ (G₀ t.1 ω' - G₀ s.1 ω') ^ 4 := by
        ext ω'; rw [abs_sub_comm, show (4 : ℕ) = 2 * 2 by rfl, pow_mul, pow_mul, sq_abs]
      rw [h1, ← ofReal_integral_eq_lintegral_ofReal h_int (.of_forall fun _ ↦ by positivity), h2]
    have h_pow_bound : |W t.1 a a - W s.1 a a| ^ 2 * 3 ≤ ((3 : ℝ≥0) : ℝ) * dist s t ^ (2 : ℝ) := by
      have h1 : |W t.1 a a - W s.1 a a| ≤ dist s t := hW_diag s.1 t.1 a
      calc |W t.1 a a - W s.1 a a| ^ 2 * 3 ≤ dist s t ^ 2 * 3 := by gcongr
        _ = ((3 : ℝ≥0) : ℝ) * dist s t ^ (2 : ℝ) := by
          rw [Real.rpow_two, NNReal.coe_ofNat]; ring
    rw [h_edist, hmom]
    refine (ENNReal.ofReal_le_ofReal h_pow_bound).trans_eq ?_
    rw [ENNReal.ofReal_mul (by positivity), ENNReal.ofReal_coe_nnreal,
      ← ENNReal.ofReal_rpow_of_nonneg dist_nonneg (by positivity), ← edist_dist]
  exact ⟨Y, hY_mod, hY_cont⟩

/-- Existence of a continuous $\mathbb{R}^d$-valued centered Gaussian process starting at $0$
with covariance $\mathbb{E}[G_s G_t^T] = V_{s \wedge t}$ when $V$ is continuous with $V_0 = 0$
and positive semidefinite increments. -/
theorem exists_continuous_centered_gaussianProcess {d : ℕ}
    {Vlim : ℝ≥0 → Matrix (Fin d) (Fin d) ℝ}
    (hV0 : Vlim 0 = 0)
    (hV_psd : ∀ s t : ℝ≥0, s ≤ t → (Vlim t - Vlim s).PosSemidef)
    (hV_cont : Continuous Vlim) :
    ∃ (Ω' : Type) (_ : MeasurableSpace Ω') (P' : Measure Ω') (_ : IsProbabilityMeasure P')
      (G : Ω' → C(ℝ≥0, EuclideanSpace ℝ (Fin d))),
      Measurable G ∧
      (∀ ω', G ω' 0 = 0) ∧
      IsGaussianProcess (fun t ω' ↦ G ω' t) P' ∧
      (∀ t : ℝ≥0, ∫ ω', G ω' t ∂P' = 0) ∧
      (∀ (s t : ℝ≥0) (a b : Fin d), s ≤ t →
        ∫ ω', G ω' s a * G ω' t b ∂P' = Vlim s a b) := by
  classical
  obtain ⟨clock, W, hclock_cont, hclock0, hclock_mono, hW0, hW_comp, hW_psd, hW_diag⟩ :=
    exists_diagLipschitz_reparam hV0 hV_psd hV_cont
  let K_G : (Fin d × ℝ≥0) → (Fin d × ℝ≥0) → ℝ := fun p q ↦ W (min p.2 q.2) p.1 q.1
  have hK_G : IsCovarianceKernel K_G := isCovarianceKernel_matrixMin W hW0 hW_psd
  let Ω' : Type := (Fin d × ℝ≥0) → ℝ
  let P' : Measure Ω' := gaussianProcessLaw 0 K_G hK_G
  let G₀ : Fin d → ℝ≥0 → Ω' → ℝ := fun a t ω' ↦ ω' (a, t)
  choose H_coord hH_coord_mod hH_coord_cont using fun a : Fin d ↦
    kolmogorovMoment_gaussianProcessCoord hW_psd hK_G hW_diag a
  let D : Set ℝ≥0 := Set.range (fun r : ℚ ↦ (r : ℝ).toNNReal)
  have hD_dense : Dense D := by
    rw [dense_iff_closure_eq]; ext t; simp only [Set.mem_univ, iff_true]
    rw [Metric.mem_closure_iff]
    intro ε hε
    obtain ⟨r, hr⟩ := exists_rat_btwn (show (t : ℝ) - ε < (t : ℝ) + ε by linarith)
    refine ⟨(r : ℝ).toNNReal, ⟨r, rfl⟩, ?_⟩
    rw [NNReal.dist_eq]
    rcases le_or_gt (0 : ℝ) (r : ℝ) with hr0 | hr0
    · rw [Real.coe_toNNReal _ hr0]; exact abs_sub_lt_iff.mpr ⟨by linarith, by linarith⟩
    · rw [Real.toNNReal_of_nonpos hr0.le, NNReal.coe_zero, sub_zero, abs_of_nonneg t.coe_nonneg]
      linarith [hr.1]
  let N₀ : Set Ω' :=
    (⋃ a : Fin d, ⋃ r : ℚ,
      toMeasurable P' {ω' | H_coord a (r : ℝ).toNNReal ω' ≠ G₀ a (r : ℝ).toNNReal ω'}) ∪
      (⋃ a : Fin d, toMeasurable P' {ω' | G₀ a 0 ω' ≠ 0})
  have hN₀_meas : MeasurableSet N₀ := MeasurableSet.union
    (MeasurableSet.iUnion fun _ ↦ MeasurableSet.iUnion fun _ ↦ measurableSet_toMeasurable _ _)
    (MeasurableSet.iUnion fun _ ↦ measurableSet_toMeasurable _ _)
  have hN₀_null : P' N₀ = 0 := by
    refine measure_union_null
      (measure_iUnion_null fun a ↦ measure_iUnion_null fun r ↦ ?_) (measure_iUnion_null fun a ↦ ?_)
    · rw [measure_toMeasurable]; exact ae_iff.mp (hH_coord_mod a (r : ℝ).toNNReal).symm
    · rw [measure_toMeasurable]
      have hlaw0 := hasLaw_eval_gaussianProcessLaw (0 : Fin d × ℝ≥0 → ℝ) K_G hK_G (a, 0)
      have hK0 : K_G (a, 0) (a, 0) = 0 := by simp [K_G, hW0]
      rw [hK0, Real.toNNReal_zero, gaussianReal_zero_var] at hlaw0
      exact ae_iff.mp hlaw0.ae_eq_of_dirac
  let H : Ω' → C(ℝ≥0, EuclideanSpace ℝ (Fin d)) := fun ω' ↦
    if ω' ∈ N₀ then 0 else
      ⟨fun u ↦ WithLp.toLp 2 (fun a ↦ H_coord a u ω'),
        (PiLp.continuous_toLp 2 (fun _ : Fin d ↦ ℝ)).comp
          (continuous_pi fun a ↦ hH_coord_cont a ω')⟩
  have hH_meas : Measurable H := by
    rw [ContinuousMap.measurable_iff_eval_of_dense hD_dense]
    rintro u ⟨r, rfl⟩
    have heq : (fun ω' ↦ H ω' (r : ℝ).toNNReal) =
        fun ω' ↦ if ω' ∈ N₀ then 0 else WithLp.toLp 2 (fun a ↦ G₀ a (r : ℝ).toNNReal ω') := by
      ext ω'; by_cases hω' : ω' ∈ N₀
      · simp [H, hω']
      · have h_ok (a : Fin d) : H_coord a (r : ℝ).toNNReal ω' = G₀ a (r : ℝ).toNNReal ω' := by
          by_contra hne; exact hω' (Set.mem_union_left _ (Set.mem_iUnion.mpr
            ⟨a, Set.mem_iUnion.mpr ⟨r, subset_toMeasurable _ _ hne⟩⟩))
        simp [H, hω', h_ok]
    rw [heq]
    exact Measurable.ite hN₀_meas measurable_const
      ((PiLp.continuous_toLp 2 (fun _ : Fin d ↦ ℝ)).measurable.comp
        (measurable_pi_iff.mpr fun a ↦ measurable_pi_apply (a, (r : ℝ).toNNReal)))
  have hH0 : ∀ ω', H ω' 0 = 0 := fun ω' ↦ by
    by_cases hω' : ω' ∈ N₀
    · simp [H, hω']
    · have h_ok (a : Fin d) : H_coord a 0 ω' = 0 := by
        have h1 : H_coord a ((0 : ℚ) : ℝ).toNNReal ω' = G₀ a ((0 : ℚ) : ℝ).toNNReal ω' := by
          by_contra hne; exact hω' (Set.mem_union_left _ (Set.mem_iUnion.mpr
            ⟨a, Set.mem_iUnion.mpr ⟨0, subset_toMeasurable _ _ hne⟩⟩))
        have h2 : G₀ a 0 ω' = 0 := by
          by_contra hne; exact hω' (Set.mem_union_right _ (Set.mem_iUnion.mpr
            ⟨a, subset_toMeasurable _ _ hne⟩))
        rw [show ((0 : ℚ) : ℝ).toNNReal = (0 : ℝ≥0) by simp] at h1
        exact h1.trans h2
      ext a; simp [H, hω', h_ok a]
  have hH_mod (u : ℝ≥0) :
      (fun ω' ↦ H ω' u) =ᵐ[P'] fun ω' ↦ WithLp.toLp 2 (fun a ↦ G₀ a u ω') := by
    filter_upwards [compl_mem_ae_iff.mpr hN₀_null,
      eventually_all.mpr fun a : Fin d ↦ (hH_coord_mod a u).symm] with ω' hω' ha
    simp only [Set.mem_compl_iff] at hω'; simp [H, G₀, hω', ha]
  have hH_gauss : IsGaussianProcess (fun u ω' ↦ H ω' u) P' := by
    have hH0_vec :
        IsGaussianProcess (fun (u : ℝ≥0) ω' ↦ WithLp.toLp 2 (fun a ↦ G₀ a u ω')) P' := by
      refine (isGaussianProcess_eval_gaussianProcessLaw (0 : Fin d × ℝ≥0 → ℝ)
        K_G hK_G).of_isGaussianProcess
        fun u ↦ ⟨Finset.univ.image (fun a : Fin d ↦ (a, u)), ?_, fun ω' ↦ ?_⟩
      · exact {
          toFun := fun x ↦ WithLp.toLp 2
            (fun a : Fin d ↦ x ⟨(a, u), Finset.mem_image_of_mem _ (Finset.mem_univ a)⟩)
          map_add' := fun x y ↦ by ext a; simp
          map_smul' := fun c x ↦ by ext a; simp
          cont := (PiLp.continuous_toLp 2 _).comp (continuous_pi fun _ ↦ continuous_apply _) }
      · ext a; simp [G₀, Finset.restrict_def]
    exact hH0_vec.congr fun u ↦ (hH_mod u).symm
  have hH_mean (u : ℝ≥0) : ∫ ω', H ω' u ∂P' = 0 := by
    rw [integral_congr_ae (hH_mod u)]
    have h_int (a : Fin d) : Integrable (fun ω' ↦ G₀ a u ω') P' :=
      ((isGaussianProcess_eval_gaussianProcessLaw (0 : Fin d × ℝ≥0 → ℝ)
        K_G hK_G).hasGaussianLaw_eval (a, u)).integrable
    let eLp := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin d ↦ ℝ)).symm
    have hvec_int : Integrable (fun ω' ↦ WithLp.toLp 2 (fun a ↦ G₀ a u ω')) P' :=
      eLp.toContinuousLinearMap.integrable_comp (integrable_pi_iff.mpr h_int)
    ext a
    change EuclideanSpace.proj (𝕜 := ℝ) a (∫ ω', WithLp.toLp 2 (fun b ↦ G₀ b u ω') ∂P') = 0
    have hcomm := (EuclideanSpace.proj (𝕜 := ℝ) a).integral_comp_comm hvec_int
    exact hcomm.symm.trans (integral_eval_gaussianProcessLaw 0 K_G hK_G (a, u))
  have hH_cov (u v : ℝ≥0) (a b : Fin d) (huv : u ≤ v) :
      ∫ ω', H ω' u a * H ω' v b ∂P' = W u a b := by
    have hcongr : (fun ω' ↦ H ω' u a * H ω' v b) =ᵐ[P'] fun ω' ↦ G₀ a u ω' * G₀ b v ω' := by
      filter_upwards [hH_mod u, hH_mod v] with ω' hu hv; rw [hu, hv]
    rw [integral_congr_ae hcongr]
    have hgp := isGaussianProcess_eval_gaussianProcessLaw (0 : Fin d × ℝ≥0 → ℝ) K_G hK_G
    have hcov := covariance_eval_gaussianProcessLaw (0 : Fin d × ℝ≥0 → ℝ) K_G hK_G (a, u) (b, v)
    have hcov_sub := covariance_eq_sub (hgp.hasGaussianLaw_eval (a, u)).memLp_two
      (hgp.hasGaussianLaw_eval (b, v)).memLp_two
    have hmu := integral_eval_gaussianProcessLaw 0 K_G hK_G (a, u)
    have hmv := integral_eval_gaussianProcessLaw 0 K_G hK_G (b, v)
    dsimp only [K_G, G₀] at hcov ⊢
    rw [min_eq_left huv] at hcov
    simpa only [P', Pi.mul_apply, hmu, hmv, Pi.zero_apply, mul_zero, sub_zero] using
      hcov_sub.symm.trans hcov
  let G : Ω' → C(ℝ≥0, EuclideanSpace ℝ (Fin d)) := fun ω' ↦ (H ω').comp ⟨clock, hclock_cont⟩
  have hG_meas : Measurable G :=
    (ContinuousMap.continuous_precomp (⟨clock, hclock_cont⟩ : C(ℝ≥0, ℝ≥0))).measurable.comp
      hH_meas
  have hG0 : ∀ ω', G ω' 0 = 0 := fun ω' ↦ by
    change H ω' (clock 0) = 0
    rw [hclock0, hH0 ω']
  have hG_gauss : IsGaussianProcess (fun t ω' ↦ G ω' t) P' := by
    refine hH_gauss.of_isGaussianProcess fun t ↦ ⟨{clock t}, ?_, fun ω' ↦ ?_⟩
    · exact {
        toFun := fun x ↦ x ⟨clock t, Finset.mem_singleton_self (clock t)⟩
        map_add' := fun _ _ ↦ rfl
        map_smul' := fun _ _ ↦ rfl
        cont := continuous_apply _ }
    · simp [G, Finset.restrict_def]
  have hG_mean (t : ℝ≥0) : ∫ ω', G ω' t ∂P' = 0 := hH_mean (clock t)
  have hG_cov (s t : ℝ≥0) (a b : Fin d) (hst : s ≤ t) :
      ∫ ω', G ω' s a * G ω' t b ∂P' = Vlim s a b :=
    (hH_cov (clock s) (clock t) a b (hclock_mono hst)).trans (congrArg (fun M ↦ M a b) (hW_comp s))
  exact ⟨Ω', inferInstance, P', inferInstance, G, hG_meas, hG0, hG_gauss, hG_mean, hG_cov⟩

end GaussianLimitProcess

end PaperLib.ProbabilityTheory
