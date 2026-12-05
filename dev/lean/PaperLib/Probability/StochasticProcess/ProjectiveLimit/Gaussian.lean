module

public import PaperLib.Probability.StochasticProcess.ProjectiveLimit.Extension
public import Mathlib.Probability.BrownianMotion.Basic

import Mathlib.Probability.Distributions.Gaussian.Fernique
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic

/-!
# Covariance Kernels, Canonical Gaussian Processes, and Pre-Brownian Motion

This module constructs canonical real-valued Gaussian stochastic processes from arbitrary mean
functions and positive-semidefinite covariance kernels via `MeasureTheory.projectiveLimitExtension`,
proves that the path-space law of any measurable Gaussian process is uniquely determined by its mean
and covariance kernel, and realizes canonical coordinate pre-Brownian motion on `ℝ≥0 → ℝ`:

1. **Positive-Semidefinite Covariance Kernels**: `ProbabilityTheory.IsCovarianceKernel`, symmetry,
   diagonal nonnegativity, Cauchy–Schwarz inequalities, closure under addition, nonnegative scaling,
   and pullback, positive examples (zero, Gram inner product, constant, Brownian `min`, empirical
   covariance), and an explicit negative witness
   (`ProbabilityTheory.not_isCovarianceKernel_offDiag`).
2. **Finite-Dimensional Gaussian Projective Families**:
   `ProbabilityTheory.gaussianProjectiveFamily`, Gaussian/probability instances, mean, covariance,
   variance, 1-dimensional marginals, projectivity
   (`ProbabilityTheory.isProjectiveMeasureFamily_gaussianProjectiveFamily`), and identification with
   `BrownianReal.projectiveFamily` for `(0, min)`.
3. **Canonical Gaussian Process Realization and Pre-Brownian Motion**:
   `ProbabilityTheory.gaussianProcessLaw`, Gaussianity, mean, and covariance of coordinate
   evaluations, path-law determination
   (`ProbabilityTheory.map_eq_gaussianProcessLaw_of_isGaussianProcess`), and canonical coordinate
   pre-Brownian motion `ProbabilityTheory.BrownianReal.canonicalLaw`.

## Main declarations

* `ProbabilityTheory.IsCovarianceKernel`, `ProbabilityTheory.isCovarianceKernel_def`,
  `ProbabilityTheory.isCovarianceKernel_iff`, `ProbabilityTheory.IsCovarianceKernel.symm`,
  `ProbabilityTheory.IsCovarianceKernel.diag_nonneg`,
  `ProbabilityTheory.IsCovarianceKernel.sq_le_mul_diag`,
  `ProbabilityTheory.IsCovarianceKernel.abs_le_sqrt_mul_sqrt`,
  `ProbabilityTheory.IsCovarianceKernel.add`, `ProbabilityTheory.IsCovarianceKernel.smul`,
  `ProbabilityTheory.IsCovarianceKernel.comp`, `ProbabilityTheory.isCovarianceKernel_zero`,
  `ProbabilityTheory.isCovarianceKernel_inner`, `ProbabilityTheory.isCovarianceKernel_const`,
  `ProbabilityTheory.isCovarianceKernel_min`, `ProbabilityTheory.isCovarianceKernel_covariance`,
  `ProbabilityTheory.not_isCovarianceKernel_offDiag`,
  `ProbabilityTheory.exists_nontrivial_isCovarianceKernel_and_not`.
* `ProbabilityTheory.gaussianProjectiveFamily`, `ProbabilityTheory.gaussianProjectiveFamily_def`,
  `ProbabilityTheory.integral_id_gaussianProjectiveFamily`,
  `ProbabilityTheory.integral_eval_gaussianProjectiveFamily`,
  `ProbabilityTheory.covariance_eval_gaussianProjectiveFamily`,
  `ProbabilityTheory.variance_eval_gaussianProjectiveFamily`,
  `ProbabilityTheory.map_eval_gaussianProjectiveFamily`,
  `ProbabilityTheory.isProjectiveMeasureFamily_gaussianProjectiveFamily`,
  `ProbabilityTheory.gaussianProjectiveFamily_zero_min`.
* `ProbabilityTheory.gaussianProcessLaw`, `ProbabilityTheory.gaussianProcessLaw_def`,
  `ProbabilityTheory.isProjectiveLimit_gaussianProcessLaw`,
  `ProbabilityTheory.map_restrict_gaussianProcessLaw`,
  `ProbabilityTheory.gaussianProcessLaw_cylinder`,
  `ProbabilityTheory.hasLaw_restrict_gaussianProcessLaw`,
  `ProbabilityTheory.isGaussianProcess_eval_gaussianProcessLaw`,
  `ProbabilityTheory.hasLaw_eval_gaussianProcessLaw`,
  `ProbabilityTheory.map_eval_gaussianProcessLaw`,
  `ProbabilityTheory.integral_eval_gaussianProcessLaw`,
  `ProbabilityTheory.covariance_eval_gaussianProcessLaw`,
  `ProbabilityTheory.variance_eval_gaussianProcessLaw`,
  `ProbabilityTheory.map_eq_gaussianProcessLaw_of_isGaussianProcess`.
* `ProbabilityTheory.BrownianReal.canonicalLaw`,
  `ProbabilityTheory.BrownianReal.canonicalLaw_def`,
  `ProbabilityTheory.BrownianReal.canonicalLaw_eq_gaussianProcessLaw`,
  `ProbabilityTheory.BrownianReal.map_restrict_canonicalLaw`,
  `ProbabilityTheory.BrownianReal.isPreBrownianReal_eval`,
  `ProbabilityTheory.BrownianReal.exists_nontrivial_isPreBrownianReal`.
-/

@[expose] public section

open Finset Matrix MeasureTheory ProbabilityTheory WithLp
open scoped NNReal RealInnerProductSpace

namespace ProbabilityTheory

/-! ### Positive-semidefinite covariance kernels -/

section CovarianceKernel

variable {T S : Type*}

/-- A kernel `K : T → T → ℝ` is a **covariance kernel** if every finite principal Gram matrix
`(Matrix.of fun i j : I ↦ K i j)` (`I : Finset T`) is positive semidefinite. -/
def IsCovarianceKernel (K : T → T → ℝ) : Prop :=
  ∀ I : Finset T, (Matrix.of fun i j : I ↦ K i j).PosSemidef

/-- Definitional expansion of `IsCovarianceKernel`. -/
theorem isCovarianceKernel_def (K : T → T → ℝ) :
    IsCovarianceKernel K = ∀ I : Finset T, (Matrix.of fun i j : I ↦ K i j).PosSemidef := rfl

/-- Equivalence characterization of `IsCovarianceKernel`. -/
@[simp, grind =]
theorem isCovarianceKernel_iff {K : T → T → ℝ} :
    IsCovarianceKernel K ↔ ∀ I : Finset T, (Matrix.of fun i j : I ↦ K i j).PosSemidef := Iff.rfl

namespace IsCovarianceKernel

/-- Every covariance kernel is symmetric: `K s t = K t s`. -/
theorem symm {K : T → T → ℝ} (hK : IsCovarianceKernel K) (s t : T) : K s t = K t s := by
  classical
  simpa using ((hK {s, t}).isHermitian.apply (⟨s, by simp⟩ : ({s, t} : Finset T)) ⟨t, by simp⟩).symm

/-- Every covariance kernel has nonnegative diagonal entries: `0 ≤ K t t`. -/
theorem diag_nonneg {K : T → T → ℝ} (hK : IsCovarianceKernel K) (t : T) : 0 ≤ K t t := by
  simpa using (hK {t}).diag_nonneg (i := ⟨t, by simp⟩)

/-- **Cauchy–Schwarz inequality for covariance kernels**: `|K s t| ^ 2 ≤ K s s * K t t`. -/
theorem sq_le_mul_diag {K : T → T → ℝ} (hK : IsCovarianceKernel K) (s t : T) :
    |K s t| ^ 2 ≤ K s s * K t t := by
  rw [sq_abs]
  classical
  let I : Finset T := {s, t}
  let is : I := ⟨s, by simp [I]⟩
  let it : I := ⟨t, by simp [I]⟩
  by_cases hst : s = t
  · subst hst; exact le_of_eq (sq (K s s))
  · have hist : is ≠ it := fun h ↦ hst (congrArg Subtype.val h)
    have hquad : ∀ a b : ℝ, 0 ≤ a ^ 2 * K s s + 2 * a * b * K s t + b ^ 2 * K t t := fun a b ↦ by
      let v : I → ℝ := fun i ↦ if i = is then a else b
      have hv : 0 ≤ star v ⬝ᵥ ((Matrix.of fun i j : I ↦ K i j) *ᵥ v) :=
        (hK I).dotProduct_mulVec_nonneg v
      have hpair : (Finset.univ : Finset I) = {is, it} := by
        ext ⟨x, hx⟩; simp only [I, Finset.mem_insert, Finset.mem_singleton] at hx; aesop
      simp only [dotProduct, Matrix.mulVec, Matrix.of_apply, Pi.star_apply, star_trivial,
        hpair, Finset.sum_pair hist, v, ite_true,
        ite_eq_right_iff.mpr (fun h ↦ (hist.symm h).elim)] at hv
      have hsymm : K it.1 is.1 = K s t := hK.symm t s
      change 0 ≤ a * (K s s * a + K s t * b) + b * (K it.1 is.1 * a + K t t * b) at hv
      rw [hsymm] at hv; nlinarith
    rcases eq_or_lt_of_le (hK.diag_nonneg t) with htt0 | htt_pos
    · have h0 : ∀ b : ℝ, 0 ≤ K s s + 2 * b * K s t := fun b ↦ by
        have := hquad 1 b; rw [← htt0] at this; linarith
      have hKst : K s t = 0 := by
        by_contra hne
        have := h0 (-(K s s + 1) / (2 * K s t))
        have hmul : 2 * (-(K s s + 1) / (2 * K s t)) * K s t = -(K s s + 1) := by field_simp [hne]
        linarith
      simp [hKst, ← htt0]
    · have h := hquad (-K t t) (K s t)
      have h2 : K t t * (K s s * K t t - K s t ^ 2) ≥ 0 := by nlinarith
      nlinarith

/-- Square-root form of the Cauchy–Schwarz inequality: `|K s t| ≤ √(K s s) * √(K t t)`. -/
theorem abs_le_sqrt_mul_sqrt {K : T → T → ℝ} (hK : IsCovarianceKernel K) (s t : T) :
    |K s t| ≤ √(K s s) * √(K t t) := by
  rw [← Real.sqrt_mul (hK.diag_nonneg s), ← Real.sqrt_sq (abs_nonneg (K s t))]
  exact Real.sqrt_le_sqrt (hK.sq_le_mul_diag s t)

/-- Pointwise sum of two covariance kernels is a covariance kernel. -/
theorem add {K₁ K₂ : T → T → ℝ} (h₁ : IsCovarianceKernel K₁) (h₂ : IsCovarianceKernel K₂) :
    IsCovarianceKernel (fun s t ↦ K₁ s t + K₂ s t) := fun I ↦ by
  have heq : (Matrix.of fun i j : I ↦ K₁ i j + K₂ i j) =
      (Matrix.of fun i j : I ↦ K₁ i j) + (Matrix.of fun i j : I ↦ K₂ i j) := by ext; simp
  exact heq ▸ (h₁ I).add (h₂ I)

/-- Nonnegative scalar multiple of a covariance kernel is a covariance kernel. -/
theorem smul {K : T → T → ℝ} (hK : IsCovarianceKernel K) {c : ℝ} (hc : 0 ≤ c) :
    IsCovarianceKernel (fun s t ↦ c * K s t) := fun I ↦ by
  have heq : (Matrix.of fun i j : I ↦ c * K i j) = c • Matrix.of fun i j : I ↦ K i j := by
    ext; simp
  exact heq ▸ (hK I).smul hc

/-- Pulling back a covariance kernel along an arbitrary map `f : S → T` yields a covariance kernel
on `S`. -/
theorem comp {K : T → T → ℝ} (hK : IsCovarianceKernel K) (f : S → T) :
    IsCovarianceKernel (fun s₁ s₂ ↦ K (f s₁) (f s₂)) := fun I ↦ by
  classical
  exact (hK (I.image f)).submatrix fun i : I ↦ ⟨f i, Finset.mem_image_of_mem f i.2⟩

end IsCovarianceKernel

/-- The identically zero kernel on any index set is a covariance kernel. -/
theorem isCovarianceKernel_zero : IsCovarianceKernel (fun _ _ : T ↦ (0 : ℝ)) := fun I ↦ by
  have heq : (Matrix.of fun _ _ : I ↦ (0 : ℝ)) = 0 := by ext; simp
  exact heq ▸ Matrix.PosSemidef.zero

/-- Any Gram kernel `K s t = ⟪φ s, φ t⟫` associated with a feature map `φ : T → E` into a real
inner product space is a covariance kernel. -/
theorem isCovarianceKernel_inner {E : Type*} [SeminormedAddCommGroup E] [InnerProductSpace ℝ E]
    (φ : T → E) : IsCovarianceKernel (fun s t ↦ ⟪φ s, φ t⟫) := fun I ↦ by
  refine Matrix.PosSemidef.of_dotProduct_mulVec_nonneg
    (Matrix.IsHermitian.ext fun i j ↦ by simpa using real_inner_comm (φ i) (φ j)) fun c ↦ ?_
  have hinner : star c ⬝ᵥ ((Matrix.of fun i j : I ↦ ⟪φ i, φ j⟫) *ᵥ c) =
      ⟪∑ i : I, c i • φ i, ∑ j : I, c j • φ j⟫ := by
    simp only [dotProduct, Matrix.mulVec, Matrix.of_apply, Pi.star_apply, star_trivial,
      sum_inner, inner_sum, real_inner_smul_left, real_inner_smul_right]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [Finset.mul_sum]
    exact Finset.sum_congr rfl fun j _ ↦ by rw [real_inner_comm (φ j) (φ i)]; ring
  exact hinner ▸ real_inner_self_nonneg

/-- Constant nonnegative kernel `(s, t) ↦ c` (`0 ≤ c`) is a covariance kernel. -/
theorem isCovarianceKernel_const {c : ℝ} (hc : 0 ≤ c) : IsCovarianceKernel (fun _ _ : T ↦ c) := by
  simpa using (isCovarianceKernel_inner (fun _ : T ↦ (1 : ℝ))).smul hc

/-- The Brownian covariance kernel `(s, t) ↦ min (s : ℝ) (t : ℝ)` on `ℝ≥0` is a covariance kernel.
-/
theorem isCovarianceKernel_min : IsCovarianceKernel (fun s t : ℝ≥0 ↦ min (s : ℝ) (t : ℝ)) :=
  BrownianReal.posSemidef_covMatrix

/-- The empirical covariance kernel `(s, t) ↦ cov[X s, X t; P]` of any square-integrable real
stochastic process on a finite measure space is a covariance kernel. -/
theorem isCovarianceKernel_covariance {Ω : Type*} {mΩ : MeasurableSpace Ω} (P : Measure Ω)
    [IsFiniteMeasure P] {X : T → Ω → ℝ} (hX : ∀ t, MemLp (X t) 2 P) :
    IsCovarianceKernel (fun s t ↦ cov[X s, X t; P]) := fun I ↦ by
  refine Matrix.PosSemidef.of_dotProduct_mulVec_nonneg
    (Matrix.IsHermitian.ext fun i j ↦ by
      simpa using covariance_comm (X j) (X i) (μ := P)) fun c ↦ ?_
  have hvar : Var[∑ i : I, c i • X i.1; P] =
      star c ⬝ᵥ ((Matrix.of fun i j : I ↦ cov[X i, X j; P]) *ᵥ c) := by
    rw [variance_sum (X := fun i : I ↦ c i • X i.1) (fun i ↦ (hX i.1).const_smul (c i))]
    simp only [dotProduct, Matrix.mulVec, Matrix.of_apply, Pi.star_apply, star_trivial,
      Finset.mul_sum]
    exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by
      rw [covariance_smul_left, covariance_smul_right]; ring
  exact hvar ▸ variance_nonneg _ P

/-- Explicit negative witness: the symmetric off-diagonal kernel `(s, t) ↦ if s = t then 0 else 1`
on `ℝ≥0` violates Cauchy–Schwarz and is not a covariance kernel. -/
theorem not_isCovarianceKernel_offDiag :
    ¬ IsCovarianceKernel (fun s t : ℝ≥0 ↦ if s = t then (0 : ℝ) else 1) := fun h ↦ by
  have hcs := h.sq_le_mul_diag (0 : ℝ≥0) 1
  norm_num at hcs

/-- Nontrivial positive and negative witnesses for `IsCovarianceKernel` on `ℝ≥0`. -/
theorem exists_nontrivial_isCovarianceKernel_and_not :
    (∃ K : ℝ≥0 → ℝ≥0 → ℝ, K 1 2 ≠ 0 ∧ IsCovarianceKernel K) ∧
      (∃ K : ℝ≥0 → ℝ≥0 → ℝ, (∀ s t, K s t = K t s) ∧ ¬ IsCovarianceKernel K) :=
  ⟨⟨fun s t ↦ min (s : ℝ) (t : ℝ), by norm_num, isCovarianceKernel_min⟩,
    ⟨fun s t ↦ if s = t then 0 else 1, fun s t ↦ by by_cases hst : s = t <;> simp [hst, eq_comm],
      not_isCovarianceKernel_offDiag⟩⟩

end CovarianceKernel

/-! ### Finite-dimensional Gaussian projective families -/

section GaussianProjectiveFamily

variable {T : Type*}

/-- Finite-dimensional Gaussian marginal law on `I → ℝ` with mean `I.restrict m` and covariance
matrix `(Matrix.of fun i j : I ↦ K i j)`. -/
noncomputable def gaussianProjectiveFamily (m : T → ℝ) (K : T → T → ℝ)
    (I : Finset T) : Measure (I → ℝ) :=
  let _ := Classical.decEq T
  (multivariateGaussian (toLp 2 (I.restrict m)) (Matrix.of fun i j : I ↦ K i j)).map
    (MeasurableEquiv.toLp 2 (I → ℝ)).symm

/-- Explicit `multivariateGaussian` representation of `gaussianProjectiveFamily` under any
`DecidableEq T` instance. -/
theorem gaussianProjectiveFamily_def [DecidableEq T] (m : T → ℝ) (K : T → T → ℝ) (I : Finset T) :
    gaussianProjectiveFamily m K I =
      (multivariateGaussian (toLp 2 (I.restrict m)) (Matrix.of fun i j : I ↦ K i j)).map
        (MeasurableEquiv.toLp 2 (I → ℝ)).symm := by
  dsimp [gaussianProjectiveFamily]; congr 2

private theorem measurePreserving_toLp_gaussianProjectiveFamily [DecidableEq T]
    (m : T → ℝ) (K : T → T → ℝ) (I : Finset T) :
    MeasurePreserving (toLp 2) (gaussianProjectiveFamily m K I)
      (multivariateGaussian (toLp 2 (I.restrict m)) (Matrix.of fun i j : I ↦ K i j)) where
  measurable := by fun_prop
  map_eq := by
    rw [gaussianProjectiveFamily_def, Measure.map_map (by fun_prop) (by fun_prop)]
    have hid : (toLp 2 ∘ ⇑(MeasurableEquiv.toLp 2 (I → ℝ)).symm) = id := by ext x; simp
    rw [hid, Measure.map_id]

/-- Every member of `gaussianProjectiveFamily m K` is a Gaussian measure on `I → ℝ`. -/
instance instIsGaussianGaussianProjectiveFamily (m : T → ℝ) (K : T → T → ℝ) (I : Finset T) :
    IsGaussian (gaussianProjectiveFamily m K I) := by
  classical
  rw [gaussianProjectiveFamily_def,
    show ⇑(MeasurableEquiv.toLp 2 (I → ℝ)).symm = ⇑(EuclideanSpace.equiv I ℝ) from rfl]
  infer_instance

/-- Every member of `gaussianProjectiveFamily m K` is a probability measure on `I → ℝ`. -/
instance instIsProbabilityMeasureGaussianProjectiveFamily (m : T → ℝ) (K : T → T → ℝ)
    (I : Finset T) : IsProbabilityMeasure (gaussianProjectiveFamily m K I) :=
  IsGaussian.toIsProbabilityMeasure _

/-- The mean of `gaussianProjectiveFamily m K I` equals `I.restrict m`. -/
@[simp, grind =]
theorem integral_id_gaussianProjectiveFamily (m : T → ℝ) (K : T → T → ℝ) (I : Finset T) :
    ∫ x, x ∂gaussianProjectiveFamily m K I = I.restrict m := by
  classical
  rw [gaussianProjectiveFamily_def, integral_map_equiv]
  change ∫ x, (PiLp.continuousLinearEquiv 2 ℝ (fun _ : I ↦ ℝ)) x
    ∂multivariateGaussian (toLp 2 (I.restrict m)) (Matrix.of fun i j : I ↦ K i j) = I.restrict m
  rw [ContinuousLinearEquiv.integral_comp_id_comm, integral_id_multivariateGaussian]; rfl

/-- The coordinate expectation `∫ x, x s ∂gaussianProjectiveFamily m K I` equals `m s`. -/
@[simp]
theorem integral_eval_gaussianProjectiveFamily (m : T → ℝ) (K : T → T → ℝ) (I : Finset T) (s : I) :
    ∫ x, x s ∂gaussianProjectiveFamily m K I = m s := by
  conv => enter [1, 2]; change fun x ↦ ContinuousLinearMap.proj (R := ℝ) s x
  rw [ContinuousLinearMap.integral_comp_id_comm IsGaussian.integrable_id,
    integral_id_gaussianProjectiveFamily]; rfl

/-- When `(K i j)_{i, j ∈ I}` is positive semidefinite, the coordinate covariance under
`gaussianProjectiveFamily m K I` equals `K s t`. -/
@[simp]
theorem covariance_eval_gaussianProjectiveFamily (m : T → ℝ) {K : T → T → ℝ} {I : Finset T}
    (hKI : (Matrix.of fun i j : I ↦ K i j).PosSemidef) (s t : I) :
    cov[fun x ↦ x s, fun x ↦ x t; gaussianProjectiveFamily m K I] = K s t := by
  classical
  rw [gaussianProjectiveFamily_def, covariance_map_equiv]
  exact covariance_eval_multivariateGaussian hKI s t

/-- When `(K i j)_{i, j ∈ I}` is positive semidefinite, the coordinate variance under
`gaussianProjectiveFamily m K I` equals `K s s`. -/
@[simp]
theorem variance_eval_gaussianProjectiveFamily (m : T → ℝ) {K : T → T → ℝ} {I : Finset T}
    (hKI : (Matrix.of fun i j : I ↦ K i j).PosSemidef) (s : I) :
    Var[fun x ↦ x s; gaussianProjectiveFamily m K I] = K s s := by
  rw [← covariance_self (aemeasurable_id.eval s), covariance_eval_gaussianProjectiveFamily m hKI]

/-- When `(K i j)_{i, j ∈ I}` is positive semidefinite, the pushforward of
`gaussianProjectiveFamily m K I` along coordinate `s` is `gaussianReal (m s) (K s s).toNNReal`. -/
@[simp]
theorem map_eval_gaussianProjectiveFamily (m : T → ℝ) {K : T → T → ℝ} {I : Finset T}
    (hKI : (Matrix.of fun i j : I ↦ K i j).PosSemidef) (s : I) :
    (gaussianProjectiveFamily m K I).map (fun x ↦ x s) = gaussianReal (m s) (K s s).toNNReal := by
  rw [(IsGaussian.hasGaussianLaw_id.eval s).map_eq_gaussianReal,
    integral_eval_gaussianProjectiveFamily, variance_eval_gaussianProjectiveFamily m hKI]

/-- When `K` is a covariance kernel, `gaussianProjectiveFamily m K` satisfies
`IsProjectiveMeasureFamily`. -/
theorem isProjectiveMeasureFamily_gaussianProjectiveFamily (m : T → ℝ)
    {K : T → T → ℝ} (hK : IsCovarianceKernel K) :
    IsProjectiveMeasureFamily (α := fun _ : T ↦ ℝ) (gaussianProjectiveFamily m K) := by
  classical
  intro I J hJI
  nth_rw 2 [gaussianProjectiveFamily_def]
  rw [gaussianProjectiveFamily_def,
    Measure.map_map (Finset.measurable_restrict₂ (X := fun _ : T ↦ ℝ) hJI) (by fun_prop)]
  have hcomp :
      (Finset.restrict₂ (π := fun _ : T ↦ ℝ) hJI ∘ (MeasurableEquiv.toLp 2 (I → ℝ)).symm) =
        ofLp ∘ EuclideanSpace.restrict₂ hJI := by ext x j; simp
  rw [hcomp, ← Measure.map_map (by fun_prop) (by fun_prop),
    (measurePreserving_restrict₂_multivariateGaussian (hK I) hJI).map_eq]
  congr 2

/-- For `m = 0` and `K s t = min s t` on `ℝ≥0`, `gaussianProjectiveFamily` coincides identically
with `BrownianReal.projectiveFamily`. -/
@[simp]
theorem gaussianProjectiveFamily_zero_min :
    gaussianProjectiveFamily (0 : ℝ≥0 → ℝ) (fun s t : ℝ≥0 ↦ min (s : ℝ) (t : ℝ)) =
      BrownianReal.projectiveFamily := by
  funext I; rw [gaussianProjectiveFamily_def, BrownianReal.projectiveFamily]; congr 2

end GaussianProjectiveFamily

/-! ### Canonical Gaussian process realization and coordinate pre-Brownian motion -/

section CanonicalGaussianProcess

variable {T : Type*}

/-- **Canonical Gaussian process law** on `T → ℝ` with mean `m` and covariance kernel `K`, built
via `MeasureTheory.projectiveLimitExtension`. -/
noncomputable def gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K) :
    Measure (T → ℝ) :=
  projectiveLimitExtension (gaussianProjectiveFamily m K)
    (isProjectiveMeasureFamily_gaussianProjectiveFamily m hK)

/-- Explicit definition of `gaussianProcessLaw` via `projectiveLimitExtension`. -/
theorem gaussianProcessLaw_def (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K) :
    gaussianProcessLaw m K hK = projectiveLimitExtension (gaussianProjectiveFamily m K)
      (isProjectiveMeasureFamily_gaussianProjectiveFamily m hK) := rfl

/-- `gaussianProcessLaw m K hK` is a probability measure on `T → ℝ`. -/
instance instIsProbabilityMeasureGaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ)
    (hK : IsCovarianceKernel K) : IsProbabilityMeasure (gaussianProcessLaw m K hK) :=
  instIsProbabilityMeasureProjectiveLimit _ _

/-- `gaussianProcessLaw m K hK` is the projective limit of `gaussianProjectiveFamily m K`. -/
theorem isProjectiveLimit_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ)
    (hK : IsCovarianceKernel K) :
    IsProjectiveLimit (gaussianProcessLaw m K hK) (gaussianProjectiveFamily m K) :=
  isProjectiveLimit_projectiveLimit_extension _ _

/-- Pushing `gaussianProcessLaw m K hK` forward along `I.restrict` recovers
`gaussianProjectiveFamily m K I`. -/
@[simp, grind =]
theorem map_restrict_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K)
    (I : Finset T) : (gaussianProcessLaw m K hK).map I.restrict = gaussianProjectiveFamily m K I :=
  map_restrict_projectiveLimit _ _ I

/-- Evaluation of `gaussianProcessLaw m K hK` on a measurable cylinder `cylinder I S`. -/
@[simp]
theorem gaussianProcessLaw_cylinder (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K)
    (I : Finset T) {S : Set (I → ℝ)} (hS : MeasurableSet S) :
    gaussianProcessLaw m K hK (cylinder I S) = gaussianProjectiveFamily m K I S :=
  projectiveLimit_cylinder _ _ I hS

/-- Under `gaussianProcessLaw m K hK`, finite-dimensional coordinate restriction `I.restrict` has
law `gaussianProjectiveFamily m K I`. -/
theorem hasLaw_restrict_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K)
    (I : Finset T) :
    HasLaw I.restrict (gaussianProjectiveFamily m K I) (gaussianProcessLaw m K hK) :=
  ⟨(Finset.measurable_restrict I).aemeasurable, map_restrict_gaussianProcessLaw m K hK I⟩

/-- **Canonical Gaussian Process Realization (Gaussianity)**: the coordinate evaluation process
`(t, ω) ↦ ω t` on `(T → ℝ, gaussianProcessLaw m K hK)` is a Gaussian stochastic process. -/
theorem isGaussianProcess_eval_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ)
    (hK : IsCovarianceKernel K) :
    IsGaussianProcess (fun t (ω : T → ℝ) ↦ ω t) (gaussianProcessLaw m K hK) where
  hasGaussianLaw I := (hasLaw_restrict_gaussianProcessLaw m K hK I).hasGaussianLaw

/-- Coordinate `ω ↦ ω t` under `gaussianProcessLaw m K hK` has law
`gaussianReal (m t) (K t t).toNNReal`. -/
theorem hasLaw_eval_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ)
    (hK : IsCovarianceKernel K) (t : T) :
    HasLaw (fun ω : T → ℝ ↦ ω t) (gaussianReal (m t) (K t t).toNNReal)
      (gaussianProcessLaw m K hK) where
  aemeasurable := (measurable_pi_apply t).aemeasurable
  map_eq := by
    let s₀ : ({t} : Finset T) := ⟨t, Finset.mem_singleton_self t⟩
    have hm_ev : Measurable (fun x : ({t} : Finset T) → ℝ ↦ x s₀) := measurable_pi_apply s₀
    have hcomp : (fun ω : T → ℝ ↦ ω t) =
        (fun x : ({t} : Finset T) → ℝ ↦ x s₀) ∘ ({t} : Finset T).restrict := rfl
    rw [hcomp, ← Measure.map_map hm_ev (Finset.measurable_restrict {t}),
      map_restrict_gaussianProcessLaw, map_eval_gaussianProjectiveFamily m (hK {t})]

/-- The one-dimensional marginal law of `gaussianProcessLaw m K hK` at coordinate `t` is
`gaussianReal (m t) (K t t).toNNReal`. -/
@[simp]
theorem map_eval_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ)
    (hK : IsCovarianceKernel K) (t : T) :
    (gaussianProcessLaw m K hK).map (fun ω : T → ℝ ↦ ω t) =
      gaussianReal (m t) (K t t).toNNReal :=
  (hasLaw_eval_gaussianProcessLaw m K hK t).map_eq

/-- **Canonical Gaussian Process Realization (Mean)**: for every `t : T`, the coordinate expectation
`∫ ω, ω t ∂gaussianProcessLaw m K hK` equals `m t`. -/
@[simp]
theorem integral_eval_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K)
    (t : T) : ∫ ω, ω t ∂gaussianProcessLaw m K hK = m t := by
  rw [(hasLaw_eval_gaussianProcessLaw m K hK t).integral_eq, integral_id_gaussianReal]

/-- **Canonical Gaussian Process Realization (Covariance)**: for every `s, t : T`, the coordinate
covariance `cov[fun ω ↦ ω s, fun ω ↦ ω t; gaussianProcessLaw m K hK]` equals `K s t`. -/
@[simp]
theorem covariance_eval_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K)
    (s t : T) : cov[fun ω ↦ ω s, fun ω ↦ ω t; gaussianProcessLaw m K hK] = K s t := by
  classical
  let I : Finset T := {s, t}
  have hcov := (hasLaw_restrict_gaussianProcessLaw m K hK I).covariance_fun_comp
    (f := fun x : I → ℝ ↦ x ⟨s, by simp [I]⟩) (g := fun x : I → ℝ ↦ x ⟨t, by simp [I]⟩)
    (measurable_pi_apply _).aemeasurable (measurable_pi_apply _).aemeasurable
  simpa [I, covariance_eval_gaussianProjectiveFamily m (hK I)] using hcov

/-- Coordinate variance under `gaussianProcessLaw m K hK` equals `K t t`. -/
@[simp]
theorem variance_eval_gaussianProcessLaw (m : T → ℝ) (K : T → T → ℝ) (hK : IsCovarianceKernel K)
    (t : T) : Var[fun ω ↦ ω t; gaussianProcessLaw m K hK] = K t t := by
  rw [← covariance_self (measurable_pi_apply t).aemeasurable,
    covariance_eval_gaussianProcessLaw m K hK]

/-- **Determination of Gaussian Process Path Law by Mean and Covariance**: if `X : T → Ω → ℝ` is a
measurable Gaussian process on `(Ω, P)` with mean `m` and covariance `K`, then `K` is a covariance
kernel and the path-space law `P.map (fun ω t ↦ X t ω)` coincides with `gaussianProcessLaw m K hK`.
-/
theorem map_eq_gaussianProcessLaw_of_isGaussianProcess {Ω : Type*} {mΩ : MeasurableSpace Ω}
    {P : Measure Ω} {X : T → Ω → ℝ} (hX_meas : ∀ t, Measurable (X t))
    (hX : IsGaussianProcess X P) {m : T → ℝ} {K : T → T → ℝ}
    (hm : ∀ t, ∫ ω, X t ω ∂P = m t) (hcov : ∀ s t, cov[X s, X t; P] = K s t) :
    ∃ hK : IsCovarianceKernel K, P.map (fun ω t ↦ X t ω) = gaussianProcessLaw m K hK := by
  have : IsProbabilityMeasure P := hX.isProbabilityMeasure
  have hK : IsCovarianceKernel K := by
    have hcov_eq : K = fun s t ↦ cov[X s, X t; P] := by ext s t; exact (hcov s t).symm
    exact hcov_eq ▸ isCovarianceKernel_covariance P fun t ↦ (hX.hasGaussianLaw_eval t).memLp_two
  refine ⟨hK, projectiveLimit_eq_of_isProjectiveLimit
    (isProjectiveMeasureFamily_gaussianProjectiveFamily m hK) fun I ↦ ?_⟩
  classical
  have hm_path : Measurable (fun ω t ↦ X t ω) := measurable_pi_iff.mpr hX_meas
  have hcomp : I.restrict ∘ (fun ω t ↦ X t ω) = fun ω ↦ I.restrict (X · ω) := rfl
  rw [Measure.map_map (Finset.measurable_restrict I) hm_path, hcomp]
  apply (MeasurableEquiv.toLp 2 (I → ℝ)).map_measurableEquiv_injective
  have hmI : Measurable (fun ω ↦ I.restrict (X · ω)) := Measurable.of_eval fun i ↦ hX_meas i
  rw [MeasurableEquiv.coe_toLp, (measurePreserving_toLp_gaussianProjectiveFamily m K I).map_eq,
    Measure.map_map (by fun_prop) hmI, ← PiLp.coe_symm_continuousLinearEquiv 2 ℝ]
  let eLp := (PiLp.continuousLinearEquiv 2 ℝ (fun _ : I ↦ ℝ)).symm
  have : IsGaussian (P.map (⇑eLp ∘ fun ω ↦ I.restrict (X · ω))) :=
    ((hX.hasGaussianLaw I).map_equiv eLp).isGaussian_map
  have hm_lp : Measurable (⇑eLp ∘ fun ω ↦ I.restrict (X · ω)) := eLp.continuous.measurable.comp hmI
  apply IsGaussian.ext
  · simp only [id_eq]
    rw [integral_map hm_lp.aemeasurable (f := fun x : EuclideanSpace ℝ I ↦ x) (by fun_prop),
      integral_id_multivariateGaussian]
    simp only [Function.comp_apply]
    rw [ContinuousLinearEquiv.integral_comp_comm]
    simp only [eLp, PiLp.continuousLinearEquiv_symm_apply]
    congr 1; ext i
    rw [eval_integral (f := fun ω ↦ I.restrict (X · ω))
      (fun j : I ↦ (hX.hasGaussianLaw_eval j.1).integrable)]
    exact hm i
  · rw [← ContinuousLinearMap.toBilinForm_inj]
    refine LinearMap.BilinForm.ext_basis (EuclideanSpace.basisFun I ℝ).toBasis fun i j ↦ ?_
    rw [ContinuousLinearMap.toBilinForm_apply, ContinuousLinearMap.toBilinForm_apply,
      covarianceBilin_apply_eq_cov IsGaussian.memLp_two_id,
      covarianceBilin_multivariateGaussian (hK I),
      covariance_map (Measurable.aestronglyMeasurable (by fun_prop))
        (Measurable.aestronglyMeasurable (by fun_prop)) hm_lp.aemeasurable]
    have hproj (k : I) :
        (fun u : EuclideanSpace ℝ I ↦ ⟪(EuclideanSpace.basisFun I ℝ).toBasis k, u⟫) ∘
          (⇑eLp ∘ fun ω ↦ I.restrict (X · ω)) = X k := by
      ext ω; simp [eLp, PiLp.inner_apply, Finset.restrict_def]
    rw [hproj i, hproj j, hcov i j]; simp

end CanonicalGaussianProcess

/-! ### Canonical coordinate realization of real pre-Brownian motion on `ℝ≥0 → ℝ` -/

namespace BrownianReal

/-- **Canonical coordinate law of real pre-Brownian motion** on the path space `ℝ≥0 → ℝ`,
constructed as the Kolmogorov projective limit of `BrownianReal.projectiveFamily`. -/
noncomputable def canonicalLaw : Measure (ℝ≥0 → ℝ) :=
  projectiveLimitExtension projectiveFamily isProjectiveMeasureFamily_projectiveFamily

/-- Explicit `projectiveLimitExtension` definition of `BrownianReal.canonicalLaw`. -/
theorem canonicalLaw_def : canonicalLaw =
    projectiveLimitExtension projectiveFamily isProjectiveMeasureFamily_projectiveFamily := rfl

/-- `BrownianReal.canonicalLaw` coincides with `gaussianProcessLaw 0 min isCovarianceKernel_min`. -/
theorem canonicalLaw_eq_gaussianProcessLaw : canonicalLaw =
    gaussianProcessLaw 0 (fun s t : ℝ≥0 ↦ min (s : ℝ) (t : ℝ)) isCovarianceKernel_min :=
  projectiveLimit_eq_of_isProjectiveLimit _ fun I ↦ by
    rw [canonicalLaw, map_restrict_projectiveLimit, gaussianProjectiveFamily_zero_min]

/-- `BrownianReal.canonicalLaw` is a probability measure on `ℝ≥0 → ℝ`. -/
instance instIsProbabilityMeasureCanonicalLaw : IsProbabilityMeasure canonicalLaw :=
  instIsProbabilityMeasureProjectiveLimit _ _

/-- Pushing `BrownianReal.canonicalLaw` forward along `I.restrict` recovers `projectiveFamily I`. -/
@[simp, grind =]
theorem map_restrict_canonicalLaw (I : Finset ℝ≥0) :
    canonicalLaw.map I.restrict = projectiveFamily I := map_restrict_projectiveLimit _ _ I

/-- **Canonical Pre-Brownian Motion Realization**: the coordinate evaluation process
`(t, ω) ↦ ω t` on `(ℝ≥0 → ℝ, BrownianReal.canonicalLaw)` satisfies `IsPreBrownianReal`. -/
theorem isPreBrownianReal_eval : IsPreBrownianReal (fun t (ω : ℝ≥0 → ℝ) ↦ ω t) canonicalLaw :=
  ⟨fun I ↦ ⟨(Finset.measurable_restrict I).aemeasurable, map_restrict_canonicalLaw I⟩⟩

/-- Unconditional `[Nontrivial]` existence witness for `IsPreBrownianReal` on `ℝ≥0`, realized
directly on the canonical product space `ℝ≥0 → ℝ` without path-gluing. -/
theorem exists_nontrivial_isPreBrownianReal :
    ∃ (Ω : Type) (_ : Nontrivial Ω) (_ : MeasurableSpace Ω) (P : Measure Ω)
      (_ : IsProbabilityMeasure P) (B : ℝ≥0 → Ω → ℝ),
      (∀ t, Measurable (B t)) ∧ IsPreBrownianReal B P ∧ Var[B 1; P] = 1 := by
  refine ⟨ℝ≥0 → ℝ, inferInstance, inferInstance, canonicalLaw, inferInstance,
    fun t ω ↦ ω t, fun t ↦ measurable_pi_apply t, isPreBrownianReal_eval, ?_⟩
  rw [← covariance_self (measurable_pi_apply (1 : ℝ≥0)).aemeasurable,
    isPreBrownianReal_eval.covariance_fun_eval 1 1]
  simp

end BrownianReal

end ProbabilityTheory
