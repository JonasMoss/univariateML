module

public import PaperLib.Probability.CentralLimitTheorem.LindebergFeller
public import Mathlib.Probability.Distributions.Gaussian.Multivariate
public import TauCeti.Probability.Moments.Covariance

import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.CentralLimitTheorem
import TauCeti.MeasureTheory.Function.TendstoInDistribution
import TauCeti.Probability.Distributions.Gaussian.Affine
import TauCeti.Probability.Distributions.Gaussian.Transforms

/-!
# Multivariate Cramér–Wold Central Limit Theorems and the Normed-Space Stochastic Delta Method

In finite-dimensional real inner product spaces, the Cramér–Wold device reduces weak convergence of
probability laws and convergence in distribution across varying probability spaces to scalar
inner-product projections. Specializing to `EuclideanSpace ℝ ι` identifies every directional
projection of `ProbabilityTheory.multivariateGaussian m S` (`S.PosSemidef`) with a univariate real
Gaussian law `ProbabilityTheory.gaussianReal`, allowing both the multivariate i.i.d. Lindeberg–Lévy
central limit theorem and the multivariate triangular-array Lindeberg–Feller central limit theorem
to hold unconditionally for general positive semidefinite (possibly singular) covariance matrices.
Composing `r i`-scaled fluctuations in second-countable real normed Borel spaces with maps that are
Fréchet differentiable at a single target parameter `θ` yields the normed-space stochastic delta
method together with scalar-gradient and Jacobian-matrix Gaussian specializations.

## Main declarations

* `MeasureTheory.tendstoInDistribution_iff_forall_inner`,
  `MeasureTheory.ProbabilityMeasure.tendsto_iff_forall_map_inner`: varying-space and
  `ProbabilityMeasure` Cramér–Wold projection characterizations along countably generated filters on
  finite-dimensional real inner product Borel spaces.
* `ProbabilityTheory.map_inner_right_multivariateGaussian`,
  `ProbabilityTheory.hasLaw_inner_right_multivariateGaussian`,
  `ProbabilityTheory.tendstoInDistribution_multivariateGaussian_iff`,
  `ProbabilityTheory.tendsto_probabilityMeasure_multivariateGaussian_iff`: directional Gaussian
  projection law and Cramér–Wold characterizations of convergence to `multivariateGaussian m S`.
* `ProbabilityTheory.covMatrix_map_apply`, `ProbabilityTheory.posSemidef_covMatrix_map`,
  `ProbabilityTheory.tendstoInDistribution_inv_sqrt_smul_sum_sub_multivariateGaussian`:
  entrywise covariance identification, positive semidefiniteness of `TauCeti.covMatrix (P.map X)`,
  and the multivariate i.i.d. Lindeberg–Lévy central limit theorem.
* `ProbabilityTheory.isLindebergArray_inner_right`,
  `ProbabilityTheory.tendstoInDistribution_sum_multivariateGaussian_of_lindeberg`: projection
  stability of the Lindeberg condition and the multivariate triangular-array Lindeberg–Feller
  central limit theorem.
* `MeasureTheory.tendsto_measureReal_norm_sub_ge_of_tendstoInDistribution_smul`,
  `MeasureTheory.tendsto_measureReal_norm_smul_sub_fderiv_ge`,
  `MeasureTheory.TendstoInDistribution.smul_sub_of_hasFDerivAt`,
  `MeasureTheory.TendstoInDistribution.smul_sub_of_measurable_of_hasFDerivAt`: consistency,
  asymptotic Fréchet linearization in probability, and the normed-space stochastic delta method.
* `ProbabilityTheory.tendstoInDistribution_smul_sub_gaussianReal_of_hasFDerivAt`,
  `ProbabilityTheory.posSemidef_mul_mul_transpose`,
  `ProbabilityTheory.tendstoInDistribution_smul_sub_multivariateGaussian_toEuclideanLin`,
  `ProbabilityTheory.tendstoInDistribution_smul_sub_multivariateGaussian_toEuclideanCLM`,
  `ProbabilityTheory.exists_multivariate_clt_and_delta_witness`: scalar-gradient and
  Jacobian-matrix Gaussian delta methods, plus an active non-vacuity witness on
  `EuclideanSpace ℝ (Fin 2)`.
-/

public section

open Filter MeasureTheory ProbabilityTheory Set WithLp
open scoped ENNReal NNReal RealInnerProductSpace Topology

/-! ### 1. Varying-Space Cramér–Wold Theorem and Gaussian Projection Characterizations -/

namespace MeasureTheory

section VaryingSpaceCramerWold

variable {J E Ω' : Type*} {Ω : J → Type*} [∀ i, MeasurableSpace (Ω i)]
  {P : (i : J) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
  [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {l : Filter J} [l.IsCountablyGenerated]
  {X : (i : J) → Ω i → E} {Z : Ω' → E}

/-- **Varying-space Cramér–Wold theorem**: on a finite-dimensional real inner product Borel space
`E`, convergence in distribution `X i → Z` along a countably generated filter `l` across
probability spaces `(Ω i, P i)` is equivalent to convergence in distribution of all scalar
inner-product projections `ω ↦ ⟪X i ω, u⟫` to `ω' ↦ ⟪Z ω', u⟫`. -/
theorem tendstoInDistribution_iff_forall_inner
    (hX : ∀ i, AEMeasurable (X i) (P i)) (hZ : AEMeasurable Z P') :
    TendstoInDistribution X l Z P P' ↔
      ∀ u : E, TendstoInDistribution (fun i ω ↦ ⟪X i ω, u⟫) l (fun ω' ↦ ⟪Z ω', u⟫) P P' := by
  refine ⟨fun h u ↦ h.continuous_comp (g := fun x : E ↦ ⟪x, u⟫)
      (continuous_id.inner continuous_const), fun h ↦ ?_⟩
  rw [tendstoInDistribution_iff_forall_seq_tendsto hX hZ]
  intro s hs
  refine TendstoInDistribution.of_tendsto_charFun (fun n ↦ hX (s n)) hZ fun u ↦ ?_
  rw [charFun_map_eq_charFun_map_inner_one hZ]
  exact (((h u).comp_tendsto hs).tendsto_charFun 1).congr fun n ↦
    (charFun_map_eq_charFun_map_inner_one (hX (s n)) u).symm

end VaryingSpaceCramerWold

namespace ProbabilityMeasure

/-- **Cramér–Wold weak-convergence characterization** for `ProbabilityMeasure`s on a
finite-dimensional real inner product Borel space `E` along a countably generated filter `l`. -/
theorem tendsto_iff_forall_map_inner {J E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] {l : Filter J}
    [l.IsCountablyGenerated] {μs : J → ProbabilityMeasure E} {μ : ProbabilityMeasure E} :
    Tendsto μs l (𝓝 μ) ↔
      ∀ u : E, Tendsto (fun i ↦ (μs i).map (fun x : E ↦ ⟪x, u⟫)) l
        (𝓝 (μ.map (fun x : E ↦ ⟪x, u⟫))) := by
  let X : J → E → E := fun _ ↦ id
  have hmap_id (ν : ProbabilityMeasure E) :
      (⟨(ν : Measure E).map id, inferInstance⟩ : ProbabilityMeasure E) = ν :=
    ProbabilityMeasure.toMeasure_injective Measure.map_id
  have h_lhs : Tendsto μs l (𝓝 μ) ↔
      TendstoInDistribution X l (id : E → E) (fun i ↦ (μs i : Measure E)) (μ : Measure E) := by
    refine ⟨fun h ↦ ⟨fun _ ↦ aemeasurable_id, aemeasurable_id, ?_⟩, fun h ↦ ?_⟩
    · simp_rw [X, hmap_id]; exact h
    · have ht := h.tendsto; simp_rw [X, hmap_id] at ht; exact ht
  rw [h_lhs, tendstoInDistribution_iff_forall_inner (fun _ ↦ aemeasurable_id) aemeasurable_id]
  refine forall_congr' fun u ↦ ⟨fun h ↦ h.tendsto, fun h ↦
    ⟨fun _ ↦ (continuous_id.inner continuous_const).measurable.aemeasurable,
      (continuous_id.inner continuous_const).measurable.aemeasurable, h⟩⟩

end ProbabilityMeasure

end MeasureTheory

namespace ProbabilityTheory

section GaussianCramerWold

variable {ι : Type*} [Fintype ι] [DecidableEq ι]

/-- Pushforward of `multivariateGaussian m S` (`S.PosSemidef`) under the right inner-product
projection `z ↦ ⟪z, u⟫` is the real Gaussian law with mean `⟪m, u⟫` and variance `uᵀ S u`. -/
theorem map_inner_right_multivariateGaussian (m u : EuclideanSpace ℝ ι) {S : Matrix ι ι ℝ}
    (hS : S.PosSemidef) :
    (multivariateGaussian m S).map (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫) =
      gaussianReal ⟪m, u⟫ ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩ := by
  have hcomm : (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫) = fun z ↦ ⟪u, z⟫ := by
    ext z; exact real_inner_comm u z
  have hv : ⟪u, S.toEuclideanLin u⟫.toNNReal =
      ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩ := by
    apply NNReal.coe_injective
    have heq : ⟪u, S.toEuclideanLin u⟫ = u.ofLp ⬝ᵥ S.mulVec u.ofLp := by
      simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, Matrix.toLpLin_apply,
        Matrix.mulVec, dotProduct, mul_comm]
    have hnn : 0 ≤ u.ofLp ⬝ᵥ S.mulVec u.ofLp := hS.dotProduct_mulVec_nonneg u.ofLp
    rw [heq, Real.coe_toNNReal _ hnn]
    rfl
  rw [hcomm, TauCeti.Probability.map_inner_multivariateGaussian m u hS, real_inner_comm m u, hv]

/-- If `Z` has law `multivariateGaussian m S` (`S.PosSemidef`) under `P'`, then for every
direction `u : EuclideanSpace ℝ ι`, `ω' ↦ ⟪Z ω', u⟫` has law
`gaussianReal ⟪m, u⟫ ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩`. -/
theorem hasLaw_inner_right_multivariateGaussian {Ω' : Type*} [MeasurableSpace Ω']
    {P' : Measure Ω'} {Z : Ω' → EuclideanSpace ℝ ι} {m : EuclideanSpace ℝ ι}
    {S : Matrix ι ι ℝ} (hS : S.PosSemidef) (hZ : HasLaw Z (multivariateGaussian m S) P')
    (u : EuclideanSpace ℝ ι) :
    HasLaw (fun ω' ↦ ⟪Z ω', u⟫)
      (gaussianReal ⟪m, u⟫ ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩) P' := by
  let proj : EuclideanSpace ℝ ι → ℝ := fun z ↦ ⟪z, u⟫
  have hmeas : Measurable proj := (continuous_id.inner continuous_const).measurable
  refine ⟨hmeas.comp_aemeasurable hZ.aemeasurable, ?_⟩
  change P'.map (proj ∘ Z) = _
  rw [← AEMeasurable.map_map_of_aemeasurable hmeas.aemeasurable hZ.aemeasurable, hZ.map_eq,
    map_inner_right_multivariateGaussian m u hS]

private lemma tendstoInDistribution_congr_target_law {J E Ω₁ Ω₂ : Type*} {Ω : J → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : J) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [MeasurableSpace Ω₁] {P₁ : Measure Ω₁} [IsProbabilityMeasure P₁]
    [MeasurableSpace Ω₂] {P₂ : Measure Ω₂} [IsProbabilityMeasure P₂]
    [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E]
    {X : (i : J) → Ω i → E} {Z₁ : Ω₁ → E} {Z₂ : Ω₂ → E} {l : Filter J}
    (hZ₁ : AEMeasurable Z₁ P₁) (hZ₂ : AEMeasurable Z₂ P₂) (hmap : P₁.map Z₁ = P₂.map Z₂) :
    TendstoInDistribution X l Z₁ P P₁ ↔ TendstoInDistribution X l Z₂ P P₂ := by
  have hpm : (⟨P₁.map Z₁, inferInstance⟩ : ProbabilityMeasure E) = ⟨P₂.map Z₂, inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective hmap
  exact ⟨fun h ↦ ⟨h.forall_aemeasurable, hZ₂, hpm ▸ h.tendsto⟩,
    fun h ↦ ⟨h.forall_aemeasurable, hZ₁, hpm.symm ▸ h.tendsto⟩⟩

/-- **Gaussian Cramér–Wold projection characterization (`TendstoInDistribution` form)**: along a
countably generated filter `l`, random vectors `X i : Ω i → EuclideanSpace ℝ ι` converge in
distribution to `Z` (`HasLaw Z (multivariateGaussian m S) P'`, `S.PosSemidef`) if and only if for
every `u : EuclideanSpace ℝ ι`, the projections `ω ↦ ⟪X i ω, u⟫` converge in distribution to
`gaussianReal ⟪m, u⟫ ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩`. -/
theorem tendstoInDistribution_multivariateGaussian_iff {J Ω' : Type*} {Ω : J → Type*}
    [∀ i, MeasurableSpace (Ω i)] {P : (i : J) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {l : Filter J} [l.IsCountablyGenerated] {X : (i : J) → Ω i → EuclideanSpace ℝ ι}
    {Z : Ω' → EuclideanSpace ℝ ι} {m : EuclideanSpace ℝ ι} {S : Matrix ι ι ℝ}
    (hS : S.PosSemidef) (hX : ∀ i, AEMeasurable (X i) (P i))
    (hZ : HasLaw Z (multivariateGaussian m S) P') :
    TendstoInDistribution X l Z P P' ↔
      ∀ u : EuclideanSpace ℝ ι,
        TendstoInDistribution (fun i ω ↦ ⟪X i ω, u⟫) l (id : ℝ → ℝ) P
          (gaussianReal ⟪m, u⟫
            (NNReal.mk (u.ofLp ⬝ᵥ S.mulVec u.ofLp) (hS.dotProduct_mulVec_nonneg u.ofLp))) := by
  rw [tendstoInDistribution_iff_forall_inner hX hZ.aemeasurable]
  refine forall_congr' fun u ↦ ?_
  have hZu := hasLaw_inner_right_multivariateGaussian hS hZ u
  exact tendstoInDistribution_congr_target_law hZu.aemeasurable aemeasurable_id
    (hZu.map_eq.trans Measure.map_id.symm)

/-- **Gaussian Cramér–Wold projection characterization (`ProbabilityMeasure` form)**: along a
countably generated filter `l`, probability measures `μs i` on `EuclideanSpace ℝ ι` converge weakly
to `multivariateGaussian m S` (`S.PosSemidef`) if and only if for every `u : EuclideanSpace ℝ ι`,
their directional pushforwards under `z ↦ ⟪z, u⟫` converge weakly to
`gaussianReal ⟪m, u⟫ ⟨u.ofLp ⬝ᵥ S.mulVec u.ofLp, hS.dotProduct_mulVec_nonneg u.ofLp⟩`. -/
theorem tendsto_probabilityMeasure_multivariateGaussian_iff {J : Type*} {l : Filter J}
    [l.IsCountablyGenerated] {μs : J → ProbabilityMeasure (EuclideanSpace ℝ ι)}
    {m : EuclideanSpace ℝ ι} {S : Matrix ι ι ℝ} (hS : S.PosSemidef) :
    Tendsto μs l (𝓝 (⟨multivariateGaussian m S, inferInstance⟩ :
        ProbabilityMeasure (EuclideanSpace ℝ ι))) ↔
      ∀ u : EuclideanSpace ℝ ι,
        Tendsto (fun i ↦ (μs i).map (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫)) l
          (𝓝 (⟨gaussianReal ⟪m, u⟫
            (NNReal.mk (u.ofLp ⬝ᵥ S.mulVec u.ofLp) (hS.dotProduct_mulVec_nonneg u.ofLp)),
            inferInstance⟩ : ProbabilityMeasure ℝ)) := by
  refine ProbabilityMeasure.tendsto_iff_forall_map_inner.trans (forall_congr' fun u ↦ ?_)
  let μ_lim : ProbabilityMeasure (EuclideanSpace ℝ ι) := ⟨multivariateGaussian m S, inferInstance⟩
  let ν_lim : ProbabilityMeasure ℝ :=
    ⟨gaussianReal ⟪m, u⟫
      (NNReal.mk (u.ofLp ⬝ᵥ S.mulVec u.ofLp) (hS.dotProduct_mulVec_nonneg u.ofLp)), inferInstance⟩
  have heq : ProbabilityMeasure.map μ_lim (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫) = ν_lim :=
    ProbabilityMeasure.toMeasure_injective (map_inner_right_multivariateGaussian m u hS)
  change Tendsto _ l (𝓝 (ProbabilityMeasure.map μ_lim (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫))) ↔
    Tendsto _ l (𝓝 ν_lim)
  rw [heq]

end GaussianCramerWold

/-! ### 2. Multivariate Lindeberg–Lévy and Triangular-Array Lindeberg–Feller CLTs -/

section MultivariateIIDCLT

variable {ι Ω : Type*} [Fintype ι] [MeasurableSpace Ω] {P : Measure Ω}

/-- For a square-integrable random vector `X : Ω → EuclideanSpace ℝ ι`, the `(a, b)` entry of
`TauCeti.covMatrix (P.map X)` equals the coordinate covariance
`cov[fun ω ↦ X ω a, fun ω ↦ X ω b; P]`. -/
theorem covMatrix_map_apply {X : Ω → EuclideanSpace ℝ ι} (hX : MemLp X 2 P) (a b : ι) :
    TauCeti.covMatrix (P.map X) a b = cov[fun ω ↦ X ω a, fun ω ↦ X ω b; P] := by
  have hXm : AEMeasurable X P := hX.aestronglyMeasurable.aemeasurable
  rw [TauCeti.covMatrix_apply, covariance_map_fun (by fun_prop) (by fun_prop) hXm]

/-- For a square-integrable random vector `X : Ω → EuclideanSpace ℝ ι` on a finite measure space,
the pushforward covariance matrix `TauCeti.covMatrix (P.map X)` is symmetric positive
semidefinite. -/
theorem posSemidef_covMatrix_map [IsFiniteMeasure P] {X : Ω → EuclideanSpace ℝ ι}
    (hX : MemLp X 2 P) : (TauCeti.covMatrix (P.map X)).PosSemidef :=
  TauCeti.posSemidef_covMatrix (P.map X)
    ((memLp_map_measure_iff aestronglyMeasurable_id hX.aestronglyMeasurable.aemeasurable).mpr hX)

private lemma variance_inner_right_eq_dotProduct_covMatrix_map [IsFiniteMeasure P]
    {X : Ω → EuclideanSpace ℝ ι} (hX : MemLp X 2 P) (u : EuclideanSpace ℝ ι) :
    Var[fun ω ↦ ⟪X ω, u⟫; P] = u.ofLp ⬝ᵥ (TauCeti.covMatrix (P.map X)).mulVec u.ofLp := by
  classical
  have hXm : AEMeasurable X P := hX.aestronglyMeasurable.aemeasurable
  have hmap : MemLp id 2 (P.map X) := (memLp_map_measure_iff aestronglyMeasurable_id hXm).mpr hX
  have hcomm : (fun ω ↦ ⟪X ω, u⟫) = (fun z : EuclideanSpace ℝ ι ↦ ⟪u, z⟫) ∘ X := by
    ext ω; exact real_inner_comm u (X ω)
  rw [hcomm, ← variance_map (by fun_prop) hXm, ← covariance_self (by fun_prop),
    ← covarianceBilin_apply_eq_cov hmap, TauCeti.covarianceBilin_eq_covMatrix (P.map X) hmap u u]
  simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, Matrix.toLpLin_apply,
    Matrix.mulVec, dotProduct, mul_comm]

/-- **Multivariate i.i.d. Lindeberg–Lévy central limit theorem**: for mutually independent,
identically distributed random vectors `X : ℕ → Ω → EuclideanSpace ℝ ι` on a probability space
`(Ω, P)` with `MemLp (X 0) 2 P`, the centered and `(√n)⁻¹`-normalized partial sums converge in
distribution as `n → ∞` to any random vector `Z` with law
`multivariateGaussian 0 (TauCeti.covMatrix (P.map (X 0)))` (including singular covariance
matrices). -/
theorem tendstoInDistribution_inv_sqrt_smul_sum_sub_multivariateGaussian [DecidableEq ι]
    [IsProbabilityMeasure P] {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {X : ℕ → Ω → EuclideanSpace ℝ ι}
    {Z : Ω' → EuclideanSpace ℝ ι} (hindep : iIndepFun X P)
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (hLp : MemLp (X 0) 2 P)
    (hZ : HasLaw Z (multivariateGaussian 0 (TauCeti.covMatrix (P.map (X 0)))) P') :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (√(n : ℝ))⁻¹ • (∑ k ∈ Finset.range n, X k ω - (n : ℝ) • ∫ ω', X 0 ω' ∂P))
      atTop Z (fun _ ↦ P) P' := by
  have hS : (TauCeti.covMatrix (P.map (X 0))).PosSemidef := posSemidef_covMatrix_map hLp
  have hmeas_sum (n : ℕ) :
      AEMeasurable (fun ω ↦ (√(n : ℝ))⁻¹ •
        (∑ k ∈ Finset.range n, X k ω - (n : ℝ) • ∫ ω', X 0 ω' ∂P)) P := by
    have hsum : AEMeasurable (fun ω ↦ ∑ k ∈ Finset.range n, X k ω) P :=
      Finset.aemeasurable_fun_sum (Finset.range n) fun k _ ↦ (hident k).aemeasurable_fst
    exact (measurable_const_smul (√(n : ℝ))⁻¹).comp_aemeasurable
      (hsum.sub_const ((n : ℝ) • ∫ ω', X 0 ω' ∂P))
  rw [tendstoInDistribution_multivariateGaussian_iff hS hmeas_sum hZ]
  intro u
  let Y : ℕ → Ω → ℝ := fun k ω ↦ ⟪X k ω, u⟫
  have hproj_meas : Measurable (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫) :=
    (continuous_id.inner continuous_const).measurable
  have hY_indep : iIndepFun Y P := hindep.comp (fun _ z ↦ ⟪z, u⟫) (fun _ ↦ hproj_meas)
  have hY_ident (k : ℕ) : IdentDistrib (Y k) (Y 0) P P := (hident k).comp hproj_meas
  have hY_Lp : MemLp (Y 0) 2 P := by
    have h1 : Y 0 = ⇑(innerSL ℝ u) ∘ X 0 := by ext ω; exact real_inner_comm u (X 0 ω)
    rw [h1]; exact (innerSL ℝ u).comp_memLp' hLp
  have hY_mean : ∫ ω', Y 0 ω' ∂P = ⟪∫ ω', X 0 ω' ∂P, u⟫ := by
    have h1 : (fun ω' ↦ Y 0 ω') = fun ω' ↦ innerSL ℝ u (X 0 ω') := by
      ext ω'; exact real_inner_comm u (X 0 ω')
    rw [h1, (innerSL ℝ u).integral_comp_comm (hLp.integrable one_le_two), innerSL_apply_apply,
      real_inner_comm]
  let vu : ℝ≥0 := NNReal.mk (u.ofLp ⬝ᵥ (TauCeti.covMatrix (P.map (X 0))).mulVec u.ofLp)
    (hS.dotProduct_mulVec_nonneg u.ofLp)
  have hv_eq : Var[Y 0; P].toNNReal = vu := by
    apply NNReal.coe_injective
    have hnn : 0 ≤ u.ofLp ⬝ᵥ (TauCeti.covMatrix (P.map (X 0))).mulVec u.ofLp :=
      hS.dotProduct_mulVec_nonneg u.ofLp
    rw [variance_inner_right_eq_dotProduct_covMatrix_map hLp u, Real.coe_toNNReal _ hnn]
    rfl
  have h1d := tendstoInDistribution_inv_sqrt_mul_sum_sub
    (P' := gaussianReal 0 vu) (Y := id) (hv_eq ▸ HasLaw.id) hY_Lp hY_indep hY_ident
  have hpt (n : ℕ) (ω : Ω) :
      (√(n : ℝ))⁻¹ * (∑ k ∈ Finset.range n, Y k ω - (n : ℝ) * ∫ ω', Y 0 ω' ∂P) =
        ⟪(√(n : ℝ))⁻¹ • (∑ k ∈ Finset.range n, X k ω - (n : ℝ) • ∫ ω', X 0 ω' ∂P), u⟫ := by
    rw [real_inner_smul_left, inner_sub_left, sum_inner, real_inner_smul_left, hY_mean]
  simpa only [inner_zero_left, hpt] using h1d

end MultivariateIIDCLT

section MultivariateLindebergFeller

variable {ι : Type*} [Fintype ι] {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
  {P : (n : ℕ) → Measure (Ω n)}

/-- **Directional stability of the Lindeberg condition**: if a Euclidean triangular array
`X : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι` is row-wise in `L²(P n)` and satisfies the vector
Lindeberg tail condition, then every scalar projection `(n, j, ω) ↦ ⟪X n j ω, u⟫` satisfies
`ProbabilityTheory.IsLindebergArray`. -/
theorem isLindebergArray_inner_right {X : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι} {k : ℕ → ℕ}
    (hLp : ∀ n, ∀ j < k n, MemLp (X n j) 2 (P n))
    (hlind : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
        ∫ ω in {ω | ε < ‖X n j ω‖}, ‖X n j ω‖ ^ 2 ∂P n) atTop (𝓝 0))
    (u : EuclideanSpace ℝ ι) :
    IsLindebergArray (fun n j ω ↦ ⟪X n j ω, u⟫) k P := by
  have hmem (n : ℕ) {j : ℕ} (hj : j < k n) : MemLp (fun ω ↦ ⟪X n j ω, u⟫) 2 (P n) := by
    have h1 : (fun ω ↦ ⟪X n j ω, u⟫) = ⇑(innerSL ℝ u) ∘ X n j := by
      ext ω; exact real_inner_comm u (X n j ω)
    rw [h1]; exact (innerSL ℝ u).comp_memLp' (hLp n j hj)
  rw [isLindebergArray_iff]
  refine ⟨fun n j hj ↦ hmem n hj, fun ε hε ↦ ?_⟩
  by_cases hu : u = 0
  · subst hu; simp
  · have hu_pos : 0 < ‖u‖ := norm_pos_iff.mpr hu
    have hdom : Tendsto (fun n ↦ ‖u‖ ^ 2 * ∑ j ∈ Finset.range (k n),
        ∫ ω in {ω | ε / ‖u‖ < ‖X n j ω‖}, ‖X n j ω‖ ^ 2 ∂P n) atTop (𝓝 0) := by
      simpa using (hlind (ε / ‖u‖) (div_pos hε hu_pos)).const_mul (‖u‖ ^ 2)
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hdom
      (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) fun n ↦ ?_
    rw [Finset.mul_sum]; refine Finset.sum_le_sum fun j hj ↦ ?_
    have hjk : j < k n := Finset.mem_range.mp hj
    have hnorm_sq : Integrable (fun ω ↦ ‖X n j ω‖ ^ 2) (P n) :=
      (memLp_two_iff_integrable_sq_norm (hLp n j hjk).aestronglyMeasurable).mp (hLp n j hjk)
    have hsub : {ω : Ω n | ε < |⟪X n j ω, u⟫|} ⊆ {ω : Ω n | ε / ‖u‖ < ‖X n j ω‖} := fun ω hω ↦ by
      simp only [Set.mem_ofPred_eq] at hω ⊢
      rw [div_lt_iff₀ hu_pos]
      exact hω.trans_le (abs_real_inner_le_norm (X n j ω) u)
    calc
      ∫ ω in {ω | ε < |⟪X n j ω, u⟫|}, ⟪X n j ω, u⟫ ^ 2 ∂P n
          ≤ ∫ ω in {ω | ε < |⟪X n j ω, u⟫|}, ‖u‖ ^ 2 * ‖X n j ω‖ ^ 2 ∂P n := by
        refine setIntegral_mono (hmem n hjk).integrable_sq.integrableOn
          (hnorm_sq.const_mul (‖u‖ ^ 2)).integrableOn fun ω ↦ ?_
        have hcs := abs_real_inner_le_norm (X n j ω) u
        nlinarith [sq_abs ⟪X n j ω, u⟫, abs_nonneg ⟪X n j ω, u⟫, norm_nonneg (X n j ω),
          norm_nonneg u]
      _ ≤ ∫ ω in {ω | ε / ‖u‖ < ‖X n j ω‖}, ‖u‖ ^ 2 * ‖X n j ω‖ ^ 2 ∂P n :=
        setIntegral_mono_set (hnorm_sq.const_mul (‖u‖ ^ 2)).integrableOn
          (.of_forall fun _ ↦ by positivity) (.of_forall hsub)
      _ = ‖u‖ ^ 2 * ∫ ω in {ω | ε / ‖u‖ < ‖X n j ω‖}, ‖X n j ω‖ ^ 2 ∂P n :=
        integral_const_mul _ _

private lemma tendsto_sum_integral_inner_sq {X : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι}
    {k : ℕ → ℕ} {S : Matrix ι ι ℝ} (hLp : ∀ n, ∀ j < k n, MemLp (X n j) 2 (P n))
    (hcov : ∀ a b : ι, Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
      ∫ ω, X n j ω a * X n j ω b ∂P n) atTop (𝓝 (S a b)))
    (u : EuclideanSpace ℝ ι) :
    Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, ⟪X n j ω, u⟫ ^ 2 ∂P n)
      atTop (𝓝 (u.ofLp ⬝ᵥ S.mulVec u.ofLp)) := by
  have hint_prod (n : ℕ) {j : ℕ} (hj : j < k n) (a b : ι) :
      Integrable (fun ω ↦ u.ofLp a * u.ofLp b * (X n j ω a * X n j ω b)) (P n) := by
    have ha : MemLp (fun ω ↦ X n j ω a) 2 (P n) :=
      (EuclideanSpace.proj (𝕜 := ℝ) a).comp_memLp' (hLp n j hj)
    have hb : MemLp (fun ω ↦ X n j ω b) 2 (P n) :=
      (EuclideanSpace.proj (𝕜 := ℝ) b).comp_memLp' (hLp n j hj)
    exact (ha.integrable_mul hb).const_mul _
  have heq (n : ℕ) :
      ∑ j ∈ Finset.range (k n), ∫ ω, ⟪X n j ω, u⟫ ^ 2 ∂P n =
        ∑ a : ι, ∑ b : ι, u a * u b *
          ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω a * X n j ω b ∂P n := by
    have hj_eq {j : ℕ} (hj : j < k n) :
        ∫ ω, ⟪X n j ω, u⟫ ^ 2 ∂P n =
          ∑ a : ι, ∑ b : ι, u a * u b * ∫ ω, X n j ω a * X n j ω b ∂P n := by
      have hpt (ω : Ω n) : ⟪X n j ω, u⟫ ^ 2 =
          ∑ a : ι, ∑ b : ι, u.ofLp a * u.ofLp b * (X n j ω a * X n j ω b) := by
        simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial, sq, Finset.sum_mul,
          Finset.mul_sum]
        exact Finset.sum_congr rfl fun _ _ ↦ Finset.sum_congr rfl fun _ _ ↦ by ring
      simp_rw [hpt]
      rw [integral_finsetSum Finset.univ fun a _ ↦
        integrable_finsetSum Finset.univ fun b _ ↦ hint_prod n hj a b]
      refine Finset.sum_congr rfl fun a _ ↦ ?_
      rw [integral_finsetSum Finset.univ fun b _ ↦ hint_prod n hj a b]
      exact Finset.sum_congr rfl fun b _ ↦ integral_const_mul _ _
    calc
      ∑ j ∈ Finset.range (k n), ∫ ω, ⟪X n j ω, u⟫ ^ 2 ∂P n
          = ∑ j ∈ Finset.range (k n), ∑ a : ι, ∑ b : ι,
              u a * u b * ∫ ω, X n j ω a * X n j ω b ∂P n :=
        Finset.sum_congr rfl fun j hj ↦ hj_eq (Finset.mem_range.mp hj)
      _ = ∑ a : ι, ∑ b : ι, ∑ j ∈ Finset.range (k n),
            u a * u b * ∫ ω, X n j ω a * X n j ω b ∂P n := by
        rw [Finset.sum_comm]
        exact Finset.sum_congr rfl fun _ _ ↦ Finset.sum_comm
      _ = ∑ a : ι, ∑ b : ι, u a * u b *
            ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω a * X n j ω b ∂P n :=
        Finset.sum_congr rfl fun _ _ ↦ Finset.sum_congr rfl fun _ _ ↦
          (Finset.mul_sum _ _ _).symm
  simp_rw [heq]
  have htarget : u.ofLp ⬝ᵥ S.mulVec u.ofLp = ∑ a : ι, ∑ b : ι, u a * u b * S a b := by
    simp only [dotProduct, Matrix.mulVec, Finset.mul_sum]
    exact Finset.sum_congr rfl fun _ _ ↦ Finset.sum_congr rfl fun _ _ ↦ by ring
  rw [htarget]
  exact tendsto_finsetSum Finset.univ fun a _ ↦ tendsto_finsetSum Finset.univ fun b _ ↦
    (hcov a b).const_mul (u a * u b)

/-- **Multivariate triangular-array Lindeberg–Feller central limit theorem**: for a row-wise
mutually independent, centered, `L²` triangular array `X : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι`
satisfying the vector Lindeberg condition whose coordinatewise second-moment sums converge to a
symmetric positive semidefinite matrix `S`, the row sums `∑ j ∈ Finset.range (k n), X n j ω`
converge in distribution as `n → ∞` to any `Z` with law `multivariateGaussian 0 S`. -/
theorem tendstoInDistribution_sum_multivariateGaussian_of_lindeberg [DecidableEq ι]
    [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*} [MeasurableSpace Ω'] {P' : Measure Ω'}
    [IsProbabilityMeasure P'] {X : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι} {k : ℕ → ℕ}
    {S : Matrix ι ι ℝ} {Z : Ω' → EuclideanSpace ℝ ι} (hS : S.PosSemidef)
    (hLp : ∀ n, ∀ j < k n, MemLp (X n j) 2 (P n))
    (hindep : ∀ n, iIndepFun ((Finset.range (k n)).restrict (X n)) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0)
    (hlind : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
        ∫ ω in {ω | ε < ‖X n j ω‖}, ‖X n j ω‖ ^ 2 ∂P n) atTop (𝓝 0))
    (hcov : ∀ a b : ι, Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
      ∫ ω, X n j ω a * X n j ω b ∂P n) atTop (𝓝 (S a b)))
    (hZ : HasLaw Z (multivariateGaussian 0 S) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), X n j ω) atTop Z P P' := by
  have hmeas_sum (n : ℕ) : AEMeasurable (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω) (P n) :=
    Finset.aemeasurable_fun_sum _ fun j hj ↦
      (hLp n j (Finset.mem_range.mp hj)).aestronglyMeasurable.aemeasurable
  rw [tendstoInDistribution_multivariateGaussian_iff hS hmeas_sum hZ]
  intro u
  have hproj_meas : Measurable (fun z : EuclideanSpace ℝ ι ↦ ⟪z, u⟫) :=
    (continuous_id.inner continuous_const).measurable
  have hindep_u (n : ℕ) :
      iIndepFun ((Finset.range (k n)).restrict (fun j ω ↦ ⟪X n j ω, u⟫)) (P n) :=
    (hindep n).comp (fun _ z ↦ ⟪z, u⟫) (fun _ ↦ hproj_meas)
  have hmean_u (n : ℕ) {j : ℕ} (hj : j < k n) : ∫ ω, ⟪X n j ω, u⟫ ∂P n = 0 := by
    have h1 : (fun ω ↦ ⟪X n j ω, u⟫) = fun ω ↦ innerSL ℝ u (X n j ω) := by
      ext ω; exact real_inner_comm u (X n j ω)
    rw [h1, (innerSL ℝ u).integral_comp_comm ((hLp n j hj).integrable one_le_two), hmean n j hj,
      map_zero]
  let vu : ℝ≥0 := NNReal.mk (u.ofLp ⬝ᵥ S.mulVec u.ofLp) (hS.dotProduct_mulVec_nonneg u.ofLp)
  have hvar_u : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, ⟪X n j ω, u⟫ ^ 2 ∂P n)
      atTop (𝓝 (vu : ℝ)) := tendsto_sum_integral_inner_sq hLp hcov u
  have h1d := (isLindebergArray_inner_right hLp hlind u).tendstoInDistribution_sum hindep_u
    (fun n j hj ↦ hmean_u n hj) hvar_u (HasLaw.id (μ := gaussianReal 0 vu))
  simpa only [inner_zero_left, sum_inner] using h1d

end MultivariateLindebergFeller

end ProbabilityTheory

/-! ### 3. Normed-Space Fréchet Stochastic Delta Method and Multivariate Gaussian Specializations -/

namespace MeasureTheory

section NormedDeltaMethod

variable {J E F Ω' : Type*} {Ω : J → Type*} [∀ i, MeasurableSpace (Ω i)]
  {P : (i : J) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
  [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [NormedAddCommGroup F] [NormedSpace ℝ F]
  {l : Filter J} {r : J → ℝ} {Y : (i : J) → Ω i → E} {θ : E} {Z : Ω' → E}

private lemma exists_eventually_measureReal_norm_ge_lt
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    {η : ℝ} (hη : 0 < η) :
    ∃ R : ℝ, 1 ≤ R ∧ ∀ᶠ i in l, (P i).real {ω | R ≤ ‖r i • (Y i ω - θ)‖} < η := by
  have hZ : AEMeasurable Z P' := hXZ.aemeasurable_limit
  let μZ : ProbabilityMeasure E := ⟨P'.map Z, inferInstance⟩
  let C : ℕ → Set E := fun M ↦ {x : E | ((M : ℝ) + 1) ≤ ‖x‖}
  have hC_closed (M : ℕ) : IsClosed (C M) := isClosed_le continuous_const continuous_norm
  have hC_anti : Antitone C := fun a b hab x hx ↦ by
    change ((a : ℝ) + 1) ≤ ‖x‖
    have hbx : ((b : ℝ) + 1) ≤ ‖x‖ := hx
    have hab' : (a : ℝ) ≤ (b : ℝ) := Nat.cast_le.mpr hab
    linarith
  have hC_inter : (⋂ M : ℕ, C M) = ∅ := by
    ext x; simp only [Set.mem_iInter, Set.mem_empty_iff_false, iff_false, not_forall, C,
      Set.mem_ofPred_eq, not_le]
    obtain ⟨M, hM⟩ := exists_nat_gt ‖x‖
    exact ⟨M, by linarith⟩
  have htend : Tendsto (fun M : ℕ ↦ (μZ : Measure E) (C M)) atTop (𝓝 0) := by
    simpa only [Function.comp_def, hC_inter, measure_empty] using
      tendsto_measure_iInter_atTop (fun M ↦ (hC_closed M).nullMeasurableSet) hC_anti
        ⟨0, measure_ne_top (μZ : Measure E) _⟩
  have hη2 : (0 : ℝ≥0∞) < ENNReal.ofReal (η / 2) := ENNReal.ofReal_pos.mpr (half_pos hη)
  obtain ⟨M, hM⟩ := (htend.eventually (gt_mem_nhds hη2)).exists
  let R : ℝ := (M : ℝ) + 1
  have hR1 : 1 ≤ R := le_add_of_nonneg_left (Nat.cast_nonneg M)
  have hlimsup :
      (l.limsup fun i ↦ ((⟨(P i).map (fun ω ↦ r i • (Y i ω - θ)), inferInstance⟩ :
        ProbabilityMeasure E) : Measure E) (C M)) ≤ (μZ : Measure E) (C M) :=
    ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hXZ.tendsto (hC_closed M)
  have hlt : (l.limsup fun i ↦ ((P i).map (fun ω ↦ r i • (Y i ω - θ))) (C M)) <
      ENNReal.ofReal η :=
    hlimsup.trans_lt (hM.trans ((ENNReal.ofReal_lt_ofReal_iff hη).mpr (half_lt_self hη)))
  refine ⟨R, hR1, ?_⟩
  filter_upwards [eventually_lt_of_limsup_lt hlt] with i hi
  have hmap : ((P i).map (fun ω ↦ r i • (Y i ω - θ))) (C M) =
      (P i) {ω | R ≤ ‖r i • (Y i ω - θ)‖} :=
    Measure.map_apply_of_aemeasurable (hXZ.forall_aemeasurable i) (hC_closed M).measurableSet
  rw [hmap] at hi
  exact ENNReal.toReal_lt_of_lt_ofReal hi

/-- **Consistency in probability from scaled distributional convergence**: if `r i → +∞` along `l`
and `r i • (Y i - θ)` converges in distribution along `l`, then `(P i).real {ω | ε ≤ ‖Y i ω - θ‖}`
tends to `0` along `l` for every `ε > 0`. -/
theorem tendsto_measureReal_norm_sub_ge_of_tendstoInDistribution_smul
    (hr : Tendsto r l atTop)
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun i ↦ (P i).real {ω | ε ≤ ‖Y i ω - θ‖}) l (𝓝 0) := by
  rw [Metric.tendsto_nhds]; intro η hη
  obtain ⟨R, hR1, hev⟩ := exists_eventually_measureReal_norm_ge_lt hXZ hη
  have hR_pos : 0 < R := zero_lt_one.trans_le hR1
  filter_upwards [hev, hr.eventually (eventually_gt_atTop (R / ε))] with i hi hri
  have hri_pos : 0 < r i := (div_pos hR_pos hε).trans hri
  have hsub : {ω : Ω i | ε ≤ ‖Y i ω - θ‖} ⊆ {ω : Ω i | R ≤ ‖r i • (Y i ω - θ)‖} :=
    fun ω (hω : ε ≤ ‖Y i ω - θ‖) ↦ by
      change R ≤ ‖r i • (Y i ω - θ)‖
      rw [norm_smul, Real.norm_of_nonneg hri_pos.le]
      exact ((div_lt_iff₀ hε).mp hri).le.trans (mul_le_mul_of_nonneg_left hω hri_pos.le)
  rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]
  exact (measureReal_mono hsub).trans_lt hi

/-- **Asymptotic Fréchet linearization in probability**: if `r i → +∞` along `l`,
`r i • (Y i - θ)` converges in distribution along `l`, and `g : E → F` has Fréchet derivative `g'`
at `θ`, then `(P i).real {ω | ε ≤ ‖r i • (g (Y i ω) - g θ) - g' (r i • (Y i ω - θ))‖} → 0` along
`l` for every `ε > 0`. -/
theorem tendsto_measureReal_norm_smul_sub_fderiv_ge
    {g : E → F} {g' : E →L[ℝ] F} (hr : Tendsto r l atTop)
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    (hg : HasFDerivAt g g' θ) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun i ↦ (P i).real
      {ω | ε ≤ ‖r i • (g (Y i ω) - g θ) - g' (r i • (Y i ω - θ))‖}) l (𝓝 0) := by
  rw [Metric.tendsto_nhds]; intro η hη
  obtain ⟨R, hR1, hev⟩ := exists_eventually_measureReal_norm_ge_lt hXZ hη
  have hR_pos : 0 < R := zero_lt_one.trans_le hR1
  have hc_pos : 0 < ε / (2 * R) := by positivity
  obtain ⟨δ, hδ_pos, hδ⟩ := Metric.eventually_nhds_iff.mp (hg.isLittleO.bound hc_pos)
  filter_upwards [hev, hr.eventually (eventually_gt_atTop (R / δ))] with i hi hri
  have hri_pos : 0 < r i := (div_pos hR_pos hδ_pos).trans hri
  have hsub : {ω : Ω i | ε ≤ ‖r i • (g (Y i ω) - g θ) - g' (r i • (Y i ω - θ))‖} ⊆
      {ω : Ω i | R ≤ ‖r i • (Y i ω - θ)‖} := fun ω hω ↦ by
    simp only [Set.mem_ofPred_eq] at hω ⊢
    by_contra! hlt
    have hnorm_Y : ‖Y i ω - θ‖ < δ := by
      rw [norm_smul, Real.norm_of_nonneg hri_pos.le] at hlt
      exact lt_of_mul_lt_mul_left (hlt.trans ((div_lt_iff₀ hδ_pos).mp hri)) hri_pos.le
    have hfderiv := hδ (by rwa [dist_eq_norm] : dist (Y i ω) θ < δ)
    have hlin : r i • (g (Y i ω) - g θ) - g' (r i • (Y i ω - θ)) =
        r i • (g (Y i ω) - g θ - g' (Y i ω - θ)) := by
      rw [map_smul, ← smul_sub]
    have hbound : ‖r i • (g (Y i ω) - g θ) - g' (r i • (Y i ω - θ))‖ < ε := by
      rw [hlin, norm_smul, Real.norm_of_nonneg hri_pos.le]
      calc
        r i * ‖g (Y i ω) - g θ - g' (Y i ω - θ)‖
            ≤ r i * (ε / (2 * R) * ‖Y i ω - θ‖) :=
          mul_le_mul_of_nonneg_left hfderiv hri_pos.le
        _ = ε / (2 * R) * (r i * ‖Y i ω - θ‖) := by ring
        _ = ε / (2 * R) * ‖r i • (Y i ω - θ)‖ := by
          rw [norm_smul, Real.norm_of_nonneg hri_pos.le]
        _ ≤ ε / (2 * R) * R := mul_le_mul_of_nonneg_left hlt.le hc_pos.le
        _ = ε / 2 := by field_simp [hR_pos.ne']
        _ < ε := half_lt_self hε
    exact not_le_of_gt hbound hω
  rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]
  exact (measureReal_mono hsub).trans_lt hi

/-- **Normed-space Fréchet stochastic delta method**: on real normed Borel spaces `E` and `F` with
`SecondCountableTopology F` along a countably generated filter `l`, if `r i → +∞`,
`r i • (Y i - θ) → Z` in distribution, `g ∘ Y i` is `(P i)`-a.e. measurable for every `i`, and
`HasFDerivAt g g' θ`, then `r i • (g (Y i ω) - g θ) → g' (Z ω')` in distribution along `l`. -/
theorem TendstoInDistribution.smul_sub_of_hasFDerivAt
    [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F] [l.IsCountablyGenerated]
    {g : E → F} {g' : E →L[ℝ] F}
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    (hr : Tendsto r l atTop) (hgY : ∀ i, AEMeasurable (fun ω ↦ g (Y i ω)) (P i))
    (hg : HasFDerivAt g g' θ) :
    TendstoInDistribution (fun i ω ↦ r i • (g (Y i ω) - g θ)) l (fun ω' ↦ g' (Z ω')) P P' :=
  tendstoInDistribution_of_tendsto_measure_dist_ge (hXZ.continuous_comp g'.continuous)
    (fun i ↦ (measurable_const_smul (r i)).comp_aemeasurable ((hgY i).sub_const (g θ)))
    fun ε hε ↦ by
      simpa only [Function.comp_def, dist_eq_norm] using
        tendsto_measureReal_norm_smul_sub_fderiv_ge hr hXZ hg hε

/-- Measurable-map convenience form of `MeasureTheory.TendstoInDistribution.smul_sub_of_hasFDerivAt`
when `Y i` is `(P i)`-almost everywhere measurable and `g : E → F` is Borel measurable. -/
theorem TendstoInDistribution.smul_sub_of_measurable_of_hasFDerivAt
    [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F] [l.IsCountablyGenerated]
    {g : E → F} {g' : E →L[ℝ] F}
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    (hr : Tendsto r l atTop) (hY : ∀ i, AEMeasurable (Y i) (P i)) (hg_meas : Measurable g)
    (hg : HasFDerivAt g g' θ) :
    TendstoInDistribution (fun i ω ↦ r i • (g (Y i ω) - g θ)) l (fun ω' ↦ g' (Z ω')) P P' :=
  hXZ.smul_sub_of_hasFDerivAt hr (fun i ↦ hg_meas.comp_aemeasurable (hY i)) hg

end NormedDeltaMethod

end MeasureTheory

namespace ProbabilityTheory

/-- For any positive semidefinite matrix `S : Matrix ι ι ℝ` and rectangular real matrix
`D : Matrix κ ι ℝ`, the congruated covariance matrix `D * S * D.transpose` is positive
semidefinite. -/
theorem posSemidef_mul_mul_transpose {ι κ : Type*} [Fintype ι] [Finite κ] {S : Matrix ι ι ℝ}
    (hS : S.PosSemidef) (D : Matrix κ ι ℝ) : (D * S * D.transpose).PosSemidef := by
  simpa only [Matrix.conjTranspose_eq_transpose_of_trivial] using hS.mul_mul_conjTranspose_same D

section MultivariateGaussianDelta

variable {J ι Ω' : Type*} [Fintype ι] [DecidableEq ι]
  {Ω : J → Type*} [∀ i, MeasurableSpace (Ω i)]
  {P : (i : J) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
  [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
  {l : Filter J} [l.IsCountablyGenerated]

/-- **Scalar-codomain multivariate Gaussian delta method**: if `r i → +∞` along `l`,
`r i • (Y i - θ)` converges in distribution to `Z` with law `multivariateGaussian 0 S`
(`S.PosSemidef`), `g : EuclideanSpace ℝ ι → ℝ` has gradient `grad : EuclideanSpace ℝ ι` at `θ`
(`HasFDerivAt g (innerSL ℝ grad) θ`), and `W` has law
`gaussianReal 0 ⟨grad.ofLp ⬝ᵥ S.mulVec grad.ofLp, hS.dotProduct_mulVec_nonneg grad.ofLp⟩`, then
`r i * (g (Y i ω) - g θ)` converges in distribution along `l` to `W`. -/
theorem tendstoInDistribution_smul_sub_gaussianReal_of_hasFDerivAt
    {Ω'' : Type*} [MeasurableSpace Ω''] {P'' : Measure Ω''} [IsProbabilityMeasure P'']
    {r : J → ℝ} {Y : (i : J) → Ω i → EuclideanSpace ℝ ι} {θ grad : EuclideanSpace ℝ ι}
    {Z : Ω' → EuclideanSpace ℝ ι} {S : Matrix ι ι ℝ} {g : EuclideanSpace ℝ ι → ℝ} {W : Ω'' → ℝ}
    (hS : S.PosSemidef) (hr : Tendsto r l atTop)
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    (hZ : HasLaw Z (multivariateGaussian 0 S) P')
    (hgY : ∀ i, AEMeasurable (fun ω ↦ g (Y i ω)) (P i))
    (hg : HasFDerivAt g (innerSL ℝ grad) θ)
    (hW : HasLaw W
      (gaussianReal 0 ⟨grad.ofLp ⬝ᵥ S.mulVec grad.ofLp, hS.dotProduct_mulVec_nonneg grad.ofLp⟩)
      P'') :
    TendstoInDistribution (fun i ω ↦ r i * (g (Y i ω) - g θ)) l W P P'' := by
  have hdelta := hXZ.smul_sub_of_hasFDerivAt hr hgY hg
  have hZ_proj : HasLaw (fun ω' ↦ innerSL ℝ grad (Z ω'))
      (gaussianReal 0 ⟨grad.ofLp ⬝ᵥ S.mulVec grad.ofLp, hS.dotProduct_mulVec_nonneg grad.ofLp⟩)
      P' := by
    have h := hasLaw_inner_right_multivariateGaussian hS hZ grad
    rw [inner_zero_left] at h
    have hcomm : (fun ω' ↦ innerSL ℝ grad (Z ω')) = fun ω' ↦ ⟪Z ω', grad⟫ := by
      ext ω'; exact real_inner_comm (Z ω') grad
    rwa [hcomm]
  exact (tendstoInDistribution_congr_target_law hZ_proj.aemeasurable hW.aemeasurable
    (hZ_proj.map_eq.trans hW.map_eq.symm)).mp hdelta

/-- **Vector-codomain multivariate Gaussian delta method (rectangular Jacobian `D`)**: if
`r i → +∞`, `r i • (Y i - θ) → Z` in distribution with `HasLaw Z (multivariateGaussian 0 S) P'`
(`S.PosSemidef`), `g : EuclideanSpace ℝ ι → EuclideanSpace ℝ κ` has Fréchet derivative
`LinearMap.toContinuousLinearMap D.toEuclideanLin` at `θ` for `D : Matrix κ ι ℝ`, and `W` has law
`multivariateGaussian 0 (D * S * D.transpose)`, then `r i • (g (Y i ω) - g θ) → W` in
distribution along `l`. -/
theorem tendstoInDistribution_smul_sub_multivariateGaussian_toEuclideanLin
    {κ Ω'' : Type*} [Fintype κ] [DecidableEq κ] [MeasurableSpace Ω''] {P'' : Measure Ω''}
    [IsProbabilityMeasure P''] {r : J → ℝ} {Y : (i : J) → Ω i → EuclideanSpace ℝ ι}
    {θ : EuclideanSpace ℝ ι} {Z : Ω' → EuclideanSpace ℝ ι} {S : Matrix ι ι ℝ}
    {g : EuclideanSpace ℝ ι → EuclideanSpace ℝ κ} {D : Matrix κ ι ℝ}
    {W : Ω'' → EuclideanSpace ℝ κ} (hS : S.PosSemidef) (hr : Tendsto r l atTop)
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    (hZ : HasLaw Z (multivariateGaussian 0 S) P')
    (hgY : ∀ i, AEMeasurable (fun ω ↦ g (Y i ω)) (P i))
    (hg : HasFDerivAt g (LinearMap.toContinuousLinearMap D.toEuclideanLin) θ)
    (hW : HasLaw W (multivariateGaussian 0 (D * S * D.transpose)) P'') :
    TendstoInDistribution (fun i ω ↦ r i • (g (Y i ω) - g θ)) l W P P'' := by
  let L : EuclideanSpace ℝ ι →L[ℝ] EuclideanSpace ℝ κ :=
    LinearMap.toContinuousLinearMap D.toEuclideanLin
  have hdelta : TendstoInDistribution (fun i ω ↦ r i • (g (Y i ω) - g θ)) l
      (fun ω' ↦ L (Z ω')) P P' := hXZ.smul_sub_of_hasFDerivAt hr hgY hg
  have hLZ_map : P'.map (fun ω' ↦ L (Z ω')) = multivariateGaussian 0 (D * S * D.transpose) := by
    have hcomp : (fun ω' ↦ L (Z ω')) = (fun x ↦ D.toEuclideanLin x + 0) ∘ Z := by
      ext ω'; simp [L]
    rw [hcomp, ← AEMeasurable.map_map_of_aemeasurable
      (by fun_prop : Measurable (fun x ↦ D.toEuclideanLin x + 0)).aemeasurable hZ.aemeasurable,
      hZ.map_eq, TauCeti.Probability.map_affine_multivariateGaussian 0 hS D 0, map_zero, add_zero]
  exact (tendstoInDistribution_congr_target_law (L.measurable.comp_aemeasurable hZ.aemeasurable)
    hW.aemeasurable (hLZ_map.trans hW.map_eq.symm)).mp hdelta

/-- Square-Jacobian `Matrix.toEuclideanCLM` specialization of
`ProbabilityTheory.tendstoInDistribution_smul_sub_multivariateGaussian_toEuclideanLin` when
`g : EuclideanSpace ℝ ι → EuclideanSpace ℝ ι` has Fréchet derivative
`Matrix.toEuclideanCLM (𝕜 := ℝ) D` at `θ`. -/
theorem tendstoInDistribution_smul_sub_multivariateGaussian_toEuclideanCLM
    {Ω'' : Type*} [MeasurableSpace Ω''] {P'' : Measure Ω''} [IsProbabilityMeasure P'']
    {r : J → ℝ} {Y : (i : J) → Ω i → EuclideanSpace ℝ ι} {θ : EuclideanSpace ℝ ι}
    {Z : Ω' → EuclideanSpace ℝ ι} {S D : Matrix ι ι ℝ}
    {g : EuclideanSpace ℝ ι → EuclideanSpace ℝ ι} {W : Ω'' → EuclideanSpace ℝ ι}
    (hS : S.PosSemidef) (hr : Tendsto r l atTop)
    (hXZ : TendstoInDistribution (fun i ω ↦ r i • (Y i ω - θ)) l Z P P')
    (hZ : HasLaw Z (multivariateGaussian 0 S) P')
    (hgY : ∀ i, AEMeasurable (fun ω ↦ g (Y i ω)) (P i))
    (hg : HasFDerivAt g (Matrix.toEuclideanCLM (𝕜 := ℝ) D) θ)
    (hW : HasLaw W (multivariateGaussian 0 (D * S * D.transpose)) P'') :
    TendstoInDistribution (fun i ω ↦ r i • (g (Y i ω) - g θ)) l W P P'' := by
  have hclm : Matrix.toEuclideanCLM (𝕜 := ℝ) D =
      LinearMap.toContinuousLinearMap D.toEuclideanLin := by
    ext x i; rfl
  exact tendstoInDistribution_smul_sub_multivariateGaussian_toEuclideanLin hS hr hXZ hZ hgY
    (hclm ▸ hg) hW

end MultivariateGaussianDelta

/-! ### 4. Active Non-Vacuity Witness on `EuclideanSpace ℝ (Fin 2)` -/

section NonVacuityWitness

private def deltaWitnessMap : EuclideanSpace ℝ (Fin 2) → ℝ :=
  fun x ↦ x 0 ^ 2 + x 1

private lemma hasFDerivAt_deltaWitnessMap (θ : EuclideanSpace ℝ (Fin 2)) :
    HasFDerivAt deltaWitnessMap (innerSL ℝ (toLp 2 ![2 * θ 0, 1])) θ := by
  let p0 : EuclideanSpace ℝ (Fin 2) →L[ℝ] ℝ := EuclideanSpace.proj 0
  let p1 : EuclideanSpace ℝ (Fin 2) →L[ℝ] ℝ := EuclideanSpace.proj 1
  have h0 : HasFDerivAt (fun x : EuclideanSpace ℝ (Fin 2) ↦ p0 x ^ 2)
      ((2 • p0 θ ^ (2 - 1)) • p0) θ := (p0.hasFDerivAt (x := θ)).pow 2
  have h1 : HasFDerivAt (fun x : EuclideanSpace ℝ (Fin 2) ↦ p1 x) p1 θ := p1.hasFDerivAt
  refine (h0.add h1).congr_fderiv ?_
  ext h
  have hp0 (v : EuclideanSpace ℝ (Fin 2)) : p0 v = v 0 := rfl
  have hp1 (v : EuclideanSpace ℝ (Fin 2)) : p1 v = v 1 := rfl
  simp only [Nat.add_one_sub_one, pow_one, add_apply, smul_apply, hp0, hp1, nsmul_eq_mul,
    Nat.cast_ofNat, smul_eq_mul, innerSL_apply_apply, PiLp.inner_apply, RCLike.inner_apply,
    conj_trivial, Fin.sum_univ_two, Matrix.cons_val_zero, Matrix.cons_val_one]
  ring

/-- Active non-vacuity witness on the nontrivial 2-dimensional space `EuclideanSpace ℝ (Fin 2)`
equipped with `multivariateGaussian 0 1`: exhibits estimators `Y` around a nonzero target `θ`,
scaling rates `r n = n + 1 → +∞`, and a nonlinear map `g` with nonzero gradient at `θ` satisfying
all hypotheses of the normed-space and multivariate Gaussian delta methods, such that
`r n * (g (Y n ω) - g θ)` converges in distribution to `gaussianReal 0 5`. -/
theorem exists_multivariate_clt_and_delta_witness :
    Nontrivial (EuclideanSpace ℝ (Fin 2)) ∧
      ∃ (Y : ℕ → EuclideanSpace ℝ (Fin 2) → EuclideanSpace ℝ (Fin 2))
        (θ grad : EuclideanSpace ℝ (Fin 2)) (r : ℕ → ℝ) (g : EuclideanSpace ℝ (Fin 2) → ℝ),
        θ ≠ 0 ∧ grad ≠ 0 ∧
        Tendsto r atTop atTop ∧
        (∀ n, AEMeasurable (Y n) (multivariateGaussian 0 (1 : Matrix (Fin 2) (Fin 2) ℝ))) ∧
        TendstoInDistribution (fun n ω ↦ r n • (Y n ω - θ)) atTop id
          (fun _ ↦ multivariateGaussian 0 (1 : Matrix (Fin 2) (Fin 2) ℝ))
          (multivariateGaussian 0 (1 : Matrix (Fin 2) (Fin 2) ℝ)) ∧
        HasFDerivAt g (innerSL ℝ grad) θ ∧
        TendstoInDistribution (fun n ω ↦ r n * (g (Y n ω) - g θ)) atTop (id : ℝ → ℝ)
          (fun _ ↦ multivariateGaussian 0 (1 : Matrix (Fin 2) (Fin 2) ℝ))
          (gaussianReal 0 5) := by
  have hnt : Nontrivial (EuclideanSpace ℝ (Fin 2)) :=
    ⟨0, toLp 2 ![1, 0], fun h ↦ zero_ne_one (congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 0) h)⟩
  let P : Measure (EuclideanSpace ℝ (Fin 2)) :=
    multivariateGaussian 0 (1 : Matrix (Fin 2) (Fin 2) ℝ)
  let θ : EuclideanSpace ℝ (Fin 2) := toLp 2 ![1, 0]
  let grad : EuclideanSpace ℝ (Fin 2) := toLp 2 ![2, 1]
  let r : ℕ → ℝ := fun n ↦ (n : ℝ) + 1
  let Y : ℕ → EuclideanSpace ℝ (Fin 2) → EuclideanSpace ℝ (Fin 2) :=
    fun n ω ↦ θ + (r n)⁻¹ • ω
  have hr_pos (n : ℕ) : 0 < r n := by dsimp [r]; positivity
  have hr_top : Tendsto r atTop atTop :=
    tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds
  have hθ_ne : θ ≠ 0 := fun h ↦
    one_ne_zero (congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 0) h)
  have hgrad_ne : grad ≠ 0 := fun h ↦
    one_ne_zero (congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 1) h)
  have hY_meas (n : ℕ) : AEMeasurable (Y n) P :=
    (measurable_const.add (measurable_id.const_smul (r n)⁻¹)).aemeasurable
  have hscale_eq : (fun n (ω : EuclideanSpace ℝ (Fin 2)) ↦ r n • (Y n ω - θ)) =
      fun _ ↦ (id : EuclideanSpace ℝ (Fin 2) → EuclideanSpace ℝ (Fin 2)) := by
    ext n ω i
    simp [Y, smul_smul, (hr_pos n).ne']
  have hXZ : TendstoInDistribution (fun n ω ↦ r n • (Y n ω - θ)) atTop id (fun _ ↦ P) P := by
    rw [hscale_eq]
    exact tendstoInDistribution_const aemeasurable_id
  have hg_fderiv : HasFDerivAt deltaWitnessMap (innerSL ℝ grad) θ := by
    have h := hasFDerivAt_deltaWitnessMap θ
    have hgrad_eq : (toLp 2 ![2 * θ 0, 1] : EuclideanSpace ℝ (Fin 2)) = grad := by
      ext i; fin_cases i <;> norm_num [θ, grad]
    rwa [hgrad_eq] at h
  have hg_meas : Measurable deltaWitnessMap :=
    (continuous_iff_continuousAt.mpr fun x ↦
      (hasFDerivAt_deltaWitnessMap x).continuousAt).measurable
  have hgY_meas (n : ℕ) : AEMeasurable (fun ω ↦ deltaWitnessMap (Y n ω)) P := by
    change AEMeasurable (deltaWitnessMap ∘ Y n) P
    exact hg_meas.comp_aemeasurable (hY_meas n)
  let v_grad : ℝ≥0 := ⟨grad.ofLp ⬝ᵥ (1 : Matrix (Fin 2) (Fin 2) ℝ).mulVec grad.ofLp,
      Matrix.PosSemidef.one.dotProduct_mulVec_nonneg grad.ofLp⟩
  have hv5 : v_grad = 5 := by
    apply NNReal.coe_injective
    change grad.ofLp ⬝ᵥ (1 : Matrix (Fin 2) (Fin 2) ℝ).mulVec grad.ofLp = 5
    simp [grad, dotProduct, Fin.sum_univ_two]
    norm_num
  have hW_law : HasLaw (id : ℝ → ℝ) (gaussianReal 0 v_grad) (gaussianReal 0 5) :=
    hv5 ▸ HasLaw.id
  have hdelta := tendstoInDistribution_smul_sub_gaussianReal_of_hasFDerivAt
    (P := fun _ ↦ P) (P' := P) (P'' := gaussianReal 0 5) (Y := Y) (W := id)
    Matrix.PosSemidef.one hr_top hXZ HasLaw.id hgY_meas hg_fderiv hW_law
  exact ⟨hnt, Y, θ, grad, r, deltaWitnessMap, hθ_ne, hgrad_ne, hr_top, hY_meas, hXZ, hg_fderiv,
    hdelta⟩

end NonVacuityWitness

end ProbabilityTheory
