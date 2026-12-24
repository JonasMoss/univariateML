module

public import Asymptotics.Held.Affine
public import Asymptotics.Held.Limit
public import Asymptotics.Local.Near

set_option linter.style.header false

/-! # Coordinate restrictions of likelihoods

## Deviations

The ambient comparison need only control a mean gap of at most 1/n.
The local limit uses exact fits and permits a larger global fit domain.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Held

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

section General
variable {d k : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)

@[expose] noncomputable def inclusionLinear (e : Fin k ↪ Fin d) : F →ₗ[ℝ] E :=
  (EuclideanSpace.basisFun (Fin k) ℝ).toBasis.constr ℝ
    (fun j ↦ EuclideanSpace.single (e j) (1 : ℝ))

private theorem inclusionLinear_single (e : Fin k ↪ Fin d) (j : Fin k) :
    inclusionLinear e (EuclideanSpace.single j 1) = EuclideanSpace.single (e j) 1 := by
  rw [← EuclideanSpace.basisFun_apply (ι := Fin k) (𝕜 := ℝ)]
  change (EuclideanSpace.basisFun (Fin k) ℝ).toBasis.constr ℝ
    (fun j ↦ EuclideanSpace.single (e j) (1 : ℝ))
    ((EuclideanSpace.basisFun (Fin k) ℝ).toBasis j) = _
  exact Module.Basis.constr_basis (EuclideanSpace.basisFun (Fin k) ℝ).toBasis ℝ _ j

@[expose] noncomputable def inclusionIsometry (e : Fin k ↪ Fin d) : F →ₗᵢ[ℝ] E :=
  (inclusionLinear e).isometryOfOrthonormal (v := (EuclideanSpace.basisFun (Fin k) ℝ).toBasis)
    (EuclideanSpace.basisFun (Fin k) ℝ).orthonormal
    (by
      have h := (EuclideanSpace.orthonormal_single (𝕜 := ℝ) (ι := Fin d)).comp e e.injective
      have he : (inclusionLinear e) ∘ (EuclideanSpace.basisFun (Fin k) ℝ).toBasis =
          (fun j ↦ EuclideanSpace.single (e j) (1 : ℝ)) := by
        funext j
        change inclusionLinear e ((EuclideanSpace.basisFun (Fin k) ℝ) j) = _
        rw [EuclideanSpace.basisFun_apply, inclusionLinear_single]
      rw [he]
      exact h)

/-- Embed a free-coordinate vector by filling all held coordinates with zero. -/
@[expose] noncomputable def includeCoordinates (e : Fin k ↪ Fin d) : F →L[ℝ] E :=
  (inclusionIsometry e).toContinuousLinearMap

theorem includeCoordinates_single (e : Fin k ↪ Fin d) (j : Fin k) :
    includeCoordinates e (EuclideanSpace.single j 1) = EuclideanSpace.single (e j) 1 :=
  inclusionLinear_single e j

theorem includeCoordinates_isometry (e : Fin k ↪ Fin d) :
    Isometry (includeCoordinates e) := (inclusionIsometry e).isometry

theorem includeCoordinates_information (e : Fin k ↪ Fin d) (J : Matrix (Fin d) (Fin d) ℝ) :
    information (includeCoordinates e) J = J.submatrix e e := by
  ext i j
  let A := includeCoordinates e
  have h : ⟪op (information A J) (EuclideanSpace.single j 1), EuclideanSpace.single i 1⟫ =
      ⟪op J (A (EuclideanSpace.single j 1)), A (EuclideanSpace.single i 1)⟫ := by
    rw [information_operator]
    exact ContinuousLinearMap.adjoint_inner_left A _ _
  simp only [A, includeCoordinates_single, EuclideanSpace.inner_single_right,
    conj_trivial, one_mul] at h
  change (op (information A J) (EuclideanSpace.single j 1)).ofLp i =
    (op J (EuclideanSpace.single (e j) 1)).ofLp (e i) at h
  simpa [Matrix.ofLp_toEuclideanCLM, PiLp.ofLp_single, Matrix.mulVec_single_one,
    Matrix.col_apply, Matrix.submatrix, A] using h

theorem includeCoordinates_apply (e : Fin k ↪ Fin d) (u : F) (i : Fin d) :
    (includeCoordinates e u) i = ∑ j : Fin k, if e j = i then u j else 0 := by
  change (inclusionLinear e u) i = _
  unfold inclusionLinear
  rw [Module.Basis.constr_apply_fintype]
  simp [EuclideanSpace.basisFun_repr]
  apply Finset.sum_congr rfl
  intro j _
  simp [PiLp.single_apply, Pi.single_apply, mul_ite, eq_comm]

theorem includeCoordinates_free (e : Fin k ↪ Fin d) (u : F) (j : Fin k) :
    (includeCoordinates e u) (e j) = u j := by
  rw [includeCoordinates_apply]
  simp [e.injective.eq_iff]

theorem includeCoordinates_held (e : Fin k ↪ Fin d) (u : F) {i : Fin d}
    (hi : i ∉ range e) : (includeCoordinates e u) i = 0 := by
  rw [includeCoordinates_apply]
  apply Finset.sum_eq_zero
  intro j _
  exact if_neg fun h ↦ hi ⟨j,h⟩

/-- The adjoint of zero-filling is projection onto the free coordinates. -/
theorem includeCoordinates_adjoint_apply (e : Fin k ↪ Fin d) (v : E) (j : Fin k) :
    ((includeCoordinates e).adjoint v) j = v (e j) := by
  have h := ContinuousLinearMap.adjoint_inner_left (includeCoordinates e)
    (EuclideanSpace.single j 1) v
  rw [includeCoordinates_single] at h
  simpa [EuclideanSpace.inner_single_right] using h

/-- The truth coordinates of the free block. -/
@[expose] def freeTruth (e : Fin k ↪ Fin d) (p : E) : F :=
  WithLp.toLp 2 (fun j ↦ p (e j))

theorem chart_free (e : Fin k ↪ Fin d) (p : E) (z : F) (j : Fin k) :
    chart (includeCoordinates e) p (freeTruth e p) z (e j) = z j := by
  change p (e j) + (includeCoordinates e (z - freeTruth e p)) (e j) = z j
  rw [includeCoordinates_free]
  change p (e j) + (z j - p (e j)) = z j
  ring

theorem chart_held (e : Fin k ↪ Fin d) (p : E) (z : F) {i : Fin d}
    (hi : i ∉ range e) : chart (includeCoordinates e) p (freeTruth e p) z i = p i := by
  change p i + (includeCoordinates e (z - freeTruth e p)) i = p i
  rw [includeCoordinates_held e _ hi, add_zero]

theorem chart_range (e : Fin k ↪ Fin d) (p : E) :
    range (chart (includeCoordinates e) p (freeTruth e p)) =
      {w | ∀ i ∉ range e, w i = p i} := by
  ext w
  constructor
  · rintro ⟨z,rfl⟩ i hi
    exact chart_held e p z hi
  · intro hw
    refine ⟨freeTruth e w, ?_⟩
    ext i
    by_cases hi : i ∈ range e
    · obtain ⟨j,rfl⟩ := hi
      exact chart_free e p _ j
    · rw [chart_held e p _ hi, hw i hi]

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- A near fit on an isometric slice inherits consistency from comparison
with the truth in the ambient model. It need never beat off-slice fits. -/
theorem consistent_near_isometry {sample : IIDSample P ν} {L : X → E → ℝ}
    {D : Set E} {p : E} {t : F} {f : F → E} (hf : Isometry f) (ht : f t = p) (hp : p ∈ D)
    (hgap : ∀ u : EstimatorSequence Ω E,
      Tendsto (fun n ↦ P {ω | ¬ (u.estimate n ω ∈ D ∧
        meanGap sample L p n ω (u.estimate n ω) ≤ (n : ℝ)⁻¹)}) atTop (𝓝 0) →
      Consistent P u.estimate p)
    {m : EstimatorSequence Ω F}
    (hm : NearLocal.NearMaximizes sample (fun x z ↦ L x (f z)) (f ⁻¹' D) m) :
    Consistent P m.estimate t := by
  subst p
  let u : EstimatorSequence Ω E :=
    ⟨fun n ω ↦ f (m.estimate n ω),fun n ↦ hf.continuous.measurable.comp (m.measurable_estimate n)⟩
  have hc := hgap u (hm.meanGap_le_inv (show t ∈ f ⁻¹' D from hp) (Subset.refl _))
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  simpa only [u,hf.dist_eq] using hc ε hε

/-- The fit may include boundary competitors outside the open likelihood
chart. Consistency allows restriction to that chart before projection. -/
theorem coordinate_mle_limit_of_consistent {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    {D : Set E} (hsub : p.domain ⊆ D) (e : Fin k ↪ Fin d) {m : EstimatorSequence Ω F}
    (hc : Consistent P m.estimate (freeTruth e p.truth))
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (chart (includeCoordinates e) p.truth (freeTruth e p.truth) ⁻¹' D) m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e) := by
  let q := point (includeCoordinates e) p (freeTruth e p.truth)
  have hmax := hm.restrict q.isOpen_domain q.truth_mem (preimage_mono hsub) hc
  have h' := mle_limit_of_consistent h hmean hs _ (includeCoordinates_isometry e) _ m hc hmax
  rwa [includeCoordinates_information] at h'

/-- Coordinate slice theorem: the asymptotic covariance is the inverse of
the principal free-coordinate information submatrix. -/
theorem coordinate_mle_limit_confined {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    {K : Set E}
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L p.truth) (p.domain \ K) δ)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L p.truth)
      (K ∩ {z | ε ≤ dist z p.truth}) δ)
    (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (point (includeCoordinates e) p (freeTruth e p.truth)).domain m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e) := by
  have h' := mle_limit_confined h hmean hs hconf hsep (includeCoordinates e)
    (includeCoordinates_isometry e) (freeTruth e p.truth) m hm
  rwa [includeCoordinates_information] at h'

/-- Coordinate slice theorem on a compact Wald chart. -/
theorem coordinate_mle_limit_wald {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    {K : Type*} [TopologicalSpace K] [CompactSpace K] {embed : E → K}
    (he : IsEmbedding embed) (hw : WaldCondition ν embed p.truth L)
    (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (point (includeCoordinates e) p (freeTruth e p.truth)).domain m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e) := by
  have ha := includeCoordinates_isometry e
  have hw' : WaldCondition ν (embed ∘ chart (includeCoordinates e) p.truth (freeTruth e p.truth))
      (freeTruth e p.truth) (fun x z ↦ L x (chart _ p.truth (freeTruth e p.truth) z)) :=
    wald_restrict _ (by simpa [chart] using hw)
  have h' := mle_limit_of_consistent h hmean hs _ ha _ m (hw'.consistent_of_isMaxOn
    (he.comp (chart_isometry _ ha p.truth _).isEmbedding) sample m (point _ p _).truth_mem
    hm.tendsto_failure_isMaxOn) hm
  rwa [includeCoordinates_information] at h'

end General

end Asymptotics.Held
end
