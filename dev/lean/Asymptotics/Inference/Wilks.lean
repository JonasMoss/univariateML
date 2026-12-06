module

public import Asymptotics.Face.Exponential
public import Asymptotics.Face.Halfspace
import Mathlib.Analysis.SpecialFunctions.ContinuousFunctionalCalculus.Rpow.Basic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Interior likelihood-ratio limits -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal MatrixOrder Matrix.Norms.L2Operator

namespace Asymptotics

open Face

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- An ambient pointwise expansion can be upgraded by the open-domain
Hjort–Pollard lemma before restricting to the feasible side. -/
theorem regular_uniform_expansion {ν : Measure X} {sample : IIDSample P ν}
    {parameter : InteriorPoint V} {ℓ : X → V → ℝ} {score : X → V}
    {M : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score M) {D : Set V} :
    UniformExpansion P (localDomain D parameter.truth) (contrast sample ℓ parameter.truth)
      (op M) (normalizedScore sample score) := by
  let p := parameter.truth
  have hJ := H.posDef
  let J := op M
  let U := normalizedScore sample score
  let A := contrast sample ℓ parameter.truth
  let B (n : ℕ) (ω : Ω) (h : V) := A n ω h + ⟪U n ω, h⟫
  have hq : ConvexOn ℝ univ (fun h : V ↦ ⟪J h, h⟫ / 2) :=
    convex_quadratic J (matrixInformation hJ).symmetric
      (fun h ↦ (mul_nonneg (matrixInformation hJ).positive.le (sq_nonneg _)).trans
        ((matrixInformation hJ).lower h))
  have hdom (h : V) : ∀ᶠ n in atTop, h ∈ localDomain parameter.domain p n := by
    have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    have hinv := tendsto_inv_atTop_zero.comp hroot
    have hlim : Tendsto (fun n : ℕ ↦ p + (Real.sqrt (n : ℝ))⁻¹ • h) atTop (𝓝 p) := by
      simpa using tendsto_const_nhds.add (hinv.smul_const h)
    filter_upwards [hlim.eventually (parameter.isOpen_domain.mem_nhds parameter.truth_mem),
      eventually_gt_atTop (0 : ℕ)] with n hn hn'
    simpa [localDomain, scale_eq hn'] using hn
  have hconv (n : ℕ) (ω : Ω) : ConvexOn ℝ (localDomain parameter.domain p n) (B n ω) := by
    have hlin : ConvexOn ℝ (localDomain parameter.domain p n) (fun h ↦ ⟪U n ω, h⟫) := by
      refine ⟨(H.concave (sample.obs 0 ω)).1.affine_preimage _, ?_⟩
      intro x _ y _ a b _ _ _
      change ⟪U n ω, a • x + b • y⟫ ≤ a * ⟪U n ω, x⟫ + b * ⟪U n ω, y⟫
      rw [inner_add_right, real_inner_smul_right, real_inner_smul_right]
    exact (contrast_convex (p := p) H.concave n ω).add hlin
  have hpoint (h : V) : TendstoInMeasure P (fun n ω ↦ B n ω h) atTop
      (fun _ ↦ ⟪J h, h⟫ / 2) := by
    apply (H.pointwise h).congr' ?_ EventuallyEq.rfl
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact ae_of_all _ fun ω ↦ by
      simp only [B, A, U, contrast, localMap_apply, scale_eq hn, sampleLogLikelihood,
        Finset.sum_sub_distrib]
  intro R ε hε
  have he := convex_uniform_in_probability isOpen_univ (fun h _ ↦ hdom h) hq hconv
    (fun h _ ↦ hpoint h) (isCompact_closedBall (0 : V) R) (subset_univ _) hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hw
  obtain ⟨h, _, hR, hh⟩ := hw
  refine ⟨h, by simpa using hR, ?_⟩
  convert hh using 2
  unfold B A U criterion J
  ring


theorem tangent_eq_univ_of_interior {p : InteriorPoint V} :
    tangent p.domain p.truth = univ := by
  apply eq_univ_of_forall
  intro h
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hh : Tendsto (fun n : ℕ ↦ p.truth + (Real.sqrt (n : ℝ))⁻¹ • h) atTop
      (𝓝 p.truth) := by
    simpa using tendsto_const_nhds.add ((tendsto_inv_atTop_zero.comp hs).smul_const h)
  obtain ⟨n, hn, hn'⟩ := ((hh.eventually (p.isOpen_domain.mem_nhds p.truth_mem)).and
    (eventually_gt_atTop (0 : ℕ))).exists
  apply local_subset_tangent p.domain p.truth n
  simpa [localDomain, scale_eq hn'] using hn

/-- The interior LR limit as the information quadratic form of the inverse-information Gaussian. -/
theorem RegularConcaveLikelihood.wilks_quadratic
    {ν : Measure X} {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {ℓ : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score J)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample ℓ parameter.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω parameter.truth) P) :
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω parameter.truth))
      atTop (fun z ↦ ⟪op J z, z⟫) (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) := by
  have hmid (x : V) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  have hc := (H.toScoreMoments.inverse_information_clt sample).continuous_comp (op J).continuous
  have hCLT : TendstoInDistribution (normalizedScore sample score) atTop
      (op J : V → V) (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) :=
    hc.congr (fun n ↦ ae_of_all P fun ω ↦ hmid _) (ae_of_all _ fun _ ↦ rfl)
  have hd := (H.concave (sample.obs 0 (Classical.choice (nonempty_of_isProbabilityMeasure P)))).1
  have hl := Face.concave_mle_limit hd parameter.truth_mem (matrixInformation H.posDef)
    hCLT (regular_uniform_expansion H) H.concave m hmax hmeas
  apply hl.2.2.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
  exact ae_of_all _ fun z ↦ by
    have hz : z ∈ tangent parameter.domain parameter.truth := by
      rw [tangent_eq_univ_of_interior]; trivial
    have hm : IsMinOn (criterion (op J) (op J z)) (tangent parameter.domain parameter.truth) z := by
      intro x _
      change criterion (op J) (op J z) z ≤ criterion (op J) (op J z) x
      have hh := criterion_projection (matrixInformation H.posDef) (rfl : op J z = op J z) x
      have hb := (matrixInformation H.posDef).lower (x - z)
      have hnon := mul_nonneg (matrixInformation H.posDef).positive.le (sq_nonneg ‖x-z‖)
      linarith
    obtain ⟨ha, ham⟩ := argmax_spec (C := tangent parameter.domain parameter.truth) isClosed_closure
      (zero_mem_tangent parameter.domain parameter.truth parameter.truth_mem)
      (matrixInformation H.posDef) (op J z)
    dsimp only
    rw [argmax_unique (tangent_convex parameter.domain parameter.truth hd parameter.truth_mem)
      (matrixInformation H.posDef) ha hz ham hm]
    unfold criterion
    ring


/-- Chi-square with d degrees of freedom: squared norm of a d-dimensional
standard Gaussian (equivalently, a sum of d independent squared standard normals). -/
@[expose] noncomputable def chiSquareLaw (d : ℕ) : Measure ℝ :=
  (stdGaussian (EuclideanSpace ℝ (Fin d))).map (fun x ↦ ‖x‖ ^ 2)

instance (d : ℕ) : IsProbabilityMeasure (chiSquareLaw d) := by
  unfold chiSquareLaw
  exact Measure.isProbabilityMeasure_map_iff (by fun_prop) |>.mpr inferInstance

theorem information_quadratic_law {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian (0 : V) J⁻¹).map (fun z ↦ ⟪op J z, z⟫) = chiSquareLaw d := by
  let S := CFC.sqrt J⁻¹
  have hi := Matrix.posDef_inv_iff.mpr hJ
  have hs : S * S = J⁻¹ := CFC.sqrt_mul_sqrt_self _ hi.posSemidef.nonneg
  have hstar : S.IsHermitian := (CFC.sqrt_nonneg J⁻¹).isSelfAdjoint
  have hunit : IsUnit S := isUnit_mul_self_iff.mp (hs.symm ▸ hi.isUnit)
  have hmid : S * J * S = 1 := by
    have hh : J * (S * S) = 1 := by
      rw [hs, Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit)]
    have hh' : S * (J * (S * S)) = S := by rw [hh, mul_one]
    have he : (S * J * S) * S = 1 * S := by simpa only [mul_assoc, one_mul] using hh'
    exact hunit.mul_right_cancel he
  unfold multivariateGaussian chiSquareLaw
  simp only [zero_add]
  rw [Measure.map_map (by fun_prop) (op S).continuous.measurable]
  apply congrArg (fun f : V → ℝ ↦ (stdGaussian V).map f)
  funext x
  change ⟪op J (op S x), op S x⟫ = ‖x‖ ^ 2
  rw [real_inner_comm, information_inner_comm hstar, real_inner_comm,
    ← mul_apply_eq_comp, ← map_mul, ← mul_apply_eq_comp, ← map_mul, hmid, map_one]
  simp

/-- Pointwise Wilks theorem at an interior regular concave truth. -/
theorem RegularConcaveLikelihood.wilks
    {ν : Measure X} {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {ℓ : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score J)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample ℓ parameter.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω parameter.truth) P) :
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω parameter.truth))
      atTop id (fun _ ↦ P) (chiSquareLaw d) := by
  have h := H.wilks_quadratic m hmax hmeas
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Measure.map_id, information_quadratic_law H.posDef] using h.tendsto


/-- Generic exponential-family Wilks at a minimal interior truth. -/
theorem ExpFamily.Model.wilks (F : ExpFamily.Model X d) {p : V} (hp : p ∈ F.domain)
    (hmin : F.MinimalAt p) (hmeas : Measurable F.partition)
    (sample : IIDSample P (F.law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample F.logDensity F.domain m) :
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample F.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample F.logDensity n ω p))
      atTop id (fun _ ↦ P) (chiSquareLaw d) := by
  apply (F.regular hp hmin sample).wilks m hmax
  intro n
  have hm (f : Ω → V) (hf : AEMeasurable f P) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood sample F.logDensity n ω (f ω)) P := by
    apply Finset.aemeasurable_fun_sum
    intro i _
    have hi : Continuous (fun z : V × V ↦ ⟪z.1, z.2⟫) := by fun_prop
    exact (hi.measurable.comp_aemeasurable
      ((F.measurable_statistic.comp_aemeasurable (sample.law i).aemeasurable).prodMk hf)).sub
        (hmeas.comp_aemeasurable hf)
  exact (hm _ (m.measurable_estimate n).aemeasurable).sub (hm _ aemeasurable_const)


/-- Natural (or other concave-coordinate) null domain obtained by holding a
linear contrast through the truth. -/
@[expose] def heldContrast (p : InteriorPoint V) (v : V) : Set V :=
  p.domain ∩ {q | ⟪v, q - p.truth⟫ = 0}

theorem heldContrast_convex {p : InteriorPoint V} (hd : Convex ℝ p.domain) (v : V) :
    Convex ℝ (heldContrast p v) := by
  apply hd.inter
  intro x hx y hy a b ha hb hab
  change ⟪v, a • x + b • y - p.truth⟫ = 0
  have he : a • x + b • y - p.truth = a • (x - p.truth) + b • (y - p.truth) := by
    rw [smul_sub, smul_sub]
    have h : a • p.truth + b • p.truth = p.truth := by rw [← add_smul, hab, one_smul]
    calc
      a • x + b • y - p.truth = a • x + b • y - (a • p.truth + b • p.truth) :=
        congrArg (fun z ↦ a • x + b • y - z) h.symm
      _ = _ := by abel
  rw [he, inner_add_right, real_inner_smul_right, real_inner_smul_right]
  change ⟪v, x - p.truth⟫ = 0 at hx
  change ⟪v, y - p.truth⟫ = 0 at hy
  simp [hx, hy]

theorem heldContrast_truth_mem (p : InteriorPoint V) (v : V) :
    p.truth ∈ heldContrast p v := ⟨p.truth_mem, by simp⟩

theorem heldContrast_tangent (p : InteriorPoint V) (v : V) :
    tangent (heldContrast p v) p.truth = {h | ⟪v, h⟫ = 0} := by
  apply le_antisymm
  · apply closure_minimal _ (isClosed_eq (continuous_const.inner continuous_id) continuous_const)
    intro h hh
    obtain ⟨n, hn⟩ := mem_iUnion.mp hh
    have he : ⟪v, (localMap p.truth n h : V) - p.truth⟫ = 0 := hn.2
    rw [localMap_apply, add_sub_cancel_left, real_inner_smul_right,
      mul_eq_zero] at he
    exact he.resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    have hs : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    have ht : Tendsto (fun n : ℕ ↦ p.truth + (Real.sqrt (n : ℝ))⁻¹ • h) atTop
        (𝓝 p.truth) := by
      simpa using tendsto_const_nhds.add ((tendsto_inv_atTop_zero.comp hs).smul_const h)
    obtain ⟨n, hn, hn'⟩ := ((ht.eventually (p.isOpen_domain.mem_nhds p.truth_mem)).and
      (eventually_gt_atTop (0 : ℕ))).exists
    apply local_subset_tangent (heldContrast p v) p.truth n
    change p.truth + (scale n)⁻¹ • h ∈ heldContrast p v
    exact ⟨by simpa [scale_eq hn'] using hn, by
      change ⟪v, p.truth + (scale n)⁻¹ • h - p.truth⟫ = 0
      rw [add_sub_cancel_left, real_inner_smul_right]
      change ⟪v, h⟫ = 0 at hh
      simp [hh]⟩

/-- The one-degree-of-freedom law equals the square of a standard normal. -/
theorem chiSquareLaw_one : chiSquareLaw 1 = (gaussianReal 0 1).map (fun x ↦ x ^ 2) := by
  let J₁ : Matrix (Fin 1) (Fin 1) ℝ := 1
  have hJ : J₁.PosDef := Matrix.PosDef.one
  have he := (measurePreserving_eval_multivariateGaussian (μ := (0 : (EuclideanSpace ℝ (Fin 1))))
      hJ.posSemidef (i := (0 : Fin 1))).map_eq
  have he' : (stdGaussian (EuclideanSpace ℝ (Fin 1))).map
      (fun x : EuclideanSpace ℝ (Fin 1) ↦ x 0) = gaussianReal 0 1 := by
    simpa [J₁, multivariateGaussian_zero_one] using he
  rw [← he', Measure.map_map (by fun_prop) (by fun_prop)]
  unfold chiSquareLaw
  apply congrArg (fun f : EuclideanSpace ℝ (Fin 1) → ℝ ↦
    (stdGaussian (EuclideanSpace ℝ (Fin 1))).map f)
  funext x
  rw [EuclideanSpace.norm_sq_eq]
  simp

/-- Wilks for a nested, single held linear contrast: the full d-dimensional
fit against a (d-1)-dimensional fit has one degree of freedom. In particular
take `v = EuclideanSpace.basisFun (Fin d) ℝ i` to hold coordinate i. -/
theorem RegularConcaveLikelihood.wilks_held_contrast
    {ν : Measure X} {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {ℓ : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter ℓ score J)
    (v : V) (hv : v ≠ 0)
    (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample ℓ parameter.domain m)
    (hf : MaximizesInProbability sample ℓ (heldContrast parameter v) f)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    TendstoInDistribution (fun n ω ↦ 2 *
      (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) (chiSquareLaw 1) := by
  let w := op J⁻¹ v
  have hmid (x : V) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  have hw : op J w = v := hmid v
  have hpos : 0 < ⟪v, w⟫ := by
    change 0 < ⟪v, op J⁻¹ v⟫
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr H.posDef).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hc := (H.toScoreMoments.inverse_information_clt sample).continuous_comp (op J).continuous
  have hCLT : TendstoInDistribution (normalizedScore sample score) atTop
      (op J : V → V) (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) :=
    hc.congr (fun n ↦ ae_of_all P fun ω ↦ hmid _) (ae_of_all _ fun _ ↦ rfl)
  let I := matrixInformation H.posDef
  have hd := (H.concave (sample.obs 0 (Classical.choice (nonempty_of_isProbabilityMeasure P)))).1
  have hfd := heldContrast_convex hd v
  have hfp := heldContrast_truth_mem parameter v
  have heD := regular_uniform_expansion (D := parameter.domain) H
  have heF := regular_uniform_expansion (D := heldContrast parameter v) H
  have hlocF := bounded_of_convex I (zero_mem_local _ _ hfp)
    (fun n ω ↦ by simp [contrast])
    (contrast_convex (fun x ↦ (H.concave x).subset inter_subset_left hfd))
    (boundedInProbability_of_limit hCLT) heF (minimizes_local hf)
  have hlocD := boundedInProbability_of_limit (H.mle_limit m hm).2.2.2
  have hl := likelihood_ratio_limit hd hfd parameter.truth_mem hfp I hCLT heD heF m f hm hf
    hlocD hlocF hmeas
  have hlim := hl.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
    (show (fun z : V ↦ 2 * (criterion (op J) (op J z)
        (argmax (C := tangent (heldContrast parameter v) parameter.truth) isClosed_closure
          (zero_mem_tangent _ _ hfp) I (op J z)) -
      criterion (op J) (op J z)
        (argmax (C := tangent parameter.domain parameter.truth) isClosed_closure
          (zero_mem_tangent _ _ parameter.truth_mem) I (op J z)))) =ᵐ[multivariateGaussian 0 J⁻¹]
      (fun z ↦ (⟪v, z⟫ / Real.sqrt ⟪v, w⟫)^2) from ae_of_all _ fun z ↦ by
    dsimp only
    let t := z + (-⟪v,z⟫ / ⟪v,w⟫) • w
    have hz : z ∈ tangent parameter.domain parameter.truth := by
      rw [tangent_eq_univ_of_interior]; trivial
    have hzmin : IsMinOn (criterion (op J) (op J z))
        (tangent parameter.domain parameter.truth) z := by
      intro x _
      change criterion (op J) (op J z) z ≤ criterion (op J) (op J z) x
      have hh := criterion_projection I (rfl : op J z = op J z) x
      have hb := I.lower (x - z)
      have hnon := mul_nonneg I.positive.le (sq_nonneg ‖x-z‖)
      linarith
    obtain ⟨ht, htmin⟩ := show t ∈ {h | ⟪v,h⟫ = 0} ∧
        IsMinOn (criterion (op J) (op J z)) {h | ⟪v,h⟫ = 0} t from
      ⟨(halfspace_quadratic I (rfl : op J z = op J z) hw hpos).2.2.1,
       (halfspace_quadratic I (rfl : op J z = op J z) hw hpos).2.2.2.1⟩
    have ht' : t ∈ tangent (heldContrast parameter v) parameter.truth :=
      (heldContrast_tangent parameter v).symm ▸ ht
    have htmin' : IsMinOn (criterion (op J) (op J z))
        (tangent (heldContrast parameter v) parameter.truth) t :=
      (heldContrast_tangent parameter v).symm ▸ htmin
    obtain ⟨hb, hbmin⟩ := argmax_spec (C := tangent parameter.domain parameter.truth)
      isClosed_closure (zero_mem_tangent _ _ parameter.truth_mem) I (op J z)
    obtain ⟨ha, hamin⟩ := argmax_spec (C := tangent (heldContrast parameter v) parameter.truth)
      isClosed_closure (zero_mem_tangent _ _ hfp) I (op J z)
    rw [argmax_unique (tangent_convex _ _ hd parameter.truth_mem) I hb hz hbmin hzmin,
      argmax_unique (tangent_convex _ _ hfd hfp) I ha ht' hamin htmin']
    rw [criterion_projection I (rfl : op J z = op J z)]
    have hdiff : t-z = (-⟪v,z⟫ / ⟪v,w⟫) • w := by simp [t, add_comm z]
    rw [hdiff, map_smul, hw, real_inner_smul_left, real_inner_smul_right,
      div_pow, Real.sq_sqrt hpos.le]
    field_simp [hpos.ne'])
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr H.posDef).posSemidef hpos
  have hmap := (HasLaw.comp (Y := fun x : ℝ ↦ x^2)
    ⟨(show Measurable (fun x : ℝ ↦ x^2) by fun_prop).aemeasurable, rfl⟩ hN).map_eq
  refine ⟨hlim.forall_aemeasurable, aemeasurable_id, ?_⟩
  have he : (multivariateGaussian (0 : V) J⁻¹).map
      (fun z ↦ (⟪v,z⟫ / Real.sqrt ⟪v,w⟫)^2) = chiSquareLaw 1 :=
    hmap.trans chiSquareLaw_one.symm
  simpa only [Measure.map_id, he] using hlim.tendsto


/-- Holding a single natural coordinate in any minimal regular exponential
family gives the one-degree-of-freedom nested LR limit. -/
theorem ExpFamily.Model.wilks_held_coordinate (F : ExpFamily.Model X d)
    {p : V} (hp : p ∈ F.domain) (hmin : F.MinimalAt p)
    (hmeas : Measurable F.partition) (i : Fin d)
    (sample : IIDSample P (F.law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample F.logDensity F.domain m)
    (hf : MaximizesInProbability sample F.logDensity (F.domain ∩ {q | q i = p i}) f) :
    TendstoInDistribution (fun n ω ↦ 2 *
      (sampleLogLikelihood sample F.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample F.logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) (chiSquareLaw 1) := by
  let v := EuclideanSpace.basisFun (Fin d) ℝ i
  have hv : v ≠ 0 := by
    intro he
    have h := congrArg (fun x : V ↦ x i) he
    simp [v, EuclideanSpace.basisFun_apply] at h
  have he : heldContrast (F.parameter p hp) v = F.domain ∩ {q | q i = p i} := by
    ext q
    simp only [heldContrast, ExpFamily.Model.parameter, mem_inter_iff, mem_ofPred_eq, v,
      EuclideanSpace.basisFun_inner,
      PiLp.sub_apply, sub_eq_zero]
  apply (F.regular hp hmin sample).wilks_held_contrast v hv m f hm (he.symm ▸ hf)
  intro n
  have hm' (a : Ω → V) (ha : AEMeasurable a P) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood sample F.logDensity n ω (a ω)) P := by
    apply Finset.aemeasurable_fun_sum
    intro j _
    have hi : Continuous (fun z : V × V ↦ ⟪z.1, z.2⟫) := by fun_prop
    exact (hi.measurable.comp_aemeasurable
      ((F.measurable_statistic.comp_aemeasurable (sample.law j).aemeasurable).prodMk ha)).sub
        (hmeas.comp_aemeasurable ha)
  exact (hm' _ (m.measurable_estimate n).aemeasurable).sub
    (hm' _ (f.measurable_estimate n).aemeasurable)

end Asymptotics
end
