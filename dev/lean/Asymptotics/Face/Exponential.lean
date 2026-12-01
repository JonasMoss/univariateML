module

public import Asymptotics.Face.Likelihood
public import Asymptotics.ExpFamily.Basic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Exponential families restricted to convex parameter sets -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

noncomputable def matrixInformation {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) : Information (op J) := by
  have hpos (t : V) (ht : t ≠ 0) : 0 < ⟪op J t, t⟫ := by
    rw [real_inner_comm, inner_toEuclideanCLM]
    simpa using hJ.dotProduct_mulVec_pos
      (show WithLp.ofLp t ≠ 0 from fun h ↦ ht (WithLp.ofLp_injective 2 h))
  let h := exists_quadratic_lower_bound (op J) hpos
  exact ⟨fun x y ↦ (information_inner_comm hJ.isHermitian x y).trans (real_inner_comm _ _),
    h.choose, h.choose_spec.1, h.choose_spec.2⟩

/-- An ambient pointwise expansion can be upgraded by the open-domain
Hjort–Pollard lemma before restricting to the feasible side. -/
theorem uniform_of_ambient_pointwise {F : ExpFamily.Model X d} {p : V} (hp : p ∈ F.domain)
    (hJ : F.MinimalAt p) {D : Set V}
    (sample : IIDSample P (F.law p)) :
    UniformExpansion P (localDomain D p) (contrast sample F.logDensity p)
      (op (F.information p)) (normalizedScore sample (F.score p)) := by
  let H := F.regular hp hJ sample
  let J := op (F.information p)
  let U := normalizedScore sample (F.score p)
  let A := contrast sample F.logDensity p
  let B (n : ℕ) (ω : Ω) (h : V) := A n ω h + ⟪U n ω, h⟫
  have hq : ConvexOn ℝ univ (fun h : V ↦ ⟪J h, h⟫ / 2) :=
    convex_quadratic J (matrixInformation hJ).symmetric
      (fun h ↦ (mul_nonneg (matrixInformation hJ).positive.le (sq_nonneg _)).trans
        ((matrixInformation hJ).lower h))
  have hdom (h : V) : ∀ᶠ n in atTop, h ∈ localDomain F.domain p n := by
    have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    have hinv := tendsto_inv_atTop_zero.comp hroot
    have hlim : Tendsto (fun n : ℕ ↦ p + (Real.sqrt (n : ℝ))⁻¹ • h) atTop (𝓝 p) := by
      simpa using tendsto_const_nhds.add (hinv.smul_const h)
    filter_upwards [hlim.eventually (F.isOpen_domain.mem_nhds hp),
      eventually_gt_atTop (0 : ℕ)] with n hn hn'
    simpa [localDomain, scale_eq hn'] using hn
  have hconv (n : ℕ) (ω : Ω) : ConvexOn ℝ (localDomain F.domain p n) (B n ω) := by
    have hlin : ConvexOn ℝ (localDomain F.domain p n) (fun h ↦ ⟪U n ω, h⟫) := by
      refine ⟨F.convex_domain.affine_preimage _, ?_⟩
      intro x _ y _ a b _ _ _
      change ⟪U n ω, a • x + b • y⟫ ≤ a * ⟪U n ω, x⟫ + b * ⟪U n ω, y⟫
      rw [inner_add_right, real_inner_smul_right, real_inner_smul_right]
    exact (contrast_convex (p := p) F.logDensity_concave n ω).add hlin
  have hpoint (h : V) : TendstoInMeasure P (fun n ω ↦ B n ω h) atTop
      (fun _ ↦ ⟪J h, h⟫ / 2) := by
    apply (H.pointwise h).congr' ?_ EventuallyEq.rfl
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact ae_of_all _ fun ω ↦ by
      simp only [B, A, U, contrast, localMap_apply, scale_eq hn, sampleLogLikelihood,
        Finset.sum_sub_distrib, ExpFamily.Model.parameter]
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

/-- The constrained exponential-family MLE and its likelihood increment.
The score limit is expressed as the information operator applied to a
canonical draw with inverse-information covariance. -/
theorem exponential_mle_limit (F : ExpFamily.Model X d) {p : V} (hp : p ∈ F.domain)
    (hJ : F.MinimalAt p) {D : Set V} (hd : Convex ℝ D) (hpD : p ∈ D)
    (hD : D ⊆ F.domain) (hmeas : Measurable F.partition)
    (sample : IIDSample P (F.law p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample F.logDensity D m) :
    let J := op (F.information p)
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hpD)
      (matrixInformation hJ)
    let G := multivariateGaussian (0 : V) (F.information p)⁻¹
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ J) (fun _ ↦ P) G ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample F.logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample F.logDensity n ω p))
      atTop (fun z ↦ -2 * criterion J (J z) (b (J z))) (fun _ ↦ P) G := by
  let M := F.information p
  have hmid (x : V) : op M (op M⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
    rfl
  have hc := ((F.regular hp hJ sample).toScoreMoments.inverse_information_clt sample)
    |>.continuous_comp (op M).continuous
  have hCLT : TendstoInDistribution (normalizedScore sample (F.score p)) atTop
      (op M : V → V) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) :=
    hc.congr (fun n ↦ ae_of_all P fun ω ↦ hmid _) (ae_of_all _ fun _ ↦ rfl)
  apply concave_mle_limit hd hpD (matrixInformation hJ) hCLT
    (uniform_of_ambient_pointwise (D := D) hp hJ sample)
    (fun x ↦ (F.logDensity_concave x).subset hD hd) m hmax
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

end Asymptotics.Face

end
