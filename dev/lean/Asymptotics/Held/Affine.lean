module

public import Asymptotics.Local.Gaussian
public import Asymptotics.Convex.Gaussian

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Held

variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Affine chart with a specified true value. -/
@[expose] noncomputable def chart (A : F →L[ℝ] E) (p : E) (t : F) (z : F) : E :=
  p + A (z - t)

@[expose] noncomputable def point (A : F →L[ℝ] E) (p : InteriorPoint E) (t : F) :
    InteriorPoint F :=
  ⟨chart A p.truth t ⁻¹' p.domain,
    p.isOpen_domain.preimage (by unfold chart; fun_prop), t,
    by simpa [chart] using p.truth_mem⟩

/-- Information in the free chart is the pullback of the all-free quadratic form. -/
@[expose] noncomputable def information (A : F →L[ℝ] E) (J : Matrix (Fin d) (Fin d) ℝ) :
    Matrix (Fin k) (Fin k) ℝ :=
  (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)).symm (A.adjoint.comp ((op J).comp A))

theorem information_operator (A : F →L[ℝ] E) (J : Matrix (Fin d) (Fin d) ℝ) :
    op (information A J) = A.adjoint.comp ((op J).comp A) := by simp [information]

theorem information_quadratic (A : F →L[ℝ] E) (J : Matrix (Fin d) (Fin d) ℝ) (v : F) :
    ⟪op (information A J) v, v⟫ = ⟪op J (A v), A v⟫ := by
  rw [information_operator, ContinuousLinearMap.comp_apply, ContinuousLinearMap.adjoint_inner_left]
  rfl

theorem information_posDef {A : F →L[ℝ] E} (ha : Function.Injective A)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) : (information A J).PosDef := by
  rw [Matrix.posDef_iff_dotProduct_mulVec]
  refine ⟨?_, ?_⟩
  · change star (information A J) = information A J
    apply (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)).injective
    change op (star (information A J)) = op (information A J)
    rw [map_star, information_operator, ContinuousLinearMap.star_eq_adjoint]
    rw [ContinuousLinearMap.adjoint_comp, ContinuousLinearMap.adjoint_comp,
      ContinuousLinearMap.adjoint_adjoint, ← ContinuousLinearMap.star_eq_adjoint, ← map_star]
    rw [show star J = J from hJ.isHermitian.eq]
    rfl
  · intro w hw
    let v : F := WithLp.toLp 2 w
    have hv : A v ≠ 0 := by
      intro h
      apply hw
      exact congrArg WithLp.ofLp (ha (h.trans (map_zero A).symm))
    have hw' : (WithLp.ofLp (A v)) ≠ 0 := fun h ↦ hv (WithLp.ofLp_injective 2 h)
    change w ⬝ᵥ (information A J *ᵥ w) > 0
    rw [← inner_toEuclideanCLM (information A J) v v, real_inner_comm,
      information_quadratic, real_inner_comm, inner_toEuclideanCLM]
    exact hJ.dotProduct_mulVec_pos hw'

theorem scoreMoments_restrict {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (h : ScoreMoments ν score J) (A : F →L[ℝ] E) (ha : Function.Injective A) :
    ScoreMoments ν (fun x ↦ A.adjoint (score x)) (information A J) := by
  have he (v : F) (x : X) : ⟪A.adjoint (score x), v⟫ = ⟪score x, A v⟫ :=
    ContinuousLinearMap.adjoint_inner_left A v (score x)
  refine ⟨information_posDef ha h.posDef, A.adjoint.continuous.measurable.comp h.measurable_score,
    ?_, ?_, ?_⟩
  · intro v
    simpa only [he] using h.square_integrable (A v)
  · intro v
    simpa only [he] using h.centered (A v)
  · intro v
    rw [information_quadratic]
    simpa only [he] using h.variance (A v)

/-- The free score sum is the projection of the original score sum, with
its covariance compressed before inversion. -/
theorem score_clt_restrict {sample : IIDSample P ν} {score : X → E}
    {J : Matrix (Fin d) (Fin d) ℝ} (h : ScoreMoments ν score J)
    (A : F →L[ℝ] E) (ha : Function.Injective A) :
    TendstoInDistribution
      (fun n ω ↦ op (information A J)⁻¹ (A.adjoint (normalizedScore sample score n ω)))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information A J)⁻¹) := by
  have h' := (scoreMoments_restrict h A ha).inverse_information_clt sample
  convert h' using 2
  funext ω
  simp [normalizedScore, map_smul, map_sum]

/-- A linear map of Hessians, used both for differentiation and integration. -/
@[expose] noncomputable def compress (A : F →L[ℝ] E) :
    (E →L[ℝ] E) →L[ℝ] (F →L[ℝ] F) :=
  (ContinuousLinearMap.compL ℝ F E F A.adjoint).comp
    ((ContinuousLinearMap.compL ℝ F E E).flip A)

theorem compress_apply (A : F →L[ℝ] E) (H : E →L[ℝ] E) :
    compress A H = A.adjoint.comp (H.comp A) := rfl

/-- Local differential data restrict to an isometric affine slice. -/
noncomputable def local_restrict {p : InteriorPoint E} {L : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H) (A : F →L[ℝ] E)
    (ha : Isometry A) (t : F) :
    LocalLikelihood (ν := ν) (point A p t)
      (fun x z ↦ L x (chart A p.truth t z))
      (fun x z ↦ A.adjoint (g x (chart A p.truth t z)))
      (fun x z ↦ compress A (H x (chart A p.truth t z))) := by
  have hc (z : F) : chart A p.truth t z ∈ Metric.closedBall p.truth h.radius ↔
      z ∈ Metric.closedBall t h.radius := by
    simp only [Metric.mem_closedBall, chart, dist_eq_norm, add_sub_cancel_left]
    rw [ha.norm_map_of_map_zero (map_zero A)]
  have hd (z : F) : HasFDerivAt (chart A p.truth t) A z := by
    unfold chart
    exact (A.hasFDerivAt.comp z ((hasFDerivAt_id z).sub_const t)).const_add _
  refine { radius := h.radius
           radius_pos := h.radius_pos
           ball_subset := fun z hz ↦ h.ball_subset ((hc z).mpr hz)
           deriv_log := ?_
           deriv_gradient := ?_
           continuous_hessian := ?_
           measurable_hessian := ?_
           envelope := fun x ↦ ‖compress A‖ * h.envelope x
           integrable_envelope := h.integrable_envelope.const_mul _
           bound := ?_ }
  · intro x z hz
    have hh := (h.deriv_log x _ ((hc z).mpr hz)).comp z (hd z)
    apply hh.congr_fderiv
    ext v
    exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
  · intro x z hz
    exact A.adjoint.hasFDerivAt.comp z ((h.deriv_gradient x _ ((hc z).mpr hz)).comp z (hd z))
  · intro x
    exact (compress A).continuous.comp_continuousOn
      ((h.continuous_hessian x).comp (by unfold chart; fun_prop)
        (fun z hz ↦ (hc z).mpr hz))
  · intro z hz
    exact (compress A).continuous.measurable.comp (h.measurable_hessian _ ((hc z).mpr hz))
  · intro x z hz
    exact ((compress A).le_opNorm _).trans
      (mul_le_mul_of_nonneg_left (h.bound x _ ((hc z).mpr hz)) (norm_nonneg _))

theorem mean_hessian_restrict {p : InteriorPoint E} {L : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p L g H) (A : F →L[ℝ] E)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hm : (∫ x, H x p.truth ∂ν) = -op J) :
    (∫ x, compress A (H x p.truth) ∂ν) = -op (information A J) := by
  have ht := Metric.mem_closedBall_self h.radius_pos.le (x := p.truth)
  have hi : Integrable (fun x ↦ H x p.truth) ν :=
    h.integrable_envelope.mono' (h.measurable_hessian _ ht).aestronglyMeasurable
      (ae_of_all _ fun x ↦ h.bound x _ ht)
  rw [(compress A).integral_comp_comm hi, hm, map_neg, information_operator, compress_apply]

/-- Concavity and the pointwise quadratic expansion also restrict to
an arbitrary injective affine chart, without a separate consistency proof. -/
theorem concave_restrict {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (h : RegularConcaveLikelihood sample p L score J)
    (A : F →L[ℝ] E) (ha : Function.Injective A) (t : F) :
    RegularConcaveLikelihood sample (point A p t)
      (fun x z ↦ L x (chart A p.truth t z))
      (fun x ↦ A.adjoint (score x)) (information A J) := by
  refine { toScoreMoments := scoreMoments_restrict h.toScoreMoments A ha
           concave := ?_
           pointwise := ?_ }
  · intro x
    let f : F →ᵃ[ℝ] E :=
      { toFun := chart A p.truth t
        linear := A.toLinearMap
        map_vadd' := by
          intro z v
          simp [chart, vadd_eq_add, map_add, add_sub_assoc, add_comm, add_left_comm]
          abel }
    exact (h.concave x).comp_affineMap f
  · intro v
    have he (n : ℕ) : chart A p.truth t (t + (Real.sqrt (n : ℝ))⁻¹ • v) =
        p.truth + (Real.sqrt (n : ℝ))⁻¹ • A v := by
      simp [chart, map_smul]
    simpa only [point, chart, sub_self, map_zero, add_zero, add_sub_cancel_left,
      map_smul, information_quadratic, normalizedScore, ← map_sum, ← map_smul,
      ContinuousLinearMap.adjoint_inner_left] using h.pointwise (A v)

end Asymptotics.Held

end
