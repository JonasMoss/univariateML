module

public import Asymptotics.Convex.Gaussian
public import Asymptotics.Basic.Limit
public import Asymptotics.Convex.Argmin
public import Mathlib.MeasureTheory.Measure.Portmanteau

set_option linter.style.header false

/-! # Regular concave likelihoods

We isolate the pointwise local expansion from localization and the limit law.
The pointwise expansion must control random fluctuations of the remainder.
An expansion of its expectation by itself does not supply this control.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.LocalRootConcave

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

/-- The open interior parameter domain supplies a compact convex
neighbourhood at each truth, in any finite-dimensional Euclidean chart. -/
theorem exists_compact_convex_neighborhood (p : InteriorPoint E) :
    ∃ K : Set E, IsCompact K ∧ Convex ℝ K ∧ K ⊆ p.domain ∧
      p.truth ∈ interior K := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (p.isOpen_domain.mem_nhds p.truth_mem)
  refine ⟨Metric.closedBall p.truth (r/2),isCompact_closedBall _ _,
    convex_closedBall _ _,(Metric.closedBall_subset_ball (half_lt_self hr)).trans hsub,?_⟩
  exact mem_interior_iff_mem_nhds.mpr (Metric.closedBall_mem_nhds _ (half_pos hr))

omit [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] in
private theorem localDomain_eventually {t : InteriorPoint E} {K : Set E} (hK : IsCompact K) :
    ∀ᶠ n : ℕ in atTop, ∀ h ∈ K, t.truth + (Real.sqrt (n : ℝ))⁻¹ • h ∈ t.domain := by
  obtain ⟨δ, hδ, hball⟩ := Metric.mem_nhds_iff.mp (t.isOpen_domain.mem_nhds t.truth_mem)
  obtain ⟨R, hR, hKR⟩ := hK.isBounded.subset_ball_lt 0 (0 : E)
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hroot.eventually (eventually_gt_atTop (R / δ))] with n hn h hh
  have hnorm : ‖h‖ < R := by simpa only [Metric.mem_ball, dist_zero_right] using hKR hh
  have hr : 0 < Real.sqrt (n : ℝ) := (div_pos hR hδ).trans hn
  apply hball
  rw [Metric.mem_ball, dist_eq_norm, add_sub_cancel_left, norm_smul,
    Real.norm_of_nonneg (inv_nonneg.mpr hr.le), ← div_eq_inv_mul]
  exact (div_lt_iff₀ hr).2 (hnorm.trans (by
    have h := (div_lt_iff₀ hδ).mp hn
    rwa [mul_comm] at h))


theorem compact_limit {X Ω' : Type*} [MeasurableSpace X] [MeasurableSpace Ω']
    {ν : Measure X} {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    (H : ConcaveLikelihoodLocal sample parameter) {K : Set E}
    (hK : Convex ℝ K) (hKD : K ⊆ parameter.domain) (ht : parameter.truth ∈ interior K)
    (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ K ∧
      IsMaxOn (sampleLogLikelihood sample H.logDensity n ω) K (m.estimate n ω))})
      atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun n ω ↦ H.inverseHessian (normalizedScore sample H.score n ω)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        H.inverseHessian (normalizedScore sample H.score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧
      TendstoInDistribution (rootNError m.estimate parameter.truth) atTop Z (fun _ ↦ P) Q := by
  let t := parameter.truth
  let a (n : ℕ) : E →ᵃ[ℝ] E :=
    { toFun := fun h ↦ t + (Real.sqrt (n : ℝ))⁻¹ • h
      linear := (Real.sqrt (n : ℝ))⁻¹ • LinearMap.id
      map_vadd' := by intro x y; simp [smul_add, add_left_comm] }
  let ℓ := sampleLogLikelihood sample H.logDensity
  let A (n : ℕ) (ω : Ω) (h : E) := ℓ n ω t - ℓ n ω (a n h)
  let u := normalizedScore sample H.score
  let b (n : ℕ) (ω : Ω) := H.inverseHessian (u n ω)
  let D (n : ℕ) := a n ⁻¹' K
  let L (n : ℕ) (ω : Ω) : E →ₗ[ℝ] ℝ := -(innerSL ℝ (u n ω)).toLinearMap
  have hb := boundedInProbability_of_limit hCLT
  have hA (n : ℕ) (ω : Ω) : ConvexOn ℝ (D n) (A n ω) := by
    have hconc (s : Finset ℕ) : ConcaveOn ℝ (D n)
        (fun h ↦ ∑ i ∈ s, H.logDensity (sample.obs i ω) (a n h)) := by
      classical
      induction s using Finset.induction_on with
      | empty =>
        have hc := ((H.concave (sample.obs 0 ω)).subset hKD hK).comp_affineMap (a n)
        simpa only [Finset.sum_empty] using (concaveOn_const (c := (0 : ℝ)) hc.1)
      | insert i s hi ih =>
        apply ((((H.concave (sample.obs i ω)).subset hKD hK).comp_affineMap (a n)).add ih).congr
        intro h _
        simp only [Pi.add_apply, Function.comp_apply, Finset.sum_insert hi]
    exact ((hconc (Finset.range n)).neg.add_const (ℓ n ω t)).congr
      (fun h _ ↦ by simp [A, ℓ, sampleLogLikelihood, sub_eq_add_neg, add_comm])
  have hpoint (h : E) : TendstoInMeasure P (fun n ω ↦ A n ω h - L n ω h)
      atTop (fun _ ↦ H.quadratic h) := by
    simpa [A, L, a, ℓ, sampleLogLikelihood, u, normalizedScore, Finset.sum_sub_distrib, t,
      inner_smul_left, sum_inner] using H.pointwise h
  have hgrowth (n : ℕ) (ω : Ω) (h : E) :
      H.curvature * ‖h - b n ω‖ ^ 2 ≤
        H.quadratic h + L n ω h - (H.quadratic (b n ω) + L n ω (b n ω)) := by
    simpa [L, b, sub_eq_add_neg] using H.growth (u n ω) h
  have hmin : Tendsto (fun n ↦ P {ω | ¬ (rootNError m.estimate t n ω ∈ D n ∧
      IsMinOn (A n ω) (D n) (rootNError m.estimate t n ω))}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    apply measure_mono
    intro ω hw
    change ¬ (rootNError m.estimate t n ω ∈ D n ∧
      IsMinOn (A n ω) (D n) (rootNError m.estimate t n ω)) at hw
    intro hmax'
    apply hw
    have hs : a n (rootNError m.estimate t n ω) = m.estimate n ω := by
      have hne : Real.sqrt (n : ℝ) ≠ 0 := (Real.sqrt_pos.2 (Nat.cast_pos.mpr hn)).ne'
      change t + (Real.sqrt (n : ℝ))⁻¹ • (Real.sqrt (n : ℝ) • (m.estimate n ω - t)) = _
      rw [smul_smul, inv_mul_cancel₀ hne, one_smul, add_comm, sub_add_cancel]
    refine ⟨show a n (rootNError m.estimate t n ω) ∈ K by rw [hs]; exact hmax'.1, ?_⟩
    intro h hh
    exact sub_le_sub_left (by rw [hs]; exact hmax'.2 hh) _
  have herror := convex_argmin_in_probability
    (D := D) (fun C hC ↦ localDomain_eventually (t := ⟨interior K,isOpen_interior,parameter.truth,ht⟩) hC |>.mono
      (fun n hn h hh ↦ show a n h ∈ K from interior_subset (show a n h ∈ interior K from hn h hh))) hA H.convex_quadratic
    L hpoint hb H.curvature_pos hgrowth hmin
  have hmeas (n : ℕ) : AEMeasurable (rootNError m.estimate t n) P := by
    unfold rootNError
    exact ((m.measurable_estimate n).sub_const t).aemeasurable.const_smul _
  have hdist := limit_of_sub_tendstoInMeasure hCLT hmeas herror
  exact ⟨herror, consistent_of_rootN_limit hdist, hdist⟩


section Gaussian
open Matrix
variable {d : ℕ} {X : Type*} [MeasurableSpace X] {ν : Measure X}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "operator" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)
theorem efficient_compact_limit
    {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {logDensity : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter logDensity score J)
    {K : Set V} (hK : Convex ℝ K) (hKD : K ⊆ parameter.domain)
    (ht : parameter.truth ∈ interior K) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity K m) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        operator J⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J := by
  have hpos (t : V) (ht : t ≠ 0) : 0 < ⟪operator J t, t⟫ := by
    rw [real_inner_comm, inner_toEuclideanCLM]
    simpa using H.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp t ≠ 0 from fun h ↦ ht (WithLp.ofLp_injective 2 h))
  have hnonneg (t : V) : 0 ≤ ⟪operator J t, t⟫ := by
    by_cases ht : t = 0
    · simp [ht]
    exact (hpos t ht).le
  have hsym (x y : V) : ⟪operator J x, y⟫ = ⟪operator J y, x⟫ :=
    (information_inner_comm H.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hmid (x : V) : operator J (operator J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound (operator J) hpos
  let H' : ConcaveLikelihoodLocal sample parameter :=
    { logDensity := logDensity
      concave := H.concave
      score := score
      inverseHessian := operator J⁻¹
      quadratic := fun h ↦ ⟪operator J h, h⟫ / 2
      convex_quadratic := convex_quadratic (operator J) hsym hnonneg
      curvature := k / 2
      curvature_pos := by positivity
      growth := fun u h ↦ quadratic_growth (operator J) hsym hbound (hmid u) h
      pointwise := H.pointwise }
  have hCLT := H.toScoreMoments.inverse_information_clt sample
  obtain ⟨hlinear, hcons, hdist⟩ := compact_limit H' hK hKD ht m hmax hCLT
  exact ⟨hlinear, hcons, H.posDef, hdist⟩


end Gaussian
end Asymptotics.LocalRootConcave
end
