module

public import Asymptotics.Basic.Model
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

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

omit [InnerProductSpace ℝ E] [FiniteDimensional ℝ E] in
private theorem boundedInProbability_of_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {X : ℕ → Ω → E} {Z : Ω' → E}
    (h : TendstoInDistribution X atTop Z (fun _ ↦ P) Q) : BoundedInProbability P X := by
  intro η hη
  let F (n : ℕ) : Set E := {x | (n : ℝ) ≤ ‖x‖}
  have hclosed (n : ℕ) : IsClosed (F n) := isClosed_le continuous_const continuous_norm
  have hinter : (⋂ n, F n) = ∅ := by
    ext x
    simp only [mem_iInter, mem_empty_iff_false, iff_false]
    obtain ⟨n, hn⟩ := exists_nat_gt ‖x‖
    exact fun hx ↦ (not_le_of_gt hn) (hx n)
  let μ := Q.map Z
  have htail : Tendsto (fun n ↦ μ (F n)) atTop (𝓝 0) := by
    have ht := tendsto_measure_iInter_atTop (μ := μ)
      (fun n ↦ (hclosed n).measurableSet.nullMeasurableSet)
      (show Antitone F from fun n m hnm x hx ↦
        show (n : ℝ) ≤ ‖x‖ from (Nat.cast_le.mpr hnm).trans hx)
      ⟨0, measure_ne_top _ _⟩
    simpa [hinter, Function.comp_def] using ht
  obtain ⟨r, hr⟩ := (htail.eventually (Iio_mem_nhds hη)).exists
  have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto h.tendsto (hclosed r)
  refine ⟨r, Nat.cast_nonneg _, ?_⟩
  have ht := eventually_lt_of_limsup_lt (hlim.trans_lt hr)
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (X n)) (F r)) from
      ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
  filter_upwards [ht] with n hn
  change (P.map (X n)) (F r) < η at hn
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) (hclosed r).measurableSet] at hn
  have hsub : {ω | (r : ℝ) < ‖X n ω‖} ⊆ X n ⁻¹' F r := by
    intro ω (hw : (r : ℝ) < ‖X n ω‖)
    exact hw.le
  exact (measure_mono hsub).trans_lt hn

omit [IsProbabilityMeasure P] [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] in
private theorem consistent_of_local_approximation {t : E} {m b : ℕ → Ω → E}
    (hb : BoundedInProbability P b)
    (herror : TendstoInMeasure P (fun n ω ↦ rootNError m t n ω - b n ω) atTop (fun _ ↦ 0)) :
    Consistent P m t := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro δ hδ
  apply tendsto_order.2
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hhalf : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, htail⟩ := hb (η / 2) hhalf
  have hroot : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hlarge := hroot.eventually (eventually_gt_atTop ((R + 1) / δ))
  have hsmall := ((tendstoInMeasure_iff_norm.mp herror) 1 (by norm_num)).eventually
    (Iio_mem_nhds hhalf)
  filter_upwards [htail, hlarge, hsmall] with n ht hn he
  let B := {ω | R < ‖b n ω‖}
  let C := {ω | 1 ≤ ‖(rootNError m t n ω - b n ω) - 0‖}
  have hsub : {ω | δ ≤ ‖m n ω - t‖} ⊆ B ∪ C := by
    intro ω (hw : δ ≤ ‖m n ω - t‖)
    by_contra hw'
    have hb' : ‖b n ω‖ ≤ R := le_of_not_gt fun h ↦ hw' (Or.inl h)
    have he' : ‖rootNError m t n ω - b n ω‖ < 1 := by
      simpa only [sub_zero] using (lt_of_not_ge fun h ↦ hw' (Or.inr h) :
        ‖(rootNError m t n ω - b n ω) - 0‖ < 1)
    have hn' := (div_lt_iff₀ hδ).mp hn
    have hnorm : ‖rootNError m t n ω‖ ≤ ‖rootNError m t n ω - b n ω‖ + ‖b n ω‖ := by
      convert norm_add_le (rootNError m t n ω - b n ω) (b n ω) using 1
      rw [sub_add_cancel]
    have hscale : Real.sqrt (n : ℝ) * δ ≤ ‖rootNError m t n ω‖ := by
      rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
      exact mul_le_mul_of_nonneg_left hw (Real.sqrt_nonneg _)
    linarith
  calc
    _ ≤ P (B ∪ C) := measure_mono hsub
    _ ≤ P B + P C := measure_union_le _ _
    _ < η := by simpa [B, C, ENNReal.add_halves] using ENNReal.add_lt_add ht he

/-- Local data for a regular concave MLE. The inverse Hessian acts on the
score; the deterministic quadratic has a uniform growth bound around the
resulting comparison center. The limit law is for the transformed score.
Here the pointwise expansion is stated on the sample scale, so a family can
prove it either from one-observation moments or by an exact decomposition. -/
structure ConcaveLikelihoodLocal {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (sample : IIDSample P ν) (parameter : InteriorPoint E) where
  logDensity : X → E → ℝ
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
  score : X → E
  inverseHessian : E →L[ℝ] E
  quadratic : E → ℝ
  convex_quadratic : ConvexOn ℝ univ quadratic
  curvature : ℝ
  curvature_pos : 0 < curvature
  growth : ∀ u h : E, curvature * ‖h - inverseHessian u‖ ^ 2 ≤
    (quadratic h - ⟪u, h⟫) -
      (quadratic (inverseHessian u) - ⟪u, inverseHessian u⟫)
  pointwise : ∀ h : E, TendstoInMeasure P
    (fun n ω ↦
      (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) parameter.truth -
        logDensity (sample.obs i ω) (parameter.truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪(Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω), h⟫)
    atTop (fun _ ↦ quadratic h)

/-- The summed log likelihood of the first `n` observations. -/
@[expose] def sampleLogLikelihood {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (sample : IIDSample P ν) (logDensity : X → E → ℝ) (n : ℕ) (ω : Ω) (θ : E) : ℝ :=
  ∑ i ∈ Finset.range n, logDensity (sample.obs i ω) θ

/-- The normalized sum in the asymptotic linear representation. -/
@[expose] noncomputable def normalizedScore {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (sample : IIDSample P ν) (score : X → E) (n : ℕ) (ω : Ω) : E :=
  (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω)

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

/-- The argmin expansion, consistency, and limiting law for a measurable
estimator maximizing a concave likelihood with probability tending to one. -/
theorem concave_mle_limit {X Ω' : Type*} [MeasurableSpace X] [MeasurableSpace Ω']
    {ν : Measure X} {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    (H : ConcaveLikelihoodLocal sample parameter) (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ parameter.domain ∧
      IsMaxOn (sampleLogLikelihood sample H.logDensity n ω) parameter.domain (m.estimate n ω))})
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
  let D (n : ℕ) := a n ⁻¹' parameter.domain
  let L (n : ℕ) (ω : Ω) : E →ₗ[ℝ] ℝ := -(innerSL ℝ (u n ω)).toLinearMap
  have hb := boundedInProbability_of_limit hCLT
  have hA (n : ℕ) (ω : Ω) : ConvexOn ℝ (D n) (A n ω) := by
    have hconc (s : Finset ℕ) : ConcaveOn ℝ (D n)
        (fun h ↦ ∑ i ∈ s, H.logDensity (sample.obs i ω) (a n h)) := by
      classical
      induction s using Finset.induction_on with
      | empty =>
        have hc := (H.concave (sample.obs 0 ω)).comp_affineMap (a n)
        simpa only [Finset.sum_empty] using (concaveOn_const (c := (0 : ℝ)) hc.1)
      | insert i s hi ih =>
        apply (((H.concave (sample.obs i ω)).comp_affineMap (a n)).add ih).congr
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
    refine ⟨show a n (rootNError m.estimate t n ω) ∈ parameter.domain by rw [hs]; exact hmax'.1, ?_⟩
    intro h hh
    exact sub_le_sub_left (by rw [hs]; exact hmax'.2 hh) _
  have herror := convex_argmin_in_probability
    (D := D) (fun _ hK ↦ localDomain_eventually (t := parameter) hK) hA H.convex_quadratic
    L hpoint hb H.curvature_pos hgrowth hmin
  refine ⟨herror, consistent_of_local_approximation hb herror, ?_⟩
  have hmeas (n : ℕ) : AEMeasurable (rootNError m.estimate t n) P := by
    unfold rootNError
    exact ((m.measurable_estimate n).sub_const t).aemeasurable.const_smul _
  have hsl := hCLT.add_of_tendstoInMeasure_const herror
    (fun n ↦ (hmeas n).sub (hCLT.forall_aemeasurable n))
  exact hsl.congr (fun n ↦ ae_of_all P fun ω ↦ by simp [t])
    (ae_of_all Q fun ω ↦ add_zero (Z ω))

end Asymptotics

end
