module

public import Asymptotics.Families.GB2CubicSharp
public import Asymptotics.Families.GB2CubicScore
public import Asymptotics.Families.GB2CubicRefit
public import Asymptotics.Chaining.SumProjection
public import Asymptotics.Basic.ScoreCovariance

set_option linter.style.header false

/-! # Mixed root-n and cube-root GB2 likelihood expansion

Uniformly on bounded local sets, the actual log likelihood gain splits
into the regular quadratic criterion and the process at fixed rates
and join. The Gaussian score vector is independent of the width
process in the limit.

## Deviations

The expansion concerns local trials, with the regular coordinates
given by the join and relative rates. It does not assume localization
of global maximizers or assert it.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set RealInnerProductSpace
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T M : ℝ}

theorem nearby_regular (hA : 0 < A) (hB : 0 < B) {q : Triple} {n : ℕ}
    (hq : ‖q - center‖ ≤ M / sqrt (n : ℝ)) :
    Nearby A B ((A+B+1)*M / sqrt (n : ℝ)) (q 0) (A*q 1) (B*q 2) := by
  have he (i) := (PiLp.norm_apply_le (q-center) i).trans hq
  have hx : 0 ≤ M / sqrt (n : ℝ) := (norm_nonneg _).trans hq
  have h0 : |q 0| ≤ M / sqrt (n : ℝ) := by simpa [center] using he 0
  have h1 : |q 1 - 1| ≤ M / sqrt (n : ℝ) := by simpa [center] using he 1
  have h2 : |q 2 - 1| ≤ M / sqrt (n : ℝ) := by simpa [center] using he 2
  unfold Nearby
  rw [mul_div_assoc, show A*q 1-A = A*(q 1-1) by ring, show B*q 2-B = B*(q 2-1) by ring,
    abs_mul, abs_mul, abs_of_pos hA, abs_of_pos hB]
  exact ⟨h0.trans (le_mul_of_one_le_left hx (by linarith)),
    mul_le_mul (by linarith) h1 (abs_nonneg _) (by positivity),
    mul_le_mul (by linarith) h2 (abs_nonneg _) (by positivity)⟩

theorem joint_expansion (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) (hM : 0 ≤ M) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q ∈ fixedRateDomain, ‖q-center‖ ≤ M / sqrt (n : ℝ) ∧
      ∃ u ∈ Icc 0 (step n*T),
      ε ≤ |(jointLog n (data s ω) u (regular A B q) - jointLog n (data s ω) 0 (0,A,B)) -
        (quad s n ω q + gain s n ω 0 A B u)|}) atTop (𝓝 0) := by
  have h := (sharp_expansion hA hB s M (half_pos hε)).add
    (rootN_gain hA hB hT s (show 0 ≤ (A+B+1)*M by positivity) (half_pos hε))
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ (measure_mono ?_).trans (measure_union_le _ _))
  rintro ω ⟨q,hq,hn,u,hu,he⟩
  by_cases hg : ε/2 ≤ |gain s n ω (q 0) (A*q 1) (B*q 2) u - gain s n ω 0 A B u|
  · exact Or.inr ⟨_,_,_,_,nearby_regular hA hB hn,hu,hg⟩
  left
  refine ⟨q,hq,hn,le_of_not_gt ?_⟩
  intro hh
  rw [joint_gain, add_sub_right_comm, add_sub_add_comm] at he
  have ht := he.trans (abs_add_le _ _)
  change ¬ ε/2 ≤ |gain s n ω (regular A B q).1 (regular A B q).2.1
    (regular A B q).2.2 u - gain s n ω 0 A B u| at hg
  linarith only [ht,hh,lt_of_not_ge hg]

theorem sharp_score (hA : 0 < A) (hB : 0 < B) :
    ScoreMoments (law A B) (score A B) (fixedInformation (sharpModel A B)) := by
  rw [sharp_law hA hB]
  exact fixedScore_moments (sharp_mem hA hB) (by norm_num [sharpModel])

/-- The whole likelihood path and the three-dimensional score have
independent limits. -/
theorem joint_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : IIDSample P (law A B)) :
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      TendstoInDistribution
        (fun n ω ↦ (likelihood hA hB hT s n ω, normalizedScore s (score A B) n ω))
        atTop id (fun _ ↦ P)
        (((Q : Measure Paths).map (fun f ↦ f + driftPath A B T)).prod
          (multivariateGaussian 0 (fixedInformation (sharpModel A B)))) := by
  obtain ⟨Q, hm, h⟩ := score_limit hA hB hT s
  let W := (Q : Measure Paths).map (fun f ↦ f + driftPath A B T)
  have hz : Measurable (fun f : Paths ↦ f + driftPath A B T) :=
    (continuous_id.add continuous_const).measurable
  let _ : IsProbabilityMeasure W := by
    unfold W
    let := hz.aemeasurable (μ := (Q : Measure Paths))
    infer_instance
  have hs := sharp_score hA hB
  let G := likelihood hA hB hT s
  let Y := normalizedScore s (score A B)
  have hp (t : Triple) : ∃ M : ProbabilityMeasure ℝ,
      TendstoInDistribution (fun n w ↦ (G n w, ⟪Y n w,t⟫)) atTop id (fun _ ↦ P)
        (W.prod (M : Measure ℝ)) := by
    let f (x : ℝ) := ⟪score A B x,t⟫
    have hh := h f (hs.measurable_score.inner measurable_const)
      (hs.square_integrable t) (hs.centered t)
    refine ⟨⟨gaussianReal 0 (∫ x, f x ^ 2 ∂law A B).toNNReal, inferInstance⟩, ?_⟩
    apply hh.congr _ (ae_of_all _ fun _ ↦ rfl)
    intro n
    filter_upwards with ω
    simp only [Y, G, normalizedScore, real_inner_smul_left, sum_inner, f, smul_eq_mul]
  obtain ⟨N,hn⟩ := hp 0
  have hg : TendstoInDistribution G atTop id (fun _ ↦ P) W := by
    have ht := hn.continuous_comp continuous_fst
    refine ⟨ht.forall_aemeasurable, aemeasurable_id, ?_⟩
    have he : (⟨(W.prod (N : Measure ℝ)).map (Prod.fst ∘ id), by
        let := ht.aemeasurable_limit
        infer_instance⟩ : ProbabilityMeasure Paths) = ⟨W.map id, inferInstance⟩ := by
      apply Subtype.ext
      simp [Measure.map_fst_prod]
    rw [← he]
    exact ht.tendsto
  exact ⟨Q, hm, Chaining.product_of_projections hg (hs.clt s) hp⟩

end Asymptotics.GB2Cubic
end
