module

public import Asymptotics.Chaining.Equicontinuity
public import Asymptotics.Local.Law
public import Asymptotics.Basic.Gaussian

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ}


/-- First-order pointwise expansion with an L4-Lipschitz normalized
remainder on a fixed compact neighborhood. The remainder is zero at the
truth, continuous for each observation, and no second sample derivative
is required. The mean expansion is the usual second-order population
criterion expansion, written in terms of the normalized remainder. -/
structure C1LocalLikelihood {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (p : InteriorPoint (EuclideanSpace ℝ (Fin d))) (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ) (score : X → (EuclideanSpace ℝ (Fin d)))
    (J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall p.truth radius ⊆ p.domain
  remainder : Metric.closedBall p.truth radius → X → ℝ
  expansion : ∀ (θ : Metric.closedBall p.truth radius) x, ℓ x θ - ℓ x p.truth =
    ⟪score x, (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ + ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖ * remainder θ x
  zero_remainder : ∀ x, remainder ⟨p.truth, Metric.mem_closedBall_self radius_pos.le⟩ x = 0
  continuous_remainder : ∀ x, Continuous (fun θ ↦ remainder θ x)
  measurable_remainder : ∀ θ, Measurable (remainder θ)
  lp_remainder : ∀ θ, MemLp (remainder θ) 4 ν
  lipschitz : ℝ≥0
  lip_remainder : ∀ s t, (∫ x, (remainder s x - remainder t x)^4 ∂ν) ≤
    (lipschitz : ℝ)^4 * dist s t ^ 4
  mean_expansion : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ θ : Metric.closedBall p.truth radius,
    dist (θ : (EuclideanSpace ℝ (Fin d))) p.truth < δ →
    |‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖ * (∫ x, remainder θ x ∂ν) +
      ⟪J ((θ : (EuclideanSpace ℝ (Fin d))) - p.truth), (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ / 2| ≤ ε * ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖^2
  symmetric : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫
  positive : ∀ x, x ≠ 0 → 0 < ⟪J x, x⟫

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
  {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ} {score : X → (EuclideanSpace ℝ (Fin d))} {J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))}

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Exact relative expansion of the negative likelihood difference in
root-n coordinates, with the empirical and population remainder terms
separated. -/
theorem C1LocalLikelihood.relative_expansion (H : C1LocalLikelihood ν p ℓ score J)
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (w : Ω)
    (θ : Metric.closedBall p.truth H.radius) {ε : ℝ} (_hε : 0 ≤ ε)
    (hstoch : |empiricalProcess sample H.remainder n θ w| ≤ ε)
    (hmean : |‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖ * (∫ x, H.remainder θ x ∂ν) +
      ⟪J ((θ : (EuclideanSpace ℝ (Fin d))) - p.truth), (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ / 2| ≤ ε * ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖^2) :
    let a := Real.sqrt (n : ℝ) • ((θ : (EuclideanSpace ℝ (Fin d)))-p.truth)
    let u := normalizedScore sample score n w
    |(sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
      (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ ε*(‖a‖+‖a‖^2) := by
  dsimp only
  let h : (EuclideanSpace ℝ (Fin d)) := (θ : (EuclideanSpace ℝ (Fin d)))-p.truth
  let s := Real.sqrt (n : ℝ)
  let a := s • h
  let u := normalizedScore sample score n w
  let M := ∫ x, H.remainder θ x ∂ν
  let G := empiricalProcess sample H.remainder n θ w
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 : s^2 = n := Real.sq_sqrt (by positivity)
  have hsum : sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth =
      ⟪u,a⟫ + ‖a‖*G + (n : ℝ)*‖h‖*M := by
    have he : sampleLogLikelihood sample ℓ n w θ - sampleLogLikelihood sample ℓ n w p.truth =
      ∑ i ∈ Finset.range n, (ℓ (sample.obs i w) θ - ℓ (sample.obs i w) p.truth) := by
        simp [sampleLogLikelihood, Finset.sum_sub_distrib]
    rw [he]
    simp only [H.expansion, Finset.sum_add_distrib, ← sum_inner, ← Finset.mul_sum]
    dsimp [u, a, G, empiricalProcess, normalizedScore, h, M]
    change _ = ⟪s⁻¹ • (∑ i ∈ Finset.range n, score (sample.obs i w)), s • ((θ : (EuclideanSpace ℝ (Fin d)))-p.truth)⟫ + _ + _
    rw [real_inner_smul_left, real_inner_smul_right, norm_smul, Real.norm_of_nonneg hs.le]
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
    field_simp
    ring
  have hnorm : ‖a‖ = s*‖h‖ := by simp [a, norm_smul, Real.norm_of_nonneg hs.le]
  have hquad : ⟪J a,a⟫ = (n : ℝ)*⟪J h,h⟫ := by
    dsimp [a]
    rw [map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc, ← pow_two, hs2]
  change |(sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
    (⟪J a,a⟫/2 - ⟪u,a⟫)| ≤ _
  have he : (sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ) -
      (⟪J a,a⟫/2 - ⟪u,a⟫) = -(‖a‖*G + (n : ℝ)*(‖h‖*M+⟪J h,h⟫/2)) := by
    rw [hquad]
    linarith [hsum]
  rw [he, abs_neg]
  calc
    _ ≤ |‖a‖*G| + |(n : ℝ)*(‖h‖*M+⟪J h,h⟫/2)| := abs_add_le _ _
    _ ≤ ‖a‖*ε + (n : ℝ)*(ε*‖h‖^2) := by
      simp only [abs_mul]
      rw [abs_of_nonneg (norm_nonneg a), abs_of_nonneg (show (0 : ℝ) ≤ n from Nat.cast_nonneg n)]
      exact add_le_add (mul_le_mul_of_nonneg_left hstoch (norm_nonneg _))
        (mul_le_mul_of_nonneg_left hmean (Nat.cast_nonneg _))
    _ = ε*(‖a‖+‖a‖^2) := by rw [hnorm, mul_pow, hs2]; ring

/-- The C1 route supplies the relative local expansion of `LocalLaw`: the
empirical-process estimate controls the stochastic remainder. No observed
Hessian is used. -/
theorem C1LocalLikelihood.localExpansion (H : C1LocalLikelihood ν p ℓ score J)
    (hd : 0 < d) (hd4 : d < 4) (sample : IIDSample P ν) :
    LocalLaw.LocalExpansion sample ℓ score
      (J : EuclideanSpace ℝ (Fin d) →L[ℝ] EuclideanSpace ℝ (Fin d)) p.truth := by
  intro ε hε η hη
  have he2 : 0 < ε/2 := half_pos hε
  obtain ⟨δ₁, hδ₁, hmean⟩ := H.mean_expansion (ε/2) he2
  obtain ⟨δ₂, hδ₂, hstoch⟩ := empiricalProcess_local_small hd hd4
    (isCompact_closedBall p.truth H.radius) sample H.remainder
    ⟨p.truth, Metric.mem_closedBall_self H.radius_pos.le⟩ H.measurable_remainder
    H.lp_remainder H.lipschitz H.lip_remainder H.continuous_remainder H.zero_remainder
    (ε/2) he2 η hη
  refine ⟨min H.radius (min δ₁ δ₂), lt_min H.radius_pos (lt_min hδ₁ hδ₂), ?_⟩
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine lt_of_le_of_lt (measure_mono ?_) (hstoch n)
  intro w hw h
  refine hw fun θ hθ ↦ ?_
  let θ' : Metric.closedBall p.truth H.radius :=
    ⟨θ, Metric.mem_closedBall.mpr (hθ.le.trans (min_le_left _ _))⟩
  have he := H.relative_expansion sample hn w θ' he2.le
    (h θ' (hθ.trans_le ((min_le_right _ _).trans (min_le_right _ _)))).le
    (hmean θ' (hθ.trans_le ((min_le_right _ _).trans (min_le_left _ _))))
  dsimp only [θ'] at he
  refine he.trans ?_
  nlinarith [mul_nonneg hε.le (sq_nonneg (‖Real.sqrt (n : ℝ) • (θ - p.truth)‖ - 1/2))]

/-- The C1 local route for a consistent maximizing sequence. -/
theorem C1LocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (H : C1LocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q :=
  LocalLaw.near_mle_limit H.symmetric H.positive (H.localExpansion hd hd4 sample) hcons
    (LocalLaw.nearMaximizes_of_maximizes hmax) hCLT

/-- Gaussian efficiency in the library's common vocabulary. The score
moments supply the inverse-information CLT, and the global consistency
argument may be any route (e.g. block Wald). -/
theorem C1LocalLikelihood.efficient_mle_limit
    (H : C1LocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I :=
  moments.efficient_of_symm hI sample (H.mle_limit hd hd4 sample m hcons hmax)

end Asymptotics.Chaining
end
