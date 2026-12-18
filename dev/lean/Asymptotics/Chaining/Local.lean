module

public import Asymptotics.Chaining.Equicontinuity
public import Asymptotics.Convex.Quadratic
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

/-- Deterministic local quadratic comparison. If `A` is uniformly close to
the quadratic `q` with relative error `ε(1+‖·‖²)` and `a` minimizes `A` up to
slack `ε + k t²/8`, then `a` lies within `t` of the minimizer `b` of `q`. -/
theorem quadratic_comparison {k R t : ℝ} (hk : 0 < k) (hR : 0 ≤ R) (ht : 0 < t) :
    ∃ ε > (0 : ℝ), ∀ (a b : (EuclideanSpace ℝ (Fin d))) (qa qb Aa Ab : ℝ),
      ‖b‖ ≤ R → (k/2)*‖a-b‖^2 ≤ qa-qb →
      |Aa-qa| ≤ ε*(1+‖a‖^2) → |Ab-qb| ≤ ε*(1+‖b‖^2) →
      Aa ≤ Ab + ε + k*t^2/8 → ‖a-b‖ < t := by
  let D := 2 + 2*R + 3*R^2
  have hD : 0 < D := by dsimp [D]; positivity
  have hD2 : 2 ≤ D := by dsimp [D]; nlinarith [sq_nonneg R]
  let ε := min (k/24) (k*t^2/(8*D))
  have hε : 0 < ε := lt_min (by positivity) (by positivity)
  refine ⟨ε, hε, ?_⟩
  intro a b qa qb Aa Ab hb hg ha hbb hmin
  by_contra hn
  have htn : t ≤ ‖a-b‖ := le_of_not_gt hn
  have htriangle : ‖a‖ ≤ ‖a-b‖ + R := by
    have h := norm_add_le (a-b) b
    rw [sub_add_cancel] at h
    linarith
  have hsq : ‖a‖^2 ≤ 2*‖a-b‖^2 + 2*R^2 := by
    have h := pow_le_pow_left₀ (norm_nonneg a) htriangle 2
    nlinarith [sq_nonneg (‖a-b‖-R)]
  have hbsq := pow_le_pow_left₀ (norm_nonneg b) hb 2
  have hsum : 1+‖a‖^2+1+‖b‖^2 ≤ 3*‖a-b‖^2+D := by
    dsimp [D]; linarith [sq_nonneg ‖a-b‖]
  have hgap : (k/2)*‖a-b‖^2 ≤ ε*(3*‖a-b‖^2+D) + ε + k*t^2/8 := by
    have h₁ := (abs_le.mp ha).1
    have h₂ := (abs_le.mp hbb).2
    have h₃ := mul_le_mul_of_nonneg_left hsum hε.le
    linarith
  have he₁ : ε ≤ k/24 := min_le_left _ _
  have he₂ : ε * D ≤ k*t^2/8 := by
    have h := (le_div_iff₀ (show 0 < 8*D by positivity)).mp (min_le_right (k/24) (k*t^2/(8*D)))
    change ε * (8*D) ≤ _ at h
    nlinarith
  have he₃ : ε ≤ k*t^2/16 := by nlinarith [mul_le_mul_of_nonneg_left hD2 hε.le]
  have hsq' := pow_le_pow_left₀ ht.le htn 2
  have h₃ := mul_le_mul_of_nonneg_right he₁ (sq_nonneg ‖a-b‖)
  have h₄ := mul_le_mul_of_nonneg_left hsq' (show 0 ≤ k/8 by positivity)
  have hp : 0 < k*‖a-b‖^2 := mul_pos hk (sq_pos_of_pos (ht.trans_le htn))
  nlinarith only [hgap, he₂, he₃, h₃, h₄, hp]

/-- `quadratic_comparison` with an exact minimizer. -/
theorem shell_quadratic_comparison {k R t : ℝ} (hk : 0 < k) (hR : 0 ≤ R) (ht : 0 < t) :
    ∃ ε > (0 : ℝ), ∀ (a b : (EuclideanSpace ℝ (Fin d))) (qa qb Aa Ab : ℝ),
      ‖b‖ ≤ R → (k/2)*‖a-b‖^2 ≤ qa-qb →
      |Aa-qa| ≤ ε*(1+‖a‖^2) → |Ab-qb| ≤ ε*(1+‖b‖^2) →
      Aa ≤ Ab → ‖a-b‖ < t := by
  obtain ⟨ε, hε, h⟩ := quadratic_comparison (d := d) hk hR ht
  refine ⟨ε, hε, fun a b qa qb Aa Ab hb hg ha hb' hmin ↦ h a b qa qb Aa Ab hb hg ha hb' ?_⟩
  have := mul_nonneg hk.le (sq_nonneg t)
  linarith

/-- `quadratic_comparison` with relative error `ε(‖a‖+‖a‖²)`. This allows the
estimator to be only consistent at the outset, rather than root-n tight. -/
theorem relative_quadratic_comparison {k R t : ℝ} (hk : 0 < k) (hR : 0 ≤ R) (ht : 0 < t) :
    ∃ ε > (0 : ℝ), ∀ (a b : (EuclideanSpace ℝ (Fin d))) (qa qb Aa Ab : ℝ),
      ‖b‖ ≤ R → (k/2)*‖a-b‖^2 ≤ qa-qb →
      |Aa-qa| ≤ ε*(‖a‖+‖a‖^2) → |Ab-qb| ≤ ε*(‖b‖+‖b‖^2) →
      Aa ≤ Ab + ε + k*t^2/8 → ‖a-b‖ < t := by
  obtain ⟨ε, hε, h⟩ := quadratic_comparison (d := d) hk hR ht
  have hrel (x : ℝ) : ε/2*(x+x^2) ≤ ε*(1+x^2) := by
    nlinarith [mul_nonneg hε.le (sq_nonneg (x - 1/2))]
  refine ⟨ε/2, half_pos hε, fun a b qa qb Aa Ab hb hg ha hb' hmin ↦
    h a b qa qb Aa Ab hb hg (ha.trans (hrel _)) (hb'.trans (hrel _)) ?_⟩
  linarith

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

/-- The C1 local route for a consistent maximizing sequence: the empirical
process estimate supplies the stochastic remainder, and local quadratic
comparison supplies root-n localization and efficiency. No observed Hessian
is used. -/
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
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let K := Metric.closedBall p.truth H.radius
  let t₀ : K := ⟨p.truth, Metric.mem_closedBall_self H.radius_pos.le⟩
  let a := rootNError m.estimate p.truth
  let b (n : ℕ) (w : Ω) := J.symm (normalizedScore sample score n w)
  let A (n : ℕ) (w : Ω) (θ : (EuclideanSpace ℝ (Fin d))) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : (EuclideanSpace ℝ (Fin d))) :=
    ⟪J v,v⟫/2 - ⟪normalizedScore sample score n w,v⟫
  obtain ⟨k, hk, hpos⟩ := exists_quadratic_lower_bound (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.positive
  have hlin : TendstoInMeasure P (fun n w ↦ a n w - b n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, htail⟩ := exists_eventually_norm_tail hCLT hη'
    obtain ⟨ε, hε, hcmp⟩ := relative_quadratic_comparison (d := d) hk hR ht
    obtain ⟨δ₁, hδ₁, hmean⟩ := H.mean_expansion ε hε
    obtain ⟨δ₂, hδ₂, hstoch⟩ := empiricalProcess_local_small hd hd4
      (isCompact_closedBall p.truth H.radius) sample H.remainder t₀ H.measurable_remainder
      H.lp_remainder H.lipschitz H.lip_remainder H.continuous_remainder H.zero_remainder ε hε (η/4) hη'
    let r := min H.radius (min δ₁ δ₂)
    have hr : 0 < r := lt_min H.radius_pos (lt_min hδ₁ hδ₂)
    have hrH : r ≤ H.radius := min_le_left _ _
    have hr₁ : r ≤ δ₁ := (min_le_right _ _).trans (min_le_left _ _)
    have hr₂ : r ≤ δ₂ := (min_le_right _ _).trans (min_le_right _ _)
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hm := hmax.tendsto_failure_isMaxOn.eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ)] with n hnR hnnear hnmax hnsqrt hn
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let D := {w | ¬ IsMaxOn (sampleLogLikelihood sample ℓ n w) p.domain (m.estimate n w)}
    let F := {w | ¬ ∀ θ : K, dist θ t₀ < δ₂ →
      |empiricalProcess sample H.remainder n θ w| < ε}
    have hsub : {w | t ≤ ‖(a n w - b n w) - 0‖} ⊆ ((B ∪ C) ∪ D) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : IsMaxOn (sampleLogLikelihood sample ℓ n w) p.domain (m.estimate n w) :=
        not_not.mp fun h ↦ hbad (Or.inl (Or.inr h))
      have hstochw : ∀ θ : K, dist θ t₀ < δ₂ →
          |empiricalProcess sample H.remainder n θ w| < ε := not_not.mp fun h ↦ hbad (Or.inr h)
      let θb := p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w
      have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (by exact_mod_cast hn)
      have hθb : dist θb p.truth < r := by
        rw [dist_eq_norm, show θb - p.truth = (Real.sqrt (n : ℝ))⁻¹ • b n w by dsimp [θb]; abel,
          norm_smul, Real.norm_of_nonneg (by positivity), ← div_eq_inv_mul]
        apply (div_lt_iff₀ hs).mpr
        exact hb.trans (by simpa [mul_comm] using (div_lt_iff₀ hr).mp hnsqrt)
      let θa' : K := ⟨m.estimate n w, Metric.mem_closedBall.mpr (ha.le.trans hrH)⟩
      let θb' : K := ⟨θb, Metric.mem_closedBall.mpr (hθb.le.trans hrH)⟩
      have hbscale : Real.sqrt (n : ℝ) • (θb-p.truth) = b n w := by
        dsimp [θb]
        rw [add_sub_cancel_left, smul_smul, mul_inv_cancel₀ hs.ne', one_smul]
      have haexp := H.relative_expansion sample hn w θa' hε.le
        (hstochw θa' (ha.trans_le hr₂)).le (hmean θa' (ha.trans_le hr₁))
      have hbexp := H.relative_expansion sample hn w θb' hε.le
        (hstochw θb' (hθb.trans_le hr₂)).le (hmean θb' (hθb.trans_le hr₁))
      change |A n w (m.estimate n w) - q n w (a n w)| ≤ ε*(‖a n w‖+‖a n w‖^2) at haexp
      dsimp only [θb'] at hbexp
      rw [hbscale] at hbexp
      change |A n w θb - q n w (b n w)| ≤ ε*(‖b n w‖+‖b n w‖^2) at hbexp
      have hgap : (k/2)*‖a n w-b n w‖^2 ≤ q n w (a n w)-q n w (b n w) :=
        quadratic_growth (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.symmetric hpos (J.apply_symm_apply _) _
      have hAa : A n w (m.estimate n w) ≤ A n w θb := by
        have hh := hmaxw (H.ball_subset θb'.property)
        change sampleLogLikelihood sample ℓ n w θb ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) at hh
        dsimp [A]
        linarith
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ hb.le hgap haexp hbexp
        (by have := mul_nonneg hk.le (sq_nonneg t); linarith))
    calc
      _ ≤ P (((B ∪ C) ∪ D) ∪ F) := measure_mono hsub
      _ ≤ P (B ∪ C ∪ D) + P F := measure_union_le _ _
      _ ≤ P (B ∪ C) + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ ≤ P B + P C + P D + P F := by
        gcongr
        exact measure_union_le _ _
      _ < η := by
        have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnmax) (hstoch n)
        have he : η/4 + η/4 + η/4 + η/4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η+η = η*4 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact h.trans_le he.le
  refine ⟨hlin, hcons, ?_⟩
  exact limit_of_sub_tendstoInMeasure hCLT
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hlin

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
    Efficient P m.estimate p.truth I := by
  have hInv (x : EuclideanSpace ℝ (Fin d)) :
      J.symm x = Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x := by
    apply J.injective
    rw [J.apply_symm_apply]
    change x = (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d)))
      (Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x)
    rw [hI, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp moments.posDef.isUnit), map_one]
    rfl
  have hc : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
    simpa only [hInv] using moments.inverse_information_clt sample
  obtain ⟨he, hco, hl⟩ := H.mle_limit hd hd4 sample m hcons hmax hc
  exact ⟨by simpa only [hInv] using he, hco, moments.posDef, hl⟩

end Asymptotics.Chaining
end
