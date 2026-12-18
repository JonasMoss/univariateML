module

public import Asymptotics.Chaining.Shell

set_option linter.style.header false

public section

open Metric Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ}

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
    {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ} {score : X → (EuclideanSpace ℝ (Fin d))} {J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))}

/-- Optimized contrast under a feasible quadratic trial and quadratic growth on the constraint. -/
theorem ShellLocalLikelihood.optimized_error
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → EuclideanSpace ℝ (Fin d)}
    {o : ℕ} (H : ShellLocalLikelihood o ν p ℓ score J) (hd : 0 < d) (hdo : d < o)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (D : Set (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ D m)
    (b : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (hCLT : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    (htrial : ∀ (n : ℕ) w, 0 < n → p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ p.domain →
      p.truth + (Real.sqrt (n : ℝ))⁻¹ • b n w ∈ D)
    (hgrowth : ∀ k : ℝ, (∀ v, k*‖v‖^2 ≤ ⟪J v,v⟫) →
      ∀ (n : ℕ) w, 0 < n → m.estimate n w ∈ D →
      let a := rootNError m.estimate p.truth n w
      (k/2)*‖a-b n w‖^2 ≤ (⟪J a,a⟫/2 - ⟪normalizedScore sample score n w,a⟫) -
        (⟪J (b n w),b n w⟫/2 - ⟪normalizedScore sample score n w,b n w⟫)) :
    TendstoInMeasure P (fun n w ↦
      sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      (⟪J (b n w),b n w⟫/2 - ⟪normalizedScore sample score n w,b n w⟫)) atTop (fun _ ↦ 0) := by
  let K := Metric.closedBall p.truth H.radius
  let a := rootNError m.estimate p.truth
  let A (n : ℕ) (w : Ω) (θ : (EuclideanSpace ℝ (Fin d))) :=
    sampleLogLikelihood sample ℓ n w p.truth - sampleLogLikelihood sample ℓ n w θ
  let q (n : ℕ) (w : Ω) (v : (EuclideanSpace ℝ (Fin d))) :=
    ⟪J v,v⟫/2 - ⟪normalizedScore sample score n w,v⟫
  obtain ⟨k, hk, hpos⟩ := exists_quadratic_lower_bound (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) H.positive
  have hlin : TendstoInMeasure P (fun n w ↦ A n w (m.estimate n w) - q n w (b n w)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro t ht
    refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, htail⟩ := exists_eventually_norm_tail hCLT hη'
    obtain ⟨e, he, hcmp⟩ := shell_quadratic_comparison (d := d) hk hR (show (0:ℝ)<1 by norm_num)
    let ε := min e (t / (2*(1+(R+1)^2)))
    have hε : 0 < ε := lt_min he (by positivity)
    have heps : ε ≤ e := min_le_left _ _
    have he2 : 0 < ε/2 := by positivity
    obtain ⟨δ₁, hδ₁, hmean⟩ := H.mean_expansion (ε/2) he2
    obtain ⟨δ₂, hδ₂, hδ₂H, hstoch⟩ := H.toShellFields.peeling hd hdo sample (ε/2) he2 (η/4) hη'
    let r := min H.radius (min δ₁ δ₂)
    have hr : 0 < r := lt_min H.radius_pos (lt_min hδ₁ hδ₂)
    have hrH : r ≤ H.radius := min_le_left _ _
    have hr₁ : r ≤ δ₁ := (min_le_right _ _).trans (min_le_left _ _)
    have hr₂ : r ≤ δ₂ := (min_le_right _ _).trans (min_le_right _ _)
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hm := hmax.eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ)] with n hnR hnnear hnmax hnsqrt hn
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let Bad := {w | ¬ (m.estimate n w ∈ D ∧ IsMaxOn (sampleLogLikelihood sample ℓ n w) D (m.estimate n w))}
    let F := {w | ¬ ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ₂ →
      Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
        (ε/2)*(1+‖Real.sqrt (n : ℝ) • h‖^2)}
    have hsub : {w | t ≤ ‖(A n w (m.estimate n w) - q n w (b n w)) - 0‖} ⊆ ((B ∪ C) ∪ Bad) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : m.estimate n w ∈ D ∧ IsMaxOn (sampleLogLikelihood sample ℓ n w) D (m.estimate n w) :=
        not_not.mp fun h ↦ hbad (Or.inl (Or.inr h))
      have hstochw : ∀ h : EuclideanSpace ℝ (Fin d), ‖h‖ ≤ δ₂ →
          Real.sqrt (n : ℝ) * |empiricalProcess sample (shellResidual ℓ score p.truth) n h w| ≤
          (ε/2)*(1+‖Real.sqrt (n : ℝ) • h‖^2) := not_not.mp fun h ↦ hbad (Or.inr h)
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
      have han : ‖m.estimate n w - p.truth‖ < r := by simpa [dist_eq_norm] using ha
      have hbn : ‖θb - p.truth‖ < r := by simpa [dist_eq_norm] using hθb
      have haexp := H.relative_expansion sample hn w (m.estimate n w) he2.le
        (hstochw _ (han.le.trans hr₂)) (hmean _ (han.le.trans hrH) (han.trans_le hr₁))
      have hbexp := H.relative_expansion sample hn w θb he2.le
        (hstochw _ (hbn.le.trans hr₂)) (hmean _ (hbn.le.trans hrH) (hbn.trans_le hr₁))
      rw [show 2*(ε/2) = ε by ring] at haexp hbexp
      change |A n w (m.estimate n w) - q n w (a n w)| ≤ ε*(1+‖a n w‖^2) at haexp
      dsimp only at hbexp
      rw [hbscale] at hbexp
      change |A n w θb - q n w (b n w)| ≤ ε*(1+‖b n w‖^2) at hbexp
      have hgap : (k/2)*‖a n w-b n w‖^2 ≤ q n w (a n w)-q n w (b n w) :=
        hgrowth k hpos n w hn hmaxw.1
      have hAa : A n w (m.estimate n w) ≤ A n w θb := by
        have hh := hmaxw.2 (htrial n w hn (H.ball_subset θb'.property))
        change sampleLogLikelihood sample ℓ n w θb ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w) at hh
        dsimp [A]
        linarith
      have hclose := hcmp _ _ _ _ _ _ hb.le hgap
        (haexp.trans (mul_le_mul_of_nonneg_right heps (by positivity)))
        (hbexp.trans (mul_le_mul_of_nonneg_right heps (by positivity))) hAa
      have hnorm : ‖a n w‖ ≤ R+1 := by
        have hh := norm_add_le (a n w-b n w) (b n w)
        rw [sub_add_cancel] at hh
        linarith
      have hsmall : ε*(1+(R+1)^2) < t := by
        have hh := (le_div_iff₀ (show 0 < 2*(1+(R+1)^2) by positivity)).mp (min_le_right e (t/(2*(1+(R+1)^2))))
        change ε * _ ≤ _ at hh
        nlinarith
      have hsa := (mul_le_mul_of_nonneg_left (add_le_add_right (pow_le_pow_left₀ (norm_nonneg _) hnorm 2) 1) hε.le).trans_lt hsmall
      have hsb := (mul_le_mul_of_nonneg_left (add_le_add_right (pow_le_pow_left₀ (norm_nonneg _) (show ‖b n w‖ ≤ R+1 by linarith) 2) 1) hε.le).trans_lt hsmall
      have hnon : 0 ≤ q n w (a n w)-q n w (b n w) := (by positivity : 0 ≤ (k/2)*‖a n w-b n w‖^2).trans hgap
      change t ≤ ‖A n w (m.estimate n w) - q n w (b n w) - 0‖ at hw
      rw [sub_zero, Real.norm_eq_abs] at hw
      exact (not_lt_of_ge hw) (abs_lt.mpr ⟨by linarith [(abs_le.mp haexp).1], by linarith [(abs_le.mp hbexp).2]⟩)
    calc
      _ ≤ P (((B ∪ C) ∪ Bad) ∪ F) := measure_mono hsub
      _ ≤ P (B ∪ C ∪ Bad) + P F := measure_union_le _ _
      _ ≤ P (B ∪ C) + P Bad + P F := by
        gcongr
        exact measure_union_le _ _
      _ ≤ P B + P C + P Bad + P F := by
        gcongr
        exact measure_union_le _ _
      _ < η := by
        have h := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnR hnnear) hnmax) (hstoch n hn)
        have he : η/4 + η/4 + η/4 + η/4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η+η+η+η = η*4 by ring, mul_assoc,
            ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact h.trans_le he.le
  exact hlin

end Asymptotics.Chaining
end
