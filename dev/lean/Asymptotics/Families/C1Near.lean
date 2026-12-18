module

public import Asymptotics.Chaining.Local
public import Asymptotics.Families.FiniteNear
import all Asymptotics.Families.FiniteNear
public import Asymptotics.Convex.Quadratic
public import Asymptotics.Basic.Gaussian

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open Matrix

namespace Asymptotics.Chaining

variable {d : ℕ}


variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
  {p : InteriorPoint (EuclideanSpace ℝ (Fin d))} {ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ} {score : X → (EuclideanSpace ℝ (Fin d))} {J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))}

theorem C1LocalLikelihood.near_mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (H : C1LocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : FiniteNear.NearMaximizes sample ℓ p.domain m)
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
    have hm := (hmax (k*t^2/8) (by positivity)).eventually (Iio_mem_nhds hη')
    have hsqrt : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
      Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [htail, hnear, hm, hsqrt.eventually (eventually_gt_atTop (R/r)),
      eventually_gt_atTop (0 : ℕ)] with n hnR hnnear hnmax hnsqrt hn
    let B := {w | R ≤ ‖b n w‖}
    let C := {w | r ≤ dist (m.estimate n w) p.truth}
    let D := {w | ¬ (m.estimate n w ∈ p.domain ∧ ∀ θ ∈ p.domain,
      sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w)+k*t^2/8)}
    let F := {w | ¬ ∀ θ : K, dist θ t₀ < δ₂ →
      |empiricalProcess sample H.remainder n θ w| < ε}
    have hsub : {w | t ≤ ‖(a n w - b n w) - 0‖} ⊆ ((B ∪ C) ∪ D) ∪ F := by
      intro w hw
      by_contra hbad
      have hb : ‖b n w‖ < R := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have ha : dist (m.estimate n w) p.truth < r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
      have hmaxw : m.estimate n w ∈ p.domain ∧ ∀ θ ∈ p.domain,
          sampleLogLikelihood sample ℓ n w θ ≤ sampleLogLikelihood sample ℓ n w (m.estimate n w)+k*t^2/8 :=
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
      have hAa : A n w (m.estimate n w) ≤ A n w θb+k*t^2/8 := by
        have hh := hmaxw.2 θb (H.ball_subset θb'.property)
        dsimp [A]
        linarith
      exact (not_lt_of_ge (by simpa using hw)) (hcmp _ _ _ _ _ _ hb.le hgap haexp hbexp (by linarith))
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
theorem C1LocalLikelihood.efficient_near_mle_limit
    (H : C1LocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : FiniteNear.NearMaximizes sample ℓ p.domain m) :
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
  obtain ⟨he, hco, hl⟩ := H.near_mle_limit hd hd4 sample m hcons hmax hc
  exact ⟨by simpa only [hInv] using he, hco, moments.posDef, hl⟩

end Asymptotics.Chaining
end
