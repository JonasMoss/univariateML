module

public import Asymptotics.Inference.Wilks
public import Asymptotics.Inference.Observed
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Filter Topology MeasureTheory Set ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics

/-- Two applications of the mean-value bound, with zero first derivative
at the fitted point. No second-order remainder assumption is needed. -/
theorem quadratic_error_of_second_derivative {f g h : ℝ → ℝ} {q c : ℝ}
    (h₁ : ∀ t ∈ Icc (0 : ℝ) 1, HasDerivAt f (g t) t)
    (h₂ : ∀ t ∈ Icc (0 : ℝ) 1, HasDerivAt g (h t) t)
    (hbound : ∀ t ∈ Icc (0 : ℝ) 1, ‖h t + q‖ ≤ c)
    (hc : 0 ≤ c) (hzero : g 0 = 0) :
    ‖f 1 - f 0 + q / 2‖ ≤ c := by
  have hd (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      HasDerivWithinAt (fun t ↦ g t + t * q) (h t + q) (Icc 0 1) t := by
    have hh := ((h₂ t ht).add ((hasDerivAt_id t).mul_const q)).hasDerivWithinAt (s := Icc 0 1)
    convert hh using 1
    · rfl
    · simp
  have hb (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : ‖g t + t * q‖ ≤ c := by
    have hh := norm_image_sub_le_of_norm_deriv_le_segment' hd
      (fun x hx ↦ hbound x (Ico_subset_Icc_self hx)) t ht
    simp only [zero_mul, add_zero, hzero, sub_zero] at hh
    exact hh.trans (mul_le_of_le_one_right hc ht.2)
  have hf (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      HasDerivWithinAt (fun t ↦ f t + t ^ 2 * q / 2) (g t + t * q) (Icc 0 1) t := by
    have hh := (h₁ t ht).add ((((hasDerivAt_id t).pow 2).mul_const q).div_const 2)
    convert hh.hasDerivWithinAt using 1
    · rfl
    · simp
      ring
  have hh := norm_image_sub_le_of_norm_deriv_le_segment_01' hf
    (fun t ht ↦ hb t (Ico_subset_Icc_self ht))
  have he : f 1 + 1 ^ 2 * q / 2 - (f 0 + 0 ^ 2 * q / 2) = f 1 - f 0 + q / 2 := by ring
  rw [← he]
  exact hh

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- Deterministic LR approximation for a local maximizer, uniform in the
sample, under an operator-norm error bound on the segment to the truth. -/
theorem LocalLikelihood.lr_error_bound
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) {y : E}
    (hy : y ∈ Metric.closedBall p.truth h.radius)
    (hmax : IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain y)
    (J : E →L[ℝ] E) {c : ℝ} (hc : 0 ≤ c)
    (hH : ∀ t ∈ Icc (0 : ℝ) 1,
      ‖empiricalMean sample (fun x ↦ H x (y + t • (p.truth - y))) n ω + J‖ ≤ c) :
    |2 * (sampleLogLikelihood sample ℓ n ω y - sampleLogLikelihood sample ℓ n ω p.truth) -
      ⟪J (Real.sqrt (n : ℝ) • (y - p.truth)), Real.sqrt (n : ℝ) • (y - p.truth)⟫| ≤
      2 * c * ‖Real.sqrt (n : ℝ) • (y - p.truth)‖ ^ 2 := by
  let v := p.truth - y
  let a (t : ℝ) := y + t • v
  let L (z : E) := sampleLogLikelihood sample ℓ n ω z
  let G (z : E) := ∑ i ∈ Finset.range n, g (sample.obs i ω) z
  let B (z : E) := ∑ i ∈ Finset.range n, H (sample.obs i ω) z
  have hmem (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : a t ∈ Metric.closedBall p.truth h.radius := by
    have he : a t = (1-t) • y + t • p.truth := by
      dsimp [a, v]
      module
    rw [he]
    exact convex_closedBall p.truth h.radius hy (Metric.mem_closedBall_self h.radius_pos.le)
      (sub_nonneg.mpr ht.2) ht.1 (sub_add_cancel 1 t)
  have hD (z : E) (hz : z ∈ Metric.closedBall p.truth h.radius) :
      HasFDerivAt L (innerSL ℝ (G z)) z := by
    rw [show G z = ∑ i ∈ Finset.range n, g (sample.obs i ω) z from rfl, map_sum]
    exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ hz
  have hG (z : E) (hz : z ∈ Metric.closedBall p.truth h.radius) :
      HasFDerivAt G (B z) z :=
    HasFDerivAt.fun_sum fun i _ ↦ h.deriv_gradient _ _ hz
  have hzero : G y = 0 := by
    have hz := (hmax.isLocalMax (p.isOpen_domain.mem_nhds
      (h.ball_subset hy))).hasFDerivAt_eq_zero (hD y hy)
    have he := congrArg (fun f : E →L[ℝ] ℝ ↦ f (G y)) hz
    exact inner_self_eq_zero.mp he
  have ha (t : ℝ) : HasDerivAt a v t := by
    simpa [a] using ((hasDerivAt_id t).smul_const v).const_add y
  let f (t : ℝ) := L (a t)
  let s (t : ℝ) := ⟪G (a t), v⟫
  let b (t : ℝ) := ⟪B (a t) v, v⟫
  have hf (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt f (s t) t :=
    (hD (a t) (hmem t ht)).comp_hasDerivAt t (ha t)
  have hs (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt s (b t) t := by
    have hh := (hG (a t) (hmem t ht)).comp_hasDerivAt t (ha t)
    simpa [s, b] using hh.inner ℝ (hasDerivAt_const t v)
  have hb (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      ‖b t + (n : ℝ) * ⟪J v, v⟫‖ ≤ (n : ℝ) * c * ‖v‖ ^ 2 := by
    have hn' : (0 : ℝ) < n := by exact_mod_cast hn
    have he : B (a t) + (n : ℝ) • J =
        (n : ℝ) • (empiricalMean sample (fun x ↦ H x (a t)) n ω + J) := by
      simp [B, empiricalMean, smul_add, smul_smul, hn'.ne']
    have hh := hH t ht
    change ‖empiricalMean sample (fun x ↦ H x (a t)) n ω + J‖ ≤ c at hh
    have hnorm : ‖B (a t) + (n : ℝ) • J‖ ≤ (n : ℝ) * c := by
      rw [he, norm_smul, Real.norm_of_nonneg hn'.le]
      gcongr
    calc
      _ = ‖⟪(B (a t) + (n : ℝ) • J) v, v⟫‖ := by simp [b, inner_add_left, real_inner_smul_left]
      _ ≤ ‖(B (a t) + (n : ℝ) • J) v‖ * ‖v‖ := norm_inner_le_norm _ _
      _ ≤ (n : ℝ) * c * ‖v‖ ^ 2 := by
        have hnorm' := (B (a t) + (n : ℝ) • J).le_opNorm v
        calc
          _ ≤ ((n : ℝ) * c * ‖v‖) * ‖v‖ :=
            mul_le_mul_of_nonneg_right
              (hnorm'.trans (mul_le_mul_of_nonneg_right hnorm (norm_nonneg _))) (norm_nonneg _)
          _ = _ := by ring
  have hz : s 0 = 0 := by simp [s, a, hzero]
  have herr := quadratic_error_of_second_derivative hf hs hb (by positivity) hz
  have ha0 : a 0 = y := by simp [a]
  have ha1 : a 1 = p.truth := by simp [a, v]
  change ‖L (a 1) - L (a 0) + (n : ℝ) * ⟪J v, v⟫ / 2‖ ≤ _ at herr
  rw [ha0, ha1, Real.norm_eq_abs] at herr
  have hneg : y - p.truth = -v := by simp [v]
  rw [hneg, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _), mul_pow,
    Real.sq_sqrt (Nat.cast_nonneg _), norm_neg, map_smul, map_neg, real_inner_smul_left,
    real_inner_smul_right, inner_neg_left, inner_neg_right, neg_neg]
  have he : Real.sqrt (n : ℝ) * (Real.sqrt (n : ℝ) * ⟪J v, v⟫) =
      (n : ℝ) * ⟪J v, v⟫ := by
    rw [← mul_assoc, Real.mul_self_sqrt (Nat.cast_nonneg _)]
  rw [he]
  change |2 * (L y - L p.truth) - (n : ℝ) * ⟪J v, v⟫| ≤ _
  have he' : 2 * (L y - L p.truth) - (n : ℝ) * ⟪J v, v⟫ =
    -2 * (L p.truth - L y + (n : ℝ) * ⟪J v, v⟫ / 2) := by ring
  rw [he', abs_mul, show |(-2 : ℝ)| = 2 by norm_num]
  nlinarith


/-- The local Hessian route also identifies the optimized likelihood value,
with error vanishing in probability relative to the information quadratic
at the root-sample-size estimator. -/
theorem LocalLikelihood.lr_quadratic_error
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (htight : BoundedInProbability P (rootNError m.estimate p.truth))
    (J : E →L[ℝ] E) (hmean : (∫ x, H x p.truth ∂ν) = -J) :
    TendstoInMeasure P (fun n ω ↦
      2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth) -
      ⟪J (rootNError m.estimate p.truth n ω), rootNError m.estimate p.truth n ω⟫)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hquarter : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, htail⟩ := htight (η / 4) hquarter
  let c := ε / (4 * (R+1)^2)
  have hc : 0 < c := by dsimp [c]; positivity
  obtain ⟨r, hr, hrad, hu⟩ := h.uniform_hessian_near_truth sample J hmean hc
  rw [Consistent, tendstoInMeasure_iff_dist] at hcons
  have hmax' := hmax.tendsto_failure_isMaxOn
  filter_upwards [htail, (hu.eventually (Iio_mem_nhds hquarter)),
    ((hcons r hr).eventually (Iio_mem_nhds hquarter)),
    hmax'.eventually (Iio_mem_nhds hquarter), eventually_gt_atTop (0 : ℕ)] with n ht hh hm hf hn
  let A := {ω | R < ‖rootNError m.estimate p.truth n ω‖}
  let B := {ω | ∃ θ ∈ Metric.closedBall p.truth r,
      c ≤ ‖empiricalMean sample (fun x ↦ H x θ) n ω + J‖}
  let C := {ω | r ≤ dist (m.estimate n ω) p.truth}
  let D := {ω | ¬ IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω)}
  have hsub : {ω | ε ≤ ‖2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth) -
      ⟪J (rootNError m.estimate p.truth n ω), rootNError m.estimate p.truth n ω⟫ - 0‖}
      ⊆ A ∪ B ∪ C ∪ D := by
    intro ω hω
    by_contra hbad
    have hR' : ‖rootNError m.estimate p.truth n ω‖ ≤ R :=
      le_of_not_gt (fun h ↦ hbad (Or.inl (Or.inl (Or.inl h))))
    have hnear : dist (m.estimate n ω) p.truth < r :=
      lt_of_not_ge (fun h ↦ hbad (Or.inl (Or.inr h)))
    have hfit : IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω) :=
      not_not.mp (fun h ↦ hbad (Or.inr h))
    have hy : m.estimate n ω ∈ Metric.closedBall p.truth h.radius :=
      Metric.mem_closedBall.mpr (hnear.le.trans hrad)
    have hB (θ : E) (hθ : θ ∈ Metric.closedBall p.truth r) :
        ‖empiricalMean sample (fun x ↦ H x θ) n ω + J‖ ≤ c :=
      (lt_of_not_ge (fun h ↦ hbad (Or.inl (Or.inl (Or.inr ⟨θ, hθ, h⟩))))).le
    have hseg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
        m.estimate n ω + t • (p.truth - m.estimate n ω) ∈ Metric.closedBall p.truth r := by
      have he : m.estimate n ω + t • (p.truth - m.estimate n ω) =
          (1-t) • m.estimate n ω + t • p.truth := by module
      rw [he]
      exact convex_closedBall p.truth r (Metric.mem_closedBall.mpr hnear.le)
        (Metric.mem_closedBall_self hr.le) (sub_nonneg.mpr ht.2) ht.1 (sub_add_cancel 1 t)
    have herr := h.lr_error_bound sample hn ω hy hfit J hc.le
      (fun t ht ↦ hB _ (hseg t ht))
    change ε ≤ ‖2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth) -
      ⟪J (rootNError m.estimate p.truth n ω), rootNError m.estimate p.truth n ω⟫ - 0‖ at hω
    rw [sub_zero, Real.norm_eq_abs] at hω
    have hsmall : 2 * c * R ^ 2 < ε := by
      dsimp [c]
      have hden : 0 < 4 * (R+1)^2 := by positivity
      rw [show 2 * (ε / (4 * (R+1)^2)) * R^2 = (2 * ε * R^2) / (4 * (R+1)^2) by ring,
        div_lt_iff₀ hden]
      nlinarith [mul_nonneg hε.le hR, mul_nonneg hε.le (sq_nonneg R)]
    exact (not_lt_of_ge (hω.trans herr))
      ((mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hR' 2)
        (by positivity)).trans_lt hsmall)
  calc
    _ ≤ P (A ∪ B ∪ C ∪ D) := measure_mono hsub
    _ ≤ P A + P B + P C + P D :=
      (measure_union_le _ _).trans (add_le_add
        ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)
    _ < η := by
      have hsum : P A + P B + P C + P D < η / 4 + η / 4 + η / 4 + η / 4 :=
        ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add ht hh) hm) hf
      have he : η / 4 + η / 4 + η / 4 + η / 4 = η := by
        rw [← ENNReal.add_div, ← ENNReal.add_div, ← ENNReal.add_div,
          show η + η + η + η = η * 4 by ring]
        exact ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)
      exact he ▸ hsum


/-- The existing Wald-local hypothesis structure implies the likelihood
ratio limit in the same quadratic experiment, with its supplied limit law. -/
theorem WaldLocalLikelihood.wilks_quadratic
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {Z : Ω' → E} {sample : IIDSample P ν} {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {score : X → E} {J : E ≃L[ℝ] E}
    (H : WaldLocalLikelihood (Q := Q) sample p ℓ score J Z)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p.truth) P) :
    TendstoInDistribution (fun n ω ↦
      2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth))
      atTop (fun ω ↦ ⟪J (Z ω), Z ω⟫) (fun _ ↦ P) Q := by
  obtain ⟨_, hcons, hl⟩ := H.mle_limit m hmax
  have hc : Continuous (fun x : E ↦ ⟪J x, x⟫) := J.continuous.inner continuous_id
  apply limit_of_sub_tendstoInMeasure (hl.continuous_comp hc) (fun n ↦ (hmeas n).const_mul 2)
  exact H.localLikelihood.lr_quadratic_error sample m hcons hmax
    (boundedInProbability_of_limit hl) J H.mean_hessian

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- Pointwise Wilks from the local derivative route. The score moments,
expected Hessian identity and consistency are precisely the existing
Gaussian efficiency hypotheses. -/
theorem LocalLikelihood.wilks
    {sample : IIDSample P ν} {p : InteriorPoint V}
    {ℓ : X → V → ℝ} {g : X → V → V}
    {H : X → V → V →L[ℝ] V} (h : LocalLikelihood (ν := ν) p ℓ g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (hs : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x, H x p.truth ∂ν) = -op J)
    (m : EstimatorSequence Ω V) (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p.truth) P) :
    TendstoInDistribution (fun n ω ↦
      2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p.truth))
      atTop id (fun _ ↦ P) (chiSquareLaw d) := by
  have heff := (h.efficient (sample := sample) m hs.posDef hmean hs.measurable_score
    hs.square_integrable hs.centered hs.variance hcons hmax.tendsto_failure_isMaxOn).2
  have hl := heff.2
  have hc : Continuous (fun x : V ↦ ⟪op J x, x⟫) :=
    (op J).continuous.inner continuous_id
  have hlim := limit_of_sub_tendstoInMeasure (hl.continuous_comp hc)
    (fun n ↦ (hmeas n).const_mul 2)
    (h.lr_quadratic_error sample m hcons hmax (boundedInProbability_of_limit hl) (op J) hmean)
  refine ⟨hlim.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Function.comp_id, Measure.map_id, information_quadratic_law hs.posDef]
    using hlim.tendsto

end Asymptotics
end
