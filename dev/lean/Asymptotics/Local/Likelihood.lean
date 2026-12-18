module

public import Asymptotics.Local.Uniform
public import Asymptotics.Wald.Consistency
public import Asymptotics.Basic.Limit
public import Mathlib.Analysis.Calculus.MeanValue
public import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # Local score expansion for consistent interior maximizers -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- Local derivative data on a closed ball around the truth. The gradient is
represented using the real inner product. The information identity for the
expected Hessian is a separate hypothesis in the limit theorem. -/
structure LocalLikelihood (parameter : InteriorPoint E)
    (logDensity : X → E → ℝ) (gradient : X → E → E)
    (hessian : X → E → E →L[ℝ] E) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall parameter.truth radius ⊆ parameter.domain
  deriv_log : ∀ x θ, θ ∈ Metric.closedBall parameter.truth radius →
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x θ)) θ
  deriv_gradient : ∀ x θ, θ ∈ Metric.closedBall parameter.truth radius →
    HasFDerivAt (gradient x) (hessian x θ) θ
  continuous_hessian : ∀ x, ContinuousOn (hessian x) (Metric.closedBall parameter.truth radius)
  measurable_hessian : ∀ θ ∈ Metric.closedBall parameter.truth radius,
    Measurable (fun x ↦ hessian x θ)
  envelope : X → ℝ
  integrable_envelope : Integrable envelope ν
  bound : ∀ x θ, θ ∈ Metric.closedBall parameter.truth radius → ‖hessian x θ‖ ≤ envelope x

omit [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] [IsProbabilityMeasure P] in
private theorem score_zero {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) {n : ℕ} {ω : Ω} {θ : E}
    (hθ : θ ∈ Metric.closedBall p.truth h.radius)
    (hmax : IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain θ) :
    ∑ i ∈ Finset.range n, g (sample.obs i ω) θ = 0 := by
  have hd : HasFDerivAt (sampleLogLikelihood sample ℓ n ω)
      (innerSL ℝ (∑ i ∈ Finset.range n, g (sample.obs i ω) θ)) θ := by
    rw [map_sum]
    exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ hθ
  have hz := (hmax.isLocalMax (p.isOpen_domain.mem_nhds (h.ball_subset hθ))).hasFDerivAt_eq_zero hd
  have he := congrArg (fun f : E →L[ℝ] ℝ ↦ f (∑ i ∈ Finset.range n, g (sample.obs i ω) θ)) hz
  exact inner_self_eq_zero.mp he

/-- The local score expansion for a consistent sequence whose root-`n` score
at the estimate is `o_P(1)`, provided the expected Hessian is the negative
information and the linear term has a limit law. Exact interior maximizers
(`LocalLikelihood.mle_limit`) and near-maximizers (`NearLocal.efficient_near`)
are the two uses. -/
theorem LocalLikelihood.mle_limit_of_small_score {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E) (J : E ≃L[ℝ] E)
    (hmean : (∫ x, H x p.truth ∂ν) = -(J : E →L[ℝ] E))
    (hcons : Consistent P m.estimate p.truth)
    (hfitScore : TendstoInMeasure P
      (fun n ω ↦ normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω)
      atTop (fun _ ↦ 0))
    (hCLT : TendstoInDistribution
      (fun n ω ↦ J.symm (normalizedScore sample (fun x ↦ g x p.truth) n ω))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      J.symm (normalizedScore sample (fun x ↦ g x p.truth) n ω)) atTop (fun _ ↦ 0) ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q := by
  let K := Metric.closedBall p.truth h.radius
  let : CompactSpace K := isCompact_iff_compactSpace.mp (isCompact_closedBall _ _)
  let : Nonempty K := ⟨⟨p.truth, Metric.mem_closedBall_self h.radius_pos.le⟩⟩
  let j : E →L[ℝ] E := J
  let L : E →L[ℝ] E := J.symm
  let b (n : ℕ) (ω : Ω) := J.symm (normalizedScore sample (fun x ↦ g x p.truth) n ω)
  let a := rootNError m.estimate p.truth
  let f (x : X) (θ : K) := H x θ
  let M (θ : K) := ∫ x, f x θ ∂ν
  let B (n : ℕ) (ω : Ω) (θ : E) := (n : ℝ)⁻¹ •
    ∑ i ∈ Finset.range n, H (sample.obs i ω) θ
  have hfc : ∀ x, Continuous (f x) := fun x ↦ (h.continuous_hessian x).domRestrict
  have hfm : ∀ θ, Measurable (fun x ↦ f x θ) := fun θ ↦ h.measurable_hessian _ θ.prop
  have hMc : Continuous M := continuous_of_dominated (bound := h.envelope)
    (fun θ ↦ (hfm θ).aestronglyMeasurable)
    (fun θ ↦ ae_of_all _ fun x ↦ h.bound x θ θ.prop)
    h.integrable_envelope (ae_of_all _ hfc)
  have huniform := sample.uniform_strong_law hfc hfm h.integrable_envelope
    (fun x θ ↦ h.bound x θ θ.prop)
  have hbadUniform (c : ℝ) (hc : 0 < c) :
      Tendsto (fun n ↦ P {ω | ¬ ∀ θ : K, ‖B n ω θ - M θ‖ < c}) atTop (𝓝 0) := by
    -- Use the norm of the continuous-map-valued difference. Its strict
    -- sublevel event implies all the required pointwise inequalities.
    let v (x : X) : C(K, E →L[ℝ] E) := ⟨f x, hfc x⟩
    let w : C(K, E →L[ℝ] E) := ⟨M, hMc⟩
    let D (n : ℕ) (ω : Ω) := (n : ℝ)⁻¹ •
      (∑ i ∈ Finset.range n, v (sample.obs i ω)) - w
    let G (n : ℕ) := {ω | ‖D n ω‖ < c}
    have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr hfm
    have hd (n : ℕ) : AEMeasurable (D n) P :=
      ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
        (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹).sub_const w
    have heval (n : ℕ) (ω : Ω) (θ : K) : D n ω θ = B n ω θ - M θ := by
      let ev : C(K, E →L[ℝ] E) →L[ℝ] (E →L[ℝ] E) := ContinuousMap.evalCLM ℝ θ
      change ev (D n ω) = _
      simp only [D, B, map_sub, map_smul, map_sum]
      rfl
    have hG (n : ℕ) : NullMeasurableSet (G n) P :=
      nullMeasurableSet_lt (hd n).norm aemeasurable_const
    have hev : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
      filter_upwards [huniform] with ω hω
      filter_upwards [hω (c / 2) (by positivity)] with n hn
      exact ((ContinuousMap.norm_le _ (by positivity : 0 ≤ c / 2)).mpr
        (fun θ ↦ by rw [heval]; exact (hn θ).le)).trans_lt (by linarith)
    have hb := tendsto_measure_compl_of_ae_eventually (P := P)
      (G := fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
      (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
        have heq : ∀ᵐ ω ∂P, ∀ n, (ω ∈ toMeasurable P (G n)ᶜ) ↔ ω ∈ (G n)ᶜ :=
          ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq
        filter_upwards [hev, heq] with ω hh he
        filter_upwards [hh] with n hn
        exact fun hbad ↦ (he n).mp hbad hn)
    change Tendsto (fun n ↦ P (toMeasurable P (G n)ᶜ)ᶜᶜ) atTop (𝓝 0) at hb
    simp only [compl_compl, measure_toMeasurable] at hb
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hb
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hω hg
    exact hω fun θ ↦ by
      rw [← heval]
      exact (ContinuousMap.norm_coe_le_norm _ θ).trans_lt hg
  have hres (c : ℝ) (hc : 0 < c) : ∃ r > (0 : ℝ), r ≤ h.radius ∧
      ∀ (n : ℕ), 0 < n → ∀ ω, dist (m.estimate n ω) p.truth < r →
      (∀ θ : K, ‖B n ω θ - M θ‖ < c / 2) →
      ‖a n ω - b n ω‖ ≤ ‖L‖ * c * ‖a n ω‖ +
        ‖L‖ * ‖normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω‖ := by
    let t : K := ⟨p.truth, Metric.mem_closedBall_self h.radius_pos.le⟩
    have ht : M t = -j := hmean
    obtain ⟨r, hr, hr'⟩ := Metric.continuousAt_iff.mp (hMc.continuousAt (x := t)) (c / 2)
      (by positivity)
    refine ⟨min r h.radius, lt_min hr h.radius_pos, min_le_right _ _, ?_⟩
    intro n hn ω hnear hu
    let y := m.estimate n ω
    let s := Metric.ball p.truth (min r h.radius)
    have hsub : s ⊆ K := fun z hz ↦ Metric.mem_closedBall.mpr
      ((Metric.mem_ball.mp hz).le.trans (min_le_right _ _))
    have hder (z : E) (hz : z ∈ s) :
        HasFDerivWithinAt
          (fun z ↦ (n : ℝ)⁻¹ • (∑ i ∈ Finset.range n, g (sample.obs i ω) z) + j z)
          (B n ω z + j) s z :=
      (((HasFDerivAt.fun_sum (u := Finset.range n) fun i _ ↦
        h.deriv_gradient (sample.obs i ω) z (hsub hz)).const_smul (n : ℝ)⁻¹).add
        j.hasFDerivAt).hasFDerivWithinAt
    have hbound (z : E) (hz : z ∈ s) : ‖B n ω z + j‖ ≤ c := by
      let z' : K := ⟨z, hsub hz⟩
      have hm : ‖M z' + j‖ < c / 2 := by
        have hm := hr' (show dist z' t < r from (Metric.mem_ball.mp hz).trans_le (min_le_left _ _))
        simpa [dist_eq_norm, ht, sub_neg_eq_add] using hm
      have hadd : B n ω z + j = (B n ω z - M z') + (M z' + j) := by abel
      rw [hadd]
      exact (norm_add_le _ _).trans (by linarith [hu z'])
    have hmv := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hder hbound
      (convex_ball _ _) (Metric.mem_ball_self (lt_min hr h.radius_pos)) (show y ∈ s from hnear)
    have hj : j (y - p.truth) = j y - j p.truth := map_sub _ _ _
    have hmv' : ‖j (y - p.truth) - (n : ℝ)⁻¹ •
        (∑ i ∈ Finset.range n, g (sample.obs i ω) p.truth) +
        (n : ℝ)⁻¹ • (∑ i ∈ Finset.range n, g (sample.obs i ω) y)‖ ≤ c * ‖y - p.truth‖ := by
      rw [hj]
      convert hmv using 1
      abel_nf
    have hscale : Real.sqrt (n : ℝ) * (n : ℝ)⁻¹ = (Real.sqrt (n : ℝ))⁻¹ := by
      have hn' : (0 : ℝ) < n := by exact_mod_cast hn
      have hs := Real.sq_sqrt hn'.le
      have hpos := Real.sqrt_pos.mpr hn'
      field_simp
      nlinarith
    have heq : a n ω - b n ω = Real.sqrt (n : ℝ) •
        L (j (y - p.truth) - (n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, g (sample.obs i ω) p.truth) := by
      rw [map_sub, map_smul, smul_sub, smul_smul, hscale]
      change _ = Real.sqrt (n : ℝ) • J.symm (J (y - p.truth)) - _
      rw [J.symm_apply_apply]
      simp [a, b, L, rootNError, normalizedScore, y, map_smul]
    let u := normalizedScore sample (fun x ↦ g x y) n ω
    have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
    have hbound' : ‖a n ω - b n ω + L u‖ ≤ ‖L‖ * c * ‖a n ω‖ := by
      have heq' : a n ω - b n ω + L u = Real.sqrt (n:ℝ) •
          L (j (y-p.truth) - (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n, g (sample.obs i ω) p.truth) +
          (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n, g (sample.obs i ω) y)) := by
        rw [heq,map_add,smul_add,map_smul,smul_smul,hscale]
        simp [u,normalizedScore,map_smul]
      rw [heq', norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
      calc
        _ ≤ Real.sqrt (n : ℝ) * (‖L‖ * (c * ‖y - p.truth‖)) :=
          mul_le_mul_of_nonneg_left ((L.le_opNorm _).trans
            (mul_le_mul_of_nonneg_left hmv' (norm_nonneg _))) (Real.sqrt_nonneg _)
        _ = ‖L‖ * c * ‖a n ω‖ := by
          simp [a, rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _), y]
          ring
    have ht := norm_sub_le (a n ω - b n ω + L u) (L u)
    rw [add_sub_cancel_right] at ht
    exact ht.trans (add_le_add hbound' (L.le_opNorm u))
  have hlinear : TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_order.2
    refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
    intro η hη
    have hη' : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨R, hR, ht⟩ := exists_eventually_norm_tail hCLT hη'
    let F : Set E := {z | R ≤ ‖z‖}
    let c := min 1 ε / (16 * (‖L‖ + 1) * (R + 1))
    let δ := min 1 ε / (16 * (‖L‖+1))
    have hc : 0 < c := by dsimp [c]; positivity
    have hδ : 0 < δ := by dsimp [δ]; positivity
    have hcoef : ‖L‖ * c ≤ 1 / 4 := by
      have hden : 0 < 16 * (‖L‖ + 1) * (R + 1) := by positivity
      dsimp [c]
      rw [← mul_div_assoc, div_le_iff₀ hden]
      have h₁ := mul_le_mul_of_nonneg_left (min_le_left (1 : ℝ) ε) (norm_nonneg L)
      have h₂ : 0 ≤ ‖L‖ * R := mul_nonneg (norm_nonneg _) hR
      nlinarith
    have hsmall : ‖L‖ * c * (2 * (R+1)) ≤ ε/4 := by
      have hden : 0 < 16 * (‖L‖ + 1) * (R + 1) := by positivity
      dsimp [c]
      rw [← mul_div_assoc, div_mul_eq_mul_div, div_le_iff₀ hden]
      have h₁ := mul_le_mul_of_nonneg_left (min_le_right (1 : ℝ) ε)
        (mul_nonneg (norm_nonneg L) (by positivity : 0 ≤ 2*(R+1)))
      have h₂ : 0 ≤ ε * ‖L‖ * R := by positivity
      have h₃ : 0 ≤ ε * ‖L‖ := by positivity
      have h₄ : 0 ≤ ε * R := by positivity
      nlinarith
    have hδsmall : ‖L‖ * δ ≤ ε/4 := by
      dsimp [δ]
      rw [← mul_div_assoc,div_le_iff₀ (by positivity : 0 < 16*(‖L‖+1))]
      have hh := mul_le_mul_of_nonneg_left (min_le_right (1:ℝ) ε) (norm_nonneg L)
      nlinarith only [hh,mul_nonneg hε.le (norm_nonneg L),hε]
    have hδone : ‖L‖ * δ ≤ 1 := by
      dsimp [δ]
      rw [← mul_div_assoc,div_le_iff₀ (by positivity : 0 < 16*(‖L‖+1))]
      have hh := mul_le_mul_of_nonneg_left (min_le_left (1:ℝ) ε) (norm_nonneg L)
      nlinarith only [hh,norm_nonneg L]
    obtain ⟨r, hr, _, hres'⟩ := hres c hc
    have hnear := ((tendstoInMeasure_iff_dist.mp hcons) r hr).eventually (Iio_mem_nhds hη')
    have hu := (hbadUniform (c / 2) (by positivity)).eventually (Iio_mem_nhds hη')
    have hm := ((tendstoInMeasure_iff_norm.mp hfitScore) δ hδ).eventually (Iio_mem_nhds hη')
    filter_upwards [ht, hnear, hu, hm, eventually_gt_atTop 0] with n hb hn hu hm hnpos
    let G := {ω | r ≤ dist (m.estimate n ω) p.truth} ∪
      {ω | ¬ ∀ θ : K, ‖B n ω θ - M θ‖ < c / 2}
    let A := {ω | δ ≤ ‖normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω - 0‖}
    have hsub : {ω | ε ≤ ‖(a n ω - b n ω) - 0‖} ⊆ (b n ⁻¹' F ∪ G) ∪ A := by
      intro ω hω
      by_contra hb'
      simp only [mem_union, mem_preimage, F, G, A, mem_ofPred_eq, not_or, not_le, not_not] at hb'
      obtain ⟨⟨hb', hn', hu'⟩, hm'⟩ := hb'
      have he := hres' n hnpos ω hn' hu'
      have hfit : ‖normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω‖ ≤ δ := by simpa using hm'.le
      have hfit' := mul_le_mul_of_nonneg_left hfit (norm_nonneg L)
      have hh := hfit'.trans hδone
      have hh' := hfit'.trans hδsmall
      have ht := norm_add_le (a n ω - b n ω) (b n ω)
      rw [sub_add_cancel] at ht
      have habs := mul_le_mul_of_nonneg_right hcoef (norm_nonneg (a n ω))
      have haz : ‖a n ω‖ ≤ 2*(R+1) := by linarith
      have hl := mul_le_mul_of_nonneg_left haz (show 0 ≤ ‖L‖*c by positivity)
      have hfin : ‖a n ω - b n ω‖ < ε := by linarith only [he,hl,hsmall,hh',hε]
      exact (not_le_of_gt hfin) (by simpa using hω)
    calc
      _ ≤ P ((b n ⁻¹' F ∪ G) ∪ A) := measure_mono hsub
      _ ≤ P (b n ⁻¹' F) + (P {ω | r ≤ dist (m.estimate n ω) p.truth} +
          P {ω | ¬ ∀ θ : K, ‖B n ω θ - M θ‖ < c / 2}) + P A :=
        (measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_right (measure_union_le _ _) _)) _)
      _ < η := by
        have hh := ENNReal.add_lt_add (ENNReal.add_lt_add hb (ENNReal.add_lt_add hn hu)) hm
        have hadd : η / 4 + (η / 4 + η / 4) + η / 4 = η := by
          simp only [div_eq_mul_inv, ← add_mul]
          rw [show η + (η + η) + η = η * 4 by ring, mul_assoc]
          rw [ENNReal.mul_inv_cancel (by norm_num) (by simp), mul_one]
        exact hh.trans_le hadd.le
  refine ⟨hlinear, ?_⟩
  have ha (n : ℕ) : Measurable (a n) :=
    ((m.measurable_estimate n).sub_const _).const_smul _
  exact limit_of_sub_tendstoInMeasure hCLT (fun n ↦ (ha n).aemeasurable) hlinear

omit [FiniteDimensional ℝ E] [BorelSpace E] [IsProbabilityMeasure P] in
/-- A consistent sequence that is an exact maximizer with probability tending
to one has zero score at the estimate with probability tending to one. -/
theorem LocalLikelihood.normalized_fit_score_small_of_max {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω E) (hcons : Consistent P m.estimate p.truth)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hn := (tendstoInMeasure_iff_dist.mp hcons) h.radius h.radius_pos
  have ht : Tendsto (fun n ↦ P {ω | h.radius ≤ dist (m.estimate n ω) p.truth} +
      P {ω | ¬ IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω)})
      atTop (𝓝 0) := by simpa using hn.add hmax
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := {ω | h.radius ≤ dist (m.estimate n ω) p.truth} ∪
    {ω | ¬ IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω)}) ?_).trans
    (measure_union_le _ _)
  intro ω hω
  by_contra hbad
  rw [mem_union, not_or] at hbad
  have hclose : dist (m.estimate n ω) p.truth < h.radius := lt_of_not_ge hbad.1
  have hmaxω : IsMaxOn (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω) :=
    not_not.mp hbad.2
  have hz := score_zero h sample (Metric.mem_closedBall.mpr hclose.le) hmaxω
  have hω' : ε ≤ ‖normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω - 0‖ := hω
  simp only [normalizedScore, hz, smul_zero, sub_zero, norm_zero] at hω'
  linarith

/-- A consistent maximizing sequence has the inverse-information expansion,
provided the expected Hessian is the negative information and the linear
term has a limit law. The Hessian need only satisfy the local assumptions. -/
theorem LocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E) (J : E ≃L[ℝ] E)
    (hmean : (∫ x, H x p.truth ∂ν) = -(J : E →L[ℝ] E))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω)})
      atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun n ω ↦ J.symm (normalizedScore sample (fun x ↦ g x p.truth) n ω))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      J.symm (normalizedScore sample (fun x ↦ g x p.truth) n ω)) atTop (fun _ ↦ 0) ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q :=
  h.mle_limit_of_small_score sample m J hmean hcons
    (h.normalized_fit_score_small_of_max sample m hcons hmax) hCLT

/-- A consistency argument (typically Wald's) supplies the global part of
the route. The remaining fields describe the local derivatives and score limit.
The score agrees with the gradient at the truth. -/
structure WaldLocalLikelihood {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] (sample : IIDSample P ν)
    (parameter : InteriorPoint E) (logDensity : X → E → ℝ) (score : X → E)
    (information : E ≃L[ℝ] E) (limit : Ω' → E) where
  consistent : ∀ m : EstimatorSequence Ω E,
    MaximizesInProbability sample logDensity parameter.domain m →
    Consistent P m.estimate parameter.truth
  gradient : X → E → E
  hessian : X → E → E →L[ℝ] E
  score_eq : (fun x ↦ gradient x parameter.truth) = score
  localLikelihood : LocalLikelihood (ν := ν) parameter logDensity gradient hessian
  mean_hessian : (∫ x, hessian x parameter.truth ∂ν) = -(information : E →L[ℝ] E)
  score_limit : TendstoInDistribution
    (fun n ω ↦ information.symm (normalizedScore sample score n ω))
    atTop limit (fun _ ↦ P) Q

/-- Apply consistency and the local score expansion to any measurable
maximizing sequence. -/
theorem WaldLocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {limit : Ω' → E}
    {sample : IIDSample P ν} {parameter : InteriorPoint E} {logDensity : X → E → ℝ}
    {score : X → E} {information : E ≃L[ℝ] E}
    (H : WaldLocalLikelihood (Q := Q) sample parameter logDensity score information limit)
    (m : EstimatorSequence Ω E)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
      information.symm (normalizedScore sample score n ω))
      atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate parameter.truth ∧
    TendstoInDistribution (rootNError m.estimate parameter.truth) atTop limit (fun _ ↦ P) Q := by
  have hcons := H.consistent m hmax
  obtain ⟨he, hl⟩ := H.localLikelihood.mle_limit sample m information H.mean_hessian hcons
    hmax.tendsto_failure_isMaxOn
    (by rw [H.score_eq]; exact H.score_limit)
  rw [H.score_eq] at he
  exact ⟨he, hcons, hl⟩

end Asymptotics

end
