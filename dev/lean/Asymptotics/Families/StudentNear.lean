module

public import Asymptotics.Families.StudentHeavyReported
public import Mathlib.Analysis.Calculus.MeanValue
public import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # Local score expansion for consistent interior maximizers -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.StudentNear

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}


local notation "E" => EuclideanSpace ℝ (Fin 3)

/-- A global total-log-likelihood loss o_P(1), expressed through fixed
positive tolerance events; the fitted point must also lie in the domain. -/
def NearMaximizes (sample : IIDSample P ν) (ℓ : X → E → ℝ) (D : Set E)
    (m : EstimatorSequence Ω E) : Prop :=
  ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
    ∀ q ∈ D, sampleLogLikelihood sample ℓ n ω q ≤
      sampleLogLikelihood sample ℓ n ω (m.estimate n ω) + ε)}) atTop (𝓝 0)

/-- The empirical gradient at a near-maximizer is small after root-N
normalization, when the mean Hessian is bounded on a fixed neighborhood. -/
theorem normalized_fit_score_small {p : InteriorPoint E} {ℓ : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω E) (hcons : Consistent P m.estimate p.truth)
    (hfit : NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n ω ↦ normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω)
       atTop (fun _ ↦ 0) := by
  let K := Metric.closedBall p.truth h.radius
  let env := h.integrable_envelope.aemeasurable.mk h.envelope
  have hem : Measurable env := h.integrable_envelope.aemeasurable.measurable_mk
  have hei : Integrable env ν := h.integrable_envelope.congr h.integrable_envelope.aemeasurable.ae_eq_mk
  have heq : ∀ᵐ x ∂ν, h.envelope x = env x := h.integrable_envelope.aemeasurable.ae_eq_mk
  let A : Set Ω := {ω | ∀ i, h.envelope (sample.obs i ω) = env (sample.obs i ω)}
  have hA : P Aᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have ht : ∀ᵐ x ∂(Measure.map (sample.obs i) P), h.envelope x = env x := by rw [sample.law i |>.map_eq]; exact heq
    exact ae_of_ae_map (sample.law i).aemeasurable ht
  let B (n : ℕ) (ω : Ω) (θ : E) := (n : ℝ)⁻¹ • ∑ i ∈ Finset.range n, H (sample.obs i ω) θ
  let C := 1+|∫ x, env x ∂ν|
  have hC : 0 < C := by dsimp [C]; positivity
  let G (n : ℕ) : Set Ω := {ω | empiricalMean sample env n ω < C}
  have hgood₀ : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact (nullMeasurableSet_lt
        ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hem.comp_aemeasurable
          (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹) aemeasurable_const)
    · filter_upwards [sample.empiricalMean_tendsto_ae hem hei] with ω hω
      exact hω.eventually_lt_const (by dsimp [C]; linarith [le_abs_self (∫ x,env x ∂ν)])
  have hgood : Tendsto (fun n ↦ P (G n ∩ A)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hgood₀
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact (measure_union_le _ _).trans_eq (by rw [hA,add_zero])
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let d := min (h.radius/4) (ε/(4*C))
  have hd : 0 < d := lt_min (by positivity [h.radius_pos]) (by positivity)
  have hdr : d ≤ h.radius/4 := min_le_left _ _
  have hdC : C*d ≤ ε/4 := by
    have hh := min_le_right (h.radius/4) (ε/(4*C))
    have he := (le_div_iff₀ (show 0 < 4*C by positivity)).mp hh
    change d*(4*C) ≤ ε at he
    linarith only [he]
  let δ := ε*d/4
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hn := ((tendstoInMeasure_iff_dist.mp hcons) (h.radius/2) (half_pos h.radius_pos))
  have hc := hfit δ hδ
  have hbad (n : ℕ) : {ω | ε ≤ ‖normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω - 0‖}
      ⊆ ({ω | h.radius/2 ≤ dist (m.estimate n ω) p.truth} ∪
        (G n ∩ A)ᶜ) ∪
        {ω | ¬ (m.estimate n ω ∈ p.domain ∧ ∀ q ∈ p.domain,
          sampleLogLikelihood sample ℓ n ω q ≤ sampleLogLikelihood sample ℓ n ω (m.estimate n ω)+δ)}
      ∨ n = 0 := by
    by_cases hn0 : n = 0
    · exact Or.inr hn0
    left
    intro ω hω
    by_contra hh
    simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at hh
    obtain ⟨⟨hclose,hbound⟩,hmax⟩ := hh
    have hevent : ω ∈ G n ∩ A := by simpa using hbound
    let y := m.estimate n ω
    let S (z : E) := ∑ i ∈ Finset.range n, g (sample.obs i ω) z
    let F := sampleLogLikelihood sample ℓ n ω
    have hnp : 0 < (n:ℝ) := by exact_mod_cast Nat.pos_of_ne_zero hn0
    have hsq : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr hnp
    have hsq1 : 1 ≤ Real.sqrt (n:ℝ) := by
      rw [← Real.sqrt_one]
      exact Real.sqrt_le_sqrt (by exact_mod_cast Nat.one_le_iff_ne_zero.mpr hn0)
    let t := d/Real.sqrt (n:ℝ)
    have ht : 0 < t := div_pos hd hsq
    have ht' : t ≤ d := (div_le_iff₀ hsq).2 (by nlinarith)
    let L := Metric.closedBall y t
    have hLK : L ⊆ K := by
      intro z hz
      apply Metric.mem_closedBall.mpr
      have hz' := Metric.mem_closedBall.mp hz
      have hh := dist_triangle z y p.truth
      change dist y p.truth < h.radius/2 at hclose
      linarith
    have hB (z : E) (hz : z ∈ L) : ‖B n ω z‖ ≤ C := by
      have he : ∀ i, h.envelope (sample.obs i ω) = env (sample.obs i ω) := hevent.2
      have hh : ‖B n ω z‖ ≤ empiricalMean sample env n ω := by
        rw [show B n ω z = (n:ℝ)⁻¹ • ∑ i ∈ Finset.range n, H (sample.obs i ω) z from rfl, norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hnp.le),empiricalMean,smul_eq_mul]
        apply mul_le_mul_of_nonneg_left _ (inv_nonneg.mpr hnp.le)
        apply (norm_sum_le _ _).trans
        exact Finset.sum_le_sum fun i _ ↦ (h.bound _ _ (hLK hz)).trans_eq (he i)
      exact hh.trans hevent.1.le
    have hSc (z : E) (hz : z ∈ L) : HasFDerivWithinAt S (∑ i ∈ Finset.range n, H (sample.obs i ω) z) L z :=
      (HasFDerivAt.fun_sum fun i _ ↦ h.deriv_gradient _ _ (hLK hz)).hasFDerivWithinAt
    have hSN (z : E) (hz : z ∈ L) : ‖∑ i ∈ Finset.range n, H (sample.obs i ω) z‖ ≤ (n:ℝ)*C := by
      have he : (∑ i ∈ Finset.range n, H (sample.obs i ω) z) = (n:ℝ) • B n ω z := by
        simp [B,smul_smul,hnp.ne']
      rw [he,norm_smul,Real.norm_of_nonneg hnp.le]
      gcongr
      exact hB z hz
    have hyL : y ∈ L := Metric.mem_closedBall_self ht.le
    have hSbound (z : E) (hz : z ∈ L) : ‖S z-S y‖ ≤ (n:ℝ)*C*t :=
      (Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hSc hSN
        (convex_closedBall _ _) hyL hz).trans (by
          gcongr
          exact Metric.mem_closedBall.mp hz)
    let G (z : E) := F z-⟪S y,z⟫
    have hGd (z : E) (hz : z ∈ L) :
        HasFDerivWithinAt G (innerSL ℝ (S z-S y)) L z := by
      have hF : HasFDerivAt F (innerSL ℝ (S z)) z := by
        rw [show S z = ∑ i ∈ Finset.range n, g (sample.obs i ω) z from rfl,map_sum]
        exact HasFDerivAt.fun_sum fun i _ ↦ h.deriv_log _ _ (hLK hz)
      rw [map_sub]
      exact (hF.sub (innerSL ℝ (S y)).hasFDerivAt).hasFDerivWithinAt
    have hGn (z : E) (hz : z ∈ L) : ‖innerSL ℝ (S z-S y)‖ ≤ (n:ℝ)*C*t := by
      rw [innerSL_apply_norm]
      exact hSbound z hz
    have hnorm : 0 < ‖S y‖ := by
      by_contra hh
      have he : S y = 0 := norm_eq_zero.mp (le_antisymm (le_of_not_gt hh) (norm_nonneg _))
      change ε ≤ ‖(Real.sqrt (n:ℝ))⁻¹ • S y - 0‖ at hω
      simp [he] at hω
      linarith
    let u := ‖S y‖⁻¹ • S y
    have hu : ‖u‖ = 1 := by
      simp [u,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hnorm.le),hnorm.ne']
    let z := y+t • u
    have hzL : z ∈ L := by
      rw [Metric.mem_closedBall,dist_eq_norm]
      simp [z,norm_smul,hu,Real.norm_of_nonneg ht.le]
    have hmove := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hGd hGn
      (convex_closedBall _ _) hyL hzL
    have hdist : ‖z-y‖ = t := by
      simp [z,norm_smul,hu,Real.norm_of_nonneg ht.le]
    rw [hdist,Real.norm_eq_abs] at hmove
    have hinner : ⟪S y,z⟫-⟪S y,y⟫ = t*‖S y‖ := by
      simp only [z,inner_add_right,real_inner_smul_right,add_sub_cancel_left,u]
      rw [real_inner_self_eq_norm_sq]
      field_simp [hnorm.ne']
    have hobj := hmax.2 z (h.ball_subset (hLK hzL))
    change F z ≤ F y+δ at hobj
    change |F z-⟪S y,z⟫-(F y-⟪S y,y⟫)| ≤ _ at hmove
    have hlin := (abs_le.mp hmove).1
    have hscale : (n:ℝ)*C*t*t = C*d*d := by
      dsimp [t]
      field_simp [hsq.ne']
      rw [Real.sq_sqrt hnp.le] <;> ring
    have hnorm' : ε ≤ ‖S y‖/Real.sqrt (n:ℝ) := by
      change ε ≤ ‖(Real.sqrt (n:ℝ))⁻¹ • S y-0‖ at hω
      simpa [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hsq.le),div_eq_mul_inv,mul_comm] using hω
    have hdprod := mul_le_mul_of_nonneg_left hnorm' hd.le
    have hdt : d*(‖S y‖/Real.sqrt (n:ℝ)) = t*‖S y‖ := by dsimp [t]; ring
    rw [hdt] at hdprod
    have hdc := mul_le_mul_of_nonneg_right hdC hd.le
    dsimp [δ] at hobj
    rw [hscale] at hlin
    nlinarith only [hlin,hinner,hobj,hdprod,hdc,mul_pos hε hd]
  have htend : Tendsto (fun n ↦ P {ω | h.radius/2 ≤ dist (m.estimate n ω) p.truth} + P (G n ∩ A)ᶜ + P {ω | ¬ (m.estimate n ω ∈ p.domain ∧ ∀ q ∈ p.domain, sampleLogLikelihood sample ℓ n ω q ≤ sampleLogLikelihood sample ℓ n ω (m.estimate n ω)+δ)}) atTop (𝓝 0) := by
    simpa using (hn.add hgood).add hc
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    htend (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
  exact (measure_mono ((hbad n).resolve_right hn'.ne')).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))

theorem mle_limit_of_small_score {Ω' : Type*} [MeasurableSpace Ω']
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
  have ha (n : ℕ) : Measurable (a n) := by
    change Measurable (fun ω ↦ Real.sqrt (n:ℝ) • (m.estimate n ω-p.truth))
    exact (measurable_const (a := Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)
  exact limit_of_sub_tendstoInMeasure hCLT (fun n ↦ (ha n).aemeasurable) hlinear


open Matrix
local notation "operator" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

theorem efficient_near {sample : IIDSample P ν} {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (m : EstimatorSequence Ω E)
    {J : Matrix (Fin 3) (Fin 3) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x, H x p.truth ∂ν) = -operator J)
    (hscore : Measurable (fun x ↦ g x p.truth))
    (hsquare : ∀ t : E, MemLp (fun x ↦ ⟪g x p.truth, t⟫) 2 ν)
    (hcenter : ∀ t : E, (∫ x, ⟪g x p.truth, t⟫ ∂ν) = 0)
    (hvariance : ∀ t : E, Var[fun x ↦ ⟪g x p.truth, t⟫; ν] = ⟪operator J t, t⟫)
    (hcons : Consistent P m.estimate p.truth)
    (hfit : NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      operator J⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n ω))
      atTop (fun _ ↦ 0) ∧ Efficient P m.estimate p.truth J := by
  have hunit := (Matrix.isUnit_iff_isUnit_det J).mp hJ.isUnit
  have hmid (x : E) : operator J (operator J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv J hunit, map_one]
    rfl
  have hleft (x : E) : operator J⁻¹ (operator J x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul J hunit, map_one]
    rfl
  let T : E ≃L[ℝ] E := ContinuousLinearEquiv.equivOfInverse (operator J) (operator J⁻¹) hleft hmid
  have hCLT := (ScoreMoments.mk hJ hscore hsquare hcenter hvariance)
    |>.inverse_information_clt sample
  obtain ⟨hexp, hdist⟩ := mle_limit_of_small_score h sample m T hmean hcons (normalized_fit_score_small h sample m hcons hfit) hCLT
  exact ⟨hexp, hJ, hdist⟩


open Asymptotics.StudentCommon
open Asymptotics.Face.StudentT (logDensity domain)

theorem near_consistency {p : E} (hp : p ∈ heavyDomain) {D : Set E}
    (hpD : p ∈ D) (hD : D ⊆ domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hf : NearMaximizes sample logDensity D m) :
    Consistent P m.estimate p := by
  apply consistent_heavy_near hp sample m (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by
      ext w
      simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hf 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨hD h.1,?_⟩
    have hh := h.2 p hpD
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

theorem near_restrict {ℓ : X → E → ℝ} {D A : Set E} {p : E}
    (hA : IsOpen A) (hp : p ∈ A) (hsub : A ⊆ D) (sample : IIDSample P ν)
    (m : EstimatorSequence Ω E) (hcons : Consistent P m.estimate p)
    (hfit : NearMaximizes sample ℓ D m) : NearMaximizes sample ℓ A m := by
  intro ε hε
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hA.mem_nhds hp)
  have hnear := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hh := hfit ε hε
  have ht : Tendsto (fun n ↦ P {w | r ≤ dist (m.estimate n w) p} +
    P {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D, sampleLogLikelihood sample ℓ n w q ≤
      sampleLogLikelihood sample ℓ n w (m.estimate n w)+ε)}) atTop (𝓝 0) := by simpa using hnear.add hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := {w | r ≤ dist (m.estimate n w) p} ∪
    {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D, sampleLogLikelihood sample ℓ n w q ≤
      sampleLogLikelihood sample ℓ n w (m.estimate n w)+ε)}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at h
  exact hw ⟨hball (Metric.mem_ball.mpr h.1),fun q hq ↦ h.2.2 q (hsub hq)⟩

theorem std_chart_near {p : E} (hp : p ∈ regularDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hfit : NearMaximizes sample logDensity regularDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hpH : p ∈ heavyDomain := ⟨hp.1,by linarith [hp.2]⟩
  have hcons := near_consistency hpH hp (fun q hq ↦ ⟨hq.1.le,by linarith [hq.2]⟩) sample m hfit
  obtain ⟨hl⟩ := localLikelihood hp
  exact ⟨hcons,(efficient_near hl m (information_posDef hp) (mean_hessian hp)
    (gradient_measurable hp.1) (score_projection_memLp hp) (score_projection_mean hp)
    (score_variance hp) hcons hfit).2⟩

theorem lst_chart_near {p : E} (hp : p ∈ heavyDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hfit : NearMaximizes sample logDensity lstChartDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_consistency (D := lstChartDomain) hp ⟨hp.1,hp.2.le⟩ (fun q hq ↦ ⟨hq.1.le,hq.2⟩) sample m hfit
  have hfit' := near_restrict (D := lstChartDomain) heavyDomain_open hp (fun q hq ↦ ⟨hq.1,hq.2.le⟩) sample m hcons hfit
  obtain ⟨hl⟩ := StudentHeavy.localLikelihood hp
  exact ⟨hcons,(efficient_near hl m (StudentHeavy.information_posDef hp) (StudentHeavy.mean_hessian hp)
    (gradient_measurable hp.1) (StudentHeavy.score_projection_memLp hp) (StudentHeavy.score_projection_mean hp)
    (StudentHeavy.score_variance hp) hcons hfit').2⟩

private theorem transfer_near_reported {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {R D : Set V} {chart report : V → V}
    (hmC : Measurable chart) (hmR : Measurable report)
    (hmap : MapsTo chart R D) (hsurj : SurjOn chart R D)
    (hinv : ∀ p ∈ R, report (chart p) = p)
    {p : V} (hp : p ∈ R)
    {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hder : HasFDerivAt report (operator A) (chart p)) (hA : IsUnit A)
    (sample : IIDSample P (law (chart p))) (m : EstimatorSequence Ω V)
    (hlimChart : ∀ (u : EstimatorSequence Ω V), NearMaximizes sample logDensity D u →
      Consistent P u.estimate (chart p) ∧ Efficient P u.estimate (chart p) (information (chart p)))
    (hmax : NearMaximizes sample (fun x q ↦ logDensity x (chart q)) R m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p (Reparam.targetInformation A (information (chart p))) := by
  let u : EstimatorSequence Ω V :=
    ⟨fun n ↦ chart ∘ m.estimate n, fun n ↦ hmC.comp (m.measurable_estimate n)⟩
  have hu : NearMaximizes sample logDensity D u := by
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hh
    apply hw
    refine ⟨hmap hh.1,?_⟩
    intro q hq
    obtain ⟨z,hz,rfl⟩ := hsurj hq
    exact hh.2 z hz
  have hlim := hlimChart u hu
  have hmaplim := Reparam.efficient_map (m := u) hder hmR hA hlim.2
  rw [hinv p hp] at hmaplim
  have hbad : Tendsto (fun n ↦ P {w | m.estimate n w ∉ R}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hh ↦ hw hh.1)
  have hdiff : TendstoInMeasure P
      (fun n w ↦ rootNError m.estimate p n w -
        rootNError (fun n ↦ report ∘ u.estimate n) p n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hbad
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hh
    have he : report (u.estimate n w) = m.estimate n w := hinv _ hh
    change ε ≤ ‖rootNError m.estimate p n w -
      rootNError (fun n ↦ report ∘ u.estimate n) p n w-0‖ at hw
    simp only [rootNError,Function.comp_apply,he,sub_self,norm_zero] at hw
    exact not_le_of_gt hε hw
  have hdist := tendstoInDistribution_of_tendstoInMeasure_sub _ _ hmaplim.2 hdiff
    (fun n ↦ by
      change AEMeasurable (fun w ↦ Real.sqrt (n:ℝ) • (m.estimate n w-p)) P
      exact ((measurable_const (a := Real.sqrt (n:ℝ))).smul ((m.measurable_estimate n).sub measurable_const)).aemeasurable)
  exact ⟨consistent_of_rootN_limit hdist,⟨hmaplim.1,hdist⟩⟩

/-- Full all-free std MLE theorem at every interior truth in reported
mean, SD, df order. The normal and df-two faces were excluded in the
common closed chart. -/
theorem std_near_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω V)
    (hmax : NearMaximizes sample stdLogDensity stdDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))) := by
  apply transfer_near_reported (chart := stdChart) (report := stdReport) (R := stdDomain)
    (D := regularDomain) stdChart_measurable stdReport_measurable
    (fun _ h ↦ stdChart_mem h) _ (fun _ h ↦ stdReport_chart h) hp
    (stdReport_hasFDerivAt (stdChart_mem hp)) (stdJacobian_isUnit (stdChart_mem hp)) sample m (std_chart_near (stdChart_mem hp) sample) hmax
  intro q hq
  exact ⟨stdReport q,stdReport_mem hq,stdChart_report hq⟩

/-- The same result for ordinary-scale Student fits with df greater than
one at the truth. The fit still allows the entire df≥1 domain. -/
theorem lst_near_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω V)
    (hmax : NearMaximizes sample lstLogDensity lstDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))) := by
  have hpreg : lstChart p ∈ heavyDomain := ⟨(lstChart_mem hp).1,inv_lt_one_of_one_lt₀ hdf⟩
  apply transfer_near_reported (chart := lstChart) (report := lstReport) (R := lstDomain)
    (D := lstChartDomain) lstChart_measurable lstReport_measurable
    (fun _ h ↦ lstChart_mem h) _ (fun _ h ↦ lstReport_chart h) hp
    (lstReport_hasFDerivAt hpreg.1) (lstJacobian_isUnit hpreg.1) sample m (lst_chart_near hpreg sample) hmax
  intro q hq
  exact ⟨lstReport q,lstReport_mem hq,lstChart_report q⟩

end Asymptotics.StudentNear
