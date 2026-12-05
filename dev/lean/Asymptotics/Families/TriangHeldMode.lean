module

public import Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangLimit

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Endpoint.Triang

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a b c : ℝ}

/-- Maximality in the closed mode interval, with endpoints held. -/
def ModeFits (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Icc a b ∧ IsMaxOn
    (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t))
    (Icc a b) (m.estimate n ω))}) atTop (𝓝 0)

theorem held_mode_consistent (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) : Consistent P m.estimate c := by
  let := law_probability (p := (a,b,c)) ha hb
  let p : Param := (a,b,c)
  let K : Set Param := (fun t : ℝ ↦ (a,b,t)) '' Icc a b
  have hK : IsCompact K := isCompact_Icc.image (by fun_prop)
  have hdom : K ⊆ domain := by
    rintro _ ⟨t,ht,rfl⟩
    exact ⟨ha.trans hb,ht.1,ht.2⟩
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  let A := K ∩ (Metric.ball p ε)ᶜ
  have hAc : IsCompact A := hK.inter_right Metric.isOpen_ball.isClosed_compl
  have hsep (z : A) := compact_sqrt_separation ha hb K hK hdom z.prop.1
    (show z.val ≠ p from fun h ↦ z.prop.2 (h ▸ Metric.mem_ball_self hε))
  choose U g ho hz hmm hgi hbound hgap using hsep
  obtain ⟨F,hF⟩ := hAc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  have hall : ∀ᵐ ω ∂P, ∀ i : F, Tendsto (fun n ↦ empiricalMean s (g i) n ω)
      atTop (𝓝 (∫ x, g i x ∂law p)) :=
    ae_all_iff.mpr fun i ↦ s.empiricalMean_tendsto_ae (hmm i) (hgi i)
  have henv : ∀ᵐ ω ∂P, ∀ (i : F) (j : ℕ), ∀ q ∈ K ∩ U i,
      Real.sqrt (density q (s.obs j ω)/density p (s.obs j ω)) ≤ g i (s.obs j ω) := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    have h := hbound i
    rw [← (s.law j).map_eq] at h
    exact ae_of_ae_map (s.law j).aemeasurable h
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (law_support ha hb)
  let G (n : ℕ) : Set Ω := {ω | ∀ i : F, empiricalMean s (g i) n ω < 1}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have he : G n = ⋂ i : F, {ω | empiricalMean s (g i) n ω < 1} := by
        ext ω; simp [G]
      rw [he]
      exact NullMeasurableSet.iInter fun i ↦ nullMeasurableSet_lt
        (by unfold empiricalMean; exact (Finset.aemeasurable_fun_sum _ fun j _ ↦ (hmm i).comp_aemeasurable (s.law j).aemeasurable).const_smul (n : ℝ)⁻¹) aemeasurable_const
    · filter_upwards [hall] with ω hw
      exact eventually_all.mpr fun i ↦ (hw i).eventually (Iio_mem_nhds (hgap i))
  unfold ModeFits at hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0 : ℝ≥0∞))) (by simpa only [zero_add] using hm.add hG)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono_ae ?_).trans (measure_union_le _ _)
  filter_upwards [henv,hsupp] with ω henv' hx
  intro hbad
  by_contra hnot
  have hfit : m.estimate n ω ∈ Icc a b ∧ IsMaxOn
      (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t))
      (Icc a b) (m.estimate n ω) := by
    by_contra hh
    exact hnot (Or.inl hh)
  have hgood : ω ∈ G n := by
    by_contra hh
    exact hnot (Or.inr hh)
  let q : Param := (a,b,m.estimate n ω)
  have hq : q ∈ K := ⟨_,hfit.1,rfl⟩
  have hA : q ∈ A := by
    refine ⟨hq,?_⟩
    change ¬ dist q p < ε
    have he : dist q p = dist (m.estimate n ω) c := by simp [q,p,Prod.dist_eq]
    rw [he]
    exact not_lt_of_ge hbad
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hA)
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  have hcompare : likelihood (fun j : Fin n ↦ s.obs j ω) p ≤
      likelihood (fun j : Fin n ↦ s.obs j ω) q := hfit.2 ⟨ha.le,hb.le⟩
  have hsum := sqrt_ratio_competitive ha hb (fun j ↦ hx j) (hdom hq) hcompare
  have hsum' : (n:ℝ) ≤ ∑ j : Fin n, g i (s.obs j ω) :=
    hsum.trans (Finset.sum_le_sum fun j _ ↦ henv' ⟨i,hit⟩ j q ⟨hq,hiU⟩)
  have hmean : 1 ≤ empiricalMean s (g i) n ω := by
    unfold empiricalMean
    rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range]
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hh := mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hn'.le)
    rwa [inv_mul_cancel₀ hn'.ne'] at hh
  exact (not_lt_of_ge hmean) (hgood ⟨i,hit⟩)

theorem finite_held_mode_bound {n : ℕ} (hn : 0 < n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b) (hinj : Function.Injective x)
    (hm : IsMaxOn (fun t ↦ likelihood x (a,b,t)) (Icc a b) c) :
    |(∑ i, (if x i ≤ c then (1:ℝ) else 0))/(n:ℝ)-(c-a)/(b-a)| ≤ 1/(n:ℝ) := by
  classical
  let L := ∑ i : Fin n, (if x i < c then (1:ℝ) else 0)
  let R := ∑ i : Fin n, (if x i ≤ c then (1:ℝ) else 0)
  have hmax (t : ℝ) (ht : t ∈ Ioo a b) :
      likelihood x (a,b,t) ≤ likelihood x (a,b,c) :=
    hm ⟨ht.1.le,ht.2.le⟩
  have hl := left_mode_score_nonneg ha hb x hx hmax
  have hr := right_mode_score_nonpos ha hb x hx hmax
  have heL : (∑ i, (if x i < c then -1/(c-a) else 1/(b-c) : ℝ)) =
      -L/(c-a)+((n:ℝ)-L)/(b-c) := by
    have he (i : Fin n) : (if x i < c then -1/(c-a) else 1/(b-c) : ℝ) =
        -(if x i < c then 1 else 0)/(c-a)+(1-(if x i < c then 1 else 0))/(b-c) := by
      split <;> simp
    simp_rw [he,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  have heR : (∑ i, (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ)) =
      -R/(c-a)+((n:ℝ)-R)/(b-c) := by
    have he (i : Fin n) : (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ) =
        -(if x i ≤ c then 1 else 0)/(c-a)+(1-(if x i ≤ c then 1 else 0))/(b-c) := by
      split <;> simp
    simp_rw [he,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  rw [heL] at hl
  rw [heR] at hr
  apply mode_cdf_bound ha hb (Nat.cast_pos.mpr hn) hl hr
  have he : R-L = ∑ i : Fin n, (if x i = c then (1:ℝ) else 0) := by
    unfold R L
    rw [← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    rcases lt_trichotomy (x i) c with h | h | h
    · simp [h,h.le,h.ne]
    · simp [h]
    · simp [h.not_ge,h.not_gt,h.ne']
  rw [he]
  by_cases h : ∃ i, x i = c
  · obtain ⟨i,hi⟩ := h
    have hsum : (∑ j : Fin n, (if x j = c then (1:ℝ) else 0)) =
        (if x i=c then (1:ℝ) else 0) := by
      apply Finset.sum_eq_single i
      · intro j _ hj
        rw [ite_eq_right (fun h ↦ hj (hinj (h.trans hi.symm)))]
      · simp
    rw [hsum,ite_eq_left hi]
  · push Not at h
    simp [h]


theorem held_mode_count (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) :
    Tendsto (fun n ↦ P {ω | ¬ (|ecdf s n ω (m.estimate n ω) -
      (m.estimate n ω-a)/(b-a)| ≤ (n:ℝ)⁻¹)}) atTop (𝓝 0) := by
  let := law_probability (p := (a,b,c)) ha hb
  let δ := min (c-a) (b-c)/2
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hc := held_mode_consistent ha hb s m hm
  have hnear := (tendstoInMeasure_iff_dist.mp hc) δ hδ
  unfold ModeFits at hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := (0 : ℝ≥0∞)))
    (by simpa only [zero_add] using hm.add hnear) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono_ae ?_).trans (measure_union_le _ _)
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (law_support ha hb)
  filter_upwards [hsupp,sample_no_ties ha hb s] with ω hx hinj
  intro hbad
  by_contra hnot
  have hfit : m.estimate n ω ∈ Icc a b ∧ IsMaxOn
      (fun t ↦ likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t)) (Icc a b)
      (m.estimate n ω) := by
    by_contra hh
    exact hnot (Or.inl hh)
  have hn' : dist (m.estimate n ω) c < δ := lt_of_not_ge (fun h ↦ hnot (Or.inr h))
  rw [Real.dist_eq,abs_lt] at hn'
  have hδa : δ ≤ c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδb : δ ≤ b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  have h1 : a < m.estimate n ω := by linarith [min_le_left (c-a) (b-c)]
  have h2 : m.estimate n ω < b := by linarith [min_le_right (c-a) (b-c)]
  have h := finite_held_mode_bound hn h1 h2 (fun i : Fin n ↦ s.obs i ω)
    (fun i ↦ hx i) (fun i j hij ↦ Fin.ext (hinj hij)) hfit.2
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (if s.obs i ω ≤ m.estimate n ω then 1 else 0 : ℝ))] at h
  apply hbad
  simpa only [ecdf,countSet,indicator_apply,mem_Iic,div_eq_mul_inv,mul_comm,mul_one] using h


theorem held_mode_tight (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) : BoundedInProbability P (rootNError m.estimate c) := by
  let := law_probability (p := (a,b,c)) ha hb
  let W := b-a
  have hW : 0 < W := sub_pos.mpr (ha.trans hb)
  let e := 1/(4*W)
  have he : 0 < e := by positivity
  let δ := min (c-a) (b-c)/2
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hδa : 2*δ ≤ c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδb : 2*δ ≤ b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  have hc := held_mode_consistent ha hb s m hm
  have hnear := (tendstoInMeasure_iff_dist.mp hc) δ hδ
  have hcount := held_mode_count ha hb s m hm
  intro η hη
  have hη3 : 0 < η/3 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨D,hD,hD'⟩ := relative_ecdf_radius s c (2/W) e
    (by positivity) he (truth_cdf_lipschitz ha hb) hη3
  let R := 4*W*((2*e+2/W)*D+1)
  refine ⟨R,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),
    hnear.eventually (Iio_mem_nhds hη3), hcount.eventually (Iio_mem_nhds hη3)] with n hn hnnear hncount
  let N := Real.sqrt (n:ℝ)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN1 : 1 ≤ N := Real.le_sqrt_of_sq_le (by exact_mod_cast hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg _)
  let A := {ω | δ ≤ dist (m.estimate n ω) c}
  let B := {ω | ¬ (|ecdf s n ω (m.estimate n ω)-(m.estimate n ω-a)/W| ≤ (n:ℝ)⁻¹)}
  let C := {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-(law (a,b,c)).real (Iic x)| ≤
      (2*e+2/W)*D/N+e*|x-c|}
  have hsub : {ω | R < ‖rootNError m.estimate c n ω‖} ⊆ A ∪ (B ∪ C) := by
    intro ω hfail
    by_contra hnot
    let t := m.estimate n ω
    have hnear' : |t-c| < δ := by
      rw [← Real.dist_eq]
      exact lt_of_not_ge (fun h ↦ hnot (Or.inl h))
    have ht := abs_lt.mp hnear'
    have h1 : (a+c)/2 ≤ t := by linarith
    have h2 : t ≤ (b+c)/2 := by linarith
    have hcnt : |ecdf s n ω t-(t-a)/W| ≤ (n:ℝ)⁻¹ :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inl h)))
    have hecdf : ∀ x : ℝ, |ecdf s n ω x-(law (a,b,c)).real (Iic x)| ≤
      (2*e+2/W)*D/N+e*|x-c| :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inr h)))
    have h := mode_error_bound ha hb (ha.trans hb) (by linarith : a≤t)
      (by linarith : t≤b) h1 h2 (hecdf t) hcnt
    simp only [sub_self,abs_zero,add_zero,mul_zero,zero_add] at h
    have hmul := mul_le_mul_of_nonneg_left h hN.le
    have hcancel : N*((2*e+2/W)*D/N)=(2*e+2/W)*D := by field_simp
    have hhalf : 2*W*e=1/2 := by dsimp [e]; field_simp; norm_num
    have hninv : N*(n:ℝ)⁻¹ ≤ 1 := by
      rw [← hN2, show N * (N^2)⁻¹ = N⁻¹ by field_simp]
      exact inv_le_one_of_one_le₀ hN1
    change R < |N*(t-c)| at hfail
    rw [abs_mul,abs_of_pos hN] at hfail
    change |t-c| ≤ 2*W*((2*e+2/W)*D/N+e*|t-c|+(n:ℝ)⁻¹) at h
    have hh : N*|t-c| ≤ 2*W*((2*e+2/W)*D+e*(N*|t-c|)+N*(n:ℝ)⁻¹) := by
      calc
        _ ≤ N*(2*W*((2*e+2/W)*D/N+e*|t-c|+(n:ℝ)⁻¹)) := mul_le_mul_of_nonneg_left h hN.le
        _ = _ := by rw [show N*(2*W*((2*e+2/W)*D/N+e*|t-c|+(n:ℝ)⁻¹)) =
            2*W*(N*((2*e+2/W)*D/N)+e*(N*|t-c|)+N*(n:ℝ)⁻¹) by ring,hcancel]
    dsimp [R] at hfail
    rw [show 2*W*((2*e+2/W)*D+e*(N*|t-c|)+N*(n:ℝ)⁻¹) = 2*W*((2*e+2/W)*D)+(2*W*e)*(N*|t-c|)+2*W*(N*(n:ℝ)⁻¹) by ring,hhalf] at hh
    nlinarith only [hh,hninv,hfail,
      mul_le_mul_of_nonneg_left hninv (show 0 ≤ 2*W by positivity)]
  have hA : P A < η/3 := hnnear
  have hB : P B < η/3 := hncount
  have hC : P C < η/3 := hD' n hn
  calc
    _ ≤ P (A ∪ (B ∪ C)) := measure_mono hsub
    _ ≤ P A + (P B + P C) := (measure_union_le _ _).trans (add_le_add_right (measure_union_le _ _) _)
    _ < η/3 + (η/3 + η/3) := ENNReal.add_lt_add hA (ENNReal.add_lt_add hB hC)
    _ = η := by rw [← add_assoc,← ENNReal.add_div,← ENNReal.add_div, ← two_mul, ← add_one_mul]; norm_num; rw [mul_comm (3 : ℝ≥0∞) η, ENNReal.mul_div_cancel_right (by norm_num : (3 : ℝ≥0∞) ≠ 0) (by norm_num : (3 : ℝ≥0∞) ≠ ∞)]

/-- The held-endpoint root-n mode error has the inverse-information score expansion. -/
theorem held_mode_linearization (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate c n ω -
      ((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω) atTop (fun _ ↦ 0) := by
  let := law_probability (p := (a,b,c)) ha hb
  let W := b-a
  let M := max (1/(W*(c-a))) (1/(W*(b-c)))
  let δ := min (c-a) (b-c)/2
  have hW : 0 < W := sub_pos.mpr (ha.trans hb)
  have hM : 0 ≤ M := by dsimp [M]; positivity
  have hδ : 0 < δ := by dsimp [δ]; positivity
  have hδa : 2*δ ≤ c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδb : 2*δ ≤ b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  have hnear := (tendstoInMeasure_iff_dist.mp (held_mode_consistent ha hb s m hm)) δ hδ
  have hcount := held_mode_count ha hb s m hm
  have ht := held_mode_tight ha hb s m hm
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K0,hK0,hTail⟩ := ht (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let A n := {ω | δ≤dist (m.estimate n ω) c}
  let B n := {ω | ¬ (|ecdf s n ω (m.estimate n ω)-(m.estimate n ω-a)/W| ≤ (n:ℝ)⁻¹)}
  let C n := {ω | ¬ ∀ x : ℝ, |x-c|≤K/N n →
        N n*|ecdfIncrement s n ω c x|≤ε/(4*W)}
  have hinc : Tendsto (fun n ↦ P (C n)) atTop (𝓝 0) :=
    local_ecdf_increment s c (2/W) K (by positivity) hK (truth_cdf_lipschitz ha hb)
      (div_pos hε (by positivity))
  have hBad : Tendsto (fun n ↦ P (A n ∪ (B n ∪ C n))) atTop (𝓝 0) :=
    vanishing_union hnear (vanishing_union hcount hinc)
  have hNinf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hsmall : Tendsto (fun n ↦ (W+W*M*K^2)*(N n)⁻¹) atTop (𝓝 0) := by
    simpa using hNinf.inv_tendsto_atTop.const_mul (W+W*M*K^2)
  filter_upwards [eventually_gt_atTop (0:ℕ),hTail,hBad.eventually (Iio_mem_nhds hη2),
    hsmall.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn htail hbad hsm
  have hN : 0 < N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : (N n)^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg _)
  have hsub : {ω | ε ≤ ‖rootNError m.estimate c n ω -
      ((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω - 0‖} ⊆
      {ω | K0 < ‖rootNError m.estimate c n ω‖} ∪ (A n ∪ (B n ∪ C n)) := by
    intro ω hfail
    by_contra hnot
    let t := m.estimate n ω
    have hnear' : |t-c| < δ := by
      rw [← Real.dist_eq]
      exact lt_of_not_ge (fun h ↦ hnot (Or.inr (Or.inl h)))
    have hh := abs_lt.mp hnear'
    have ht1 : a<t := by linarith
    have ht2 : t<b := by linarith
    have hcnt : |ecdf s n ω t-(t-a)/W| ≤ (n:ℝ)⁻¹ :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inr (Or.inl h))))
    have hbox : N n*|t-c| ≤ K := by
      have h : ‖rootNError m.estimate c n ω‖ ≤ K0 := le_of_not_gt (fun h ↦ hnot (Or.inl h))
      change |N n*(t-c)| ≤ K0 at h
      rw [abs_mul,abs_of_pos hN] at h
      dsimp [K]; linarith
    have hbox' : |t-c| ≤ K/N n := by
      apply (le_div_iff₀ hN).mpr
      simpa only [mul_comm] using hbox
    have hinc' : N n*|ecdfIncrement s n ω c t| ≤ ε/(4*W) :=
      (not_not.mp (fun h ↦ hnot (Or.inr (Or.inr (Or.inr h)))) :
        ∀ x : ℝ, |x-c|≤K/N n → N n*|ecdfIncrement s n ω c x|≤ε/(4*W)) t hbox'
    have hlin := mode_linearization_point ha hb ht1 ht2 ht1.le ht2.le (N n) hN.le
      (F := ecdf s n ω t) (Fc := ecdf s n ω c) (inc := ecdfIncrement s n ω c t) rfl
    simp only [sub_self,abs_zero,add_zero,mul_zero] at hlin
    change |N n*(t-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))| ≤
      W*N n*|ecdf s n ω t-(t-a)/W| + W*N n*|ecdfIncrement s n ω c t| +
      W*N n*M*(t-c)^2 at hlin
    have hcount' := mul_le_mul_of_nonneg_left hcnt (show 0≤W*N n by positivity)
    have hcancel : W*N n*(n:ℝ)⁻¹ = W*(N n)⁻¹ := by rw [← hN2]; field_simp
    rw [hcancel] at hcount'
    have hinc'' := mul_le_mul_of_nonneg_left hinc' hW.le
    have hcancel' : W*(ε/(4*W))=ε/4 := by field_simp
    rw [hcancel'] at hinc''
    have hsq := pow_le_pow_left₀ (abs_nonneg _) hbox' 2
    rw [sq_abs] at hsq
    have htaylor := mul_le_mul_of_nonneg_left hsq (show 0 ≤ W*N n*M by positivity)
    have hcancel'' : W*N n*M*(K/N n)^2 = W*M*K^2*(N n)⁻¹ := by field_simp
    rw [hcancel''] at htaylor
    change ε ≤ |N n*(t-c)-((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω - 0| at hfail
    rw [sub_zero,mode_oracle_identity ha hb s hn ω] at hfail
    change ε ≤ |N n*(t-c)-(-(W)*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c)))| at hfail
    rw [show N n*(t-c)-(-W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))) =
      N n*(t-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c)) by ring] at hfail
    rw [← mul_assoc] at hinc''
    rw [add_mul] at hsm
    have htotal := hlin.trans (add_le_add (add_le_add hcount' hinc'') htaylor)
    have hsum : W*(N n)⁻¹+ε/4+W*M*K^2*(N n)⁻¹ < ε := by linarith only [hsm,hε]
    exact (not_lt_of_ge hfail) (htotal.trans_lt hsum)
  apply le_of_lt
  apply (measure_mono hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hbad

/-- The Gaussian limit in the reported mode coordinate. -/
theorem held_mode_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) :
    Consistent P m.estimate c ∧
    TendstoInDistribution (rootNError m.estimate c) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((c-a)*(b-c)).toNNReal) := by
  refine ⟨held_mode_consistent ha hb s m hm,?_⟩
  apply limit_of_sub_tendstoInMeasure
    (scale_normal_inverse (show 0<(c-a)*(b-c) by positivity) (mode_score_limit ha hb s) _ rfl)
  · intro n
    exact (measurable_const.mul ((m.measurable_estimate n).sub_const c)).aemeasurable
  · exact held_mode_linearization ha hb s m hm

end Asymptotics.Endpoint.Triang
end
