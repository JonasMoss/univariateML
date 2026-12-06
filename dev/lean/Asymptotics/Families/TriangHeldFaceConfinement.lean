module

public import Asymptotics.Endpoint.TriangFaceRates
import all Asymptotics.Endpoint.TriangFaceRates
public import Asymptotics.Endpoint.TriangFace
public import Asymptotics.Families.TriangHeldModeEndpoints
import all Asymptotics.Endpoint.TriangFace
import all Asymptotics.Families.TriangHeldModeEndpoints

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.Triang
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Competitiveness with truth, which holds for every exact fit in a
true-containing restriction. The full-domain maximum is not required. -/
def HeldFaceCompetitive {a b : ℝ} (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P, m.estimate n ω ∈ domain ∧
    likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)

theorem heldFace_compact_containment {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldFaceCompetitive s m) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ K := by
  let ν := law (a,b,b)
  let hp : (a,b,b) ∈ domain := ⟨hab,hab.le,le_rfl⟩
  let := law_probability_domain hp
  let f := fun x ↦ (density (a,b,b) x)⁻¹
  let H := 2*(|(∫ x, f x ∂ν)|+1)
  let l := (b-a)/2
  have hl : 0 < l := by dsimp [l]; linarith
  have hH : 0 < H := by dsimp [H]; positivity
  let K : Set Param := (Icc (a-H) (b+H) ×ˢ
    Icc (a-H) (b+H) ×ˢ Icc (a-H) (b+H)) ∩
    {q | l ≤ q.2.1-q.1 ∧ q.1 ≤ q.2.2 ∧ q.2.2 ≤ q.2.1}
  have hclosed : IsClosed {q : Param | l ≤ q.2.1-q.1 ∧ q.1 ≤ q.2.2 ∧ q.2.2 ≤ q.2.1} :=
    (isClosed_le continuous_const (continuous_snd.fst.sub continuous_fst)).inter
      ((isClosed_le continuous_fst continuous_snd.snd).inter
        (isClosed_le continuous_snd.snd continuous_snd.fst))
  refine ⟨K,(isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right hclosed,?_,?_⟩
  · intro q hq
    exact ⟨by have h := hq.2.1; linarith, hq.2.2⟩
  have hleft : 0 < ν.real (Ioc a (a+(b-a)/4)) := by
    change 0 < (law (a,b,b)).real (Ioc a (a+(b-a)/4))
    rw [measureReal_def,collision_right_mass hab (by linarith) (by linarith),
      ENNReal.toReal_ofReal (div_nonneg (sq_nonneg _) (sq_nonneg _))]
    exact div_pos (sq_pos_of_pos (by linarith)) (sq_pos_of_pos (by linarith))
  have hright : 0 < ν.real (Ioc (b-(b-a)/4) b) := by
    change 0 < (law (a,b,b)).real (Ioc (b-(b-a)/4) b)
    rw [show Ioc (b-(b-a)/4) b = Ioc a b \ Ioc a (b-(b-a)/4) by
      ext x
      simp only [mem_Ioc,mem_diff]
      constructor
      · intro h
        exact ⟨⟨by linarith [h.1],h.2⟩,fun h' ↦ (not_le_of_gt h.1) h'.2⟩
      · rintro ⟨h,hn⟩
        exact ⟨lt_of_not_ge (fun hx ↦ hn ⟨h.1,hx⟩),h.2⟩]
    rw [measureReal_sdiff (Ioc_subset_Ioc_right (by linarith)) measurableSet_Ioc]
    simp only [measureReal_def]
    rw [collision_right_mass hab hab.le le_rfl,collision_right_mass hab (by linarith) (by linarith),
      ENNReal.toReal_ofReal (div_nonneg (sq_nonneg _) (sq_nonneg _)),
      ENNReal.toReal_ofReal (div_nonneg (sq_nonneg _) (sq_nonneg _))]
    have hd : b-a ≠ 0 := sub_ne_zero.mpr hab.ne'
    field_simp [hd]
    nlinarith [sq_pos_of_pos (sub_pos.mpr hab)]
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (collision_right_support hab)
  obtain ⟨N,hN⟩ := eventually_atTop.mp hm
  have hmax : ∀ᵐ ω ∂P, ∀ n : ℕ, N≤n → m.estimate n ω ∈ domain ∧
      likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) ≤
        likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : N≤n
    · exact (hN n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun _ h ↦ (hn h).elim
  have hmean := s.empiricalMean_tendsto_ae (show Measurable f from (density_measurable _).inv)
    (face_reciprocal_integrable hab)
  filter_upwards [hsupp,hmax,hmean,band_eventually_hit s measurableSet_Ioc hleft,
    band_eventually_hit s measurableSet_Ioc hright] with ω hw hmax' hmean' hL hR
  have hu : (∫ x, f x ∂ν) < |(∫ x, f x ∂ν)|+1 := by linarith [le_abs_self (∫ x, f x ∂ν)]
  filter_upwards [eventually_gt_atTop (0:ℕ),eventually_ge_atTop N,hL,hR,hmean'.eventually (Iio_mem_nhds hu)] with n hn hnN hL' hR' hmean''
  let q := m.estimate n ω
  have hq := (hmax' n hnN).1
  have hqmax := (hmax' n hnN).2
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hqmax
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ domain_density_positive hp (hw i).1 (hw i).2).trans_le hcompare
  have hfeas (i : Fin n) := feasible_of_positive hpos i
  have hwidth := domain_width_bound hn (p := (a,b,b)) hp (fun i ↦ hw i) hq hcompare
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (density (a,b,b) (s.obs i ω))⁻¹)] at hwidth
  change q.2.1-q.1 ≤ 2*empiricalMean s f n ω at hwidth
  have hupper : q.2.1-q.1 ≤ H := by
    have h := hmean''
    change empiricalMean s f n ω < |(∫ x, f x ∂ν)|+1 at h
    dsimp [H]
    linarith
  obtain ⟨i,hi⟩ := hL'
  obtain ⟨j,hj⟩ := hR'
  have hfi := hfeas i
  have hfj := hfeas j
  have hlow : l ≤ q.2.1-q.1 := by
    change a < s.obs i ω ∧ s.obs i ω ≤ a+(b-a)/4 at hi
    change b-(b-a)/4 < s.obs j ω ∧ s.obs j ω ≤ b at hj
    dsimp [l]
    linarith [hfi.1,hfj.2,hi.2,hj.1]
  have hobs := hw i
  have hbox : a-H ≤ q.1 ∧ q.2.1 ≤ b+H := by
    exact ⟨by linarith [hfi.2,hobs.1],by linarith [hfi.1,hobs.2]⟩
  exact ⟨⟨⟨hbox.1, hq.1.le.trans hbox.2⟩,
    ⟨hbox.1.trans hq.1.le,hbox.2⟩,
    ⟨hbox.1.trans hq.2.1,hq.2.2.trans hbox.2⟩⟩,
    hlow,hq.2⟩

theorem heldFace_consistency {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldFaceCompetitive s m) : Consistent P m.estimate (a,b,b) := by
  let := law_probability_domain (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩
  obtain ⟨K,hK,hdom,hcont⟩ := heldFace_compact_containment hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  let A := K ∩ (Metric.ball (a,b,b) ε)ᶜ
  have hAc : IsCompact A := hK.inter_right Metric.isOpen_ball.isClosed_compl
  have hsep (z : A) := face_compact_sqrt_separation hab K hK hdom z.prop.1
    (show z.val ≠ (a,b,b) from fun h ↦ z.prop.2 (h ▸ Metric.mem_ball_self hε))
  choose U g ho hz hmm hgi hbound hgap using hsep
  obtain ⟨F,hF⟩ := hAc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  have hall : ∀ᵐ ω ∂P, ∀ i : F, Tendsto (fun n ↦ empiricalMean s (g i) n ω)
      atTop (𝓝 (∫ x, g i x ∂law (a,b,b))) :=
    ae_all_iff.mpr fun i ↦ s.empiricalMean_tendsto_ae (hmm i) (hgi i)
  have henv : ∀ᵐ ω ∂P, ∀ (i : F) (j : ℕ), ∀ q ∈ K ∩ U i,
      Real.sqrt (density q (s.obs j ω)/density (a,b,b) (s.obs j ω)) ≤ g i (s.obs j ω) := by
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
      (collision_right_support hab)
  obtain ⟨N,hN⟩ := eventually_atTop.mp hm
  have hmax : ∀ᵐ ω ∂P, ∀ n : ℕ, N≤n → m.estimate n ω ∈ domain ∧
      likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) ≤
        likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : N≤n
    · exact (hN n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  let G (n : ℕ) : Set Ω := {ω | m.estimate n ω ∈ Metric.ball (a,b,b) ε}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact ((m.measurable_estimate n) Metric.isOpen_ball.measurableSet).nullMeasurableSet
    · filter_upwards [hcont,hall,henv,hsupp,hmax] with ω hSω hω henv' hx hmax'
      have hgood : ∀ᶠ n in atTop, ∀ i : F, empiricalMean s (g i) n ω < 1 :=
        eventually_all.mpr fun i ↦ (hω i).eventually (Iio_mem_nhds (hgap i))
      filter_upwards [hSω,hgood,eventually_gt_atTop (0:ℕ),eventually_ge_atTop N] with n hnS hng hn hnN
      by_contra hnot
      have hA : m.estimate n ω ∈ A := ⟨hnS,hnot⟩
      obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hA)
      obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
      let q := m.estimate n ω
      have hcompare : likelihood (fun j : Fin n ↦ s.obs j ω) (a,b,b) ≤
          likelihood (fun j : Fin n ↦ s.obs j ω) q :=
        (hmax' n hnN).2
      have hsum := domain_sqrt_ratio_competitive (p := (a,b,b)) ⟨hab,hab.le,le_rfl⟩ (fun j ↦ hx j) (hmax' n hnN).1 hcompare
      have hsum' : (n:ℝ) ≤ ∑ j : Fin n, g i (s.obs j ω) := by
        apply hsum.trans
        apply Finset.sum_le_sum
        intro j _
        exact henv' ⟨i,hit⟩ j q ⟨hnS,hiU⟩
      have hmean : 1 ≤ empiricalMean s (g i) n ω := by
        unfold empiricalMean
        rw [smul_eq_mul, ← Fin.sum_univ_eq_sum_range]
        have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
        have hh := mul_le_mul_of_nonneg_left hsum' (inv_nonneg.mpr hn'.le)
        rwa [inv_mul_cancel₀ hn'.ne'] at hh
      exact (not_lt_of_ge hmean) (hng ⟨i,hit⟩)
  simpa only [G,Metric.mem_ball,Set.compl_ofPred,not_lt] using hG


theorem heldEndpoints_mode_bound {n : ℕ} (hn : 0 < n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b) (hinj : Function.Injective x)
    (hmax : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    |(∑ i, (if x i ≤ c then (1:ℝ) else 0))/(n:ℝ)-(c-a)/(b-a)| ≤ 1/(n:ℝ) := by
  classical
  let L := ∑ i : Fin n, (if x i < c then (1:ℝ) else 0)
  let R := ∑ i : Fin n, (if x i ≤ c then (1:ℝ) else 0)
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

theorem heldEndpoints_count_bracket {n : ℕ} (hn : 0<n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i<b)
    (hinj : Function.Injective x) (hm : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    |(∑ i, if c<x i then (1:ℝ) else 0)-(n:ℝ)*(b-c)/(b-a)|≤1 := by
  have h := heldEndpoints_mode_bound hn ha hb x hx hinj hm
  have he (i : Fin n) : (if c<x i then (1:ℝ) else 0) =
      1-(if x i≤c then 1 else 0) := by
    by_cases h : c<x i
    · simp [h,not_le_of_gt h]
    · simp [h,le_of_not_gt h]
  simp_rw [he,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,mul_one]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have h' := mul_le_mul_of_nonneg_right h hn'.le
  nth_rw 2 [← abs_of_pos hn'] at h'
  rw [← abs_mul,show 1/(n:ℝ)*(n:ℝ)=1 by field_simp,
    show (((∑ i, if x i≤c then (1:ℝ) else 0)/(n:ℝ)-(c-a)/(b-a))*(n:ℝ)) =
      -((n:ℝ)-(∑ i, if x i≤c then (1:ℝ) else 0)-(n:ℝ)*(b-c)/(b-a)) by
      field_simp [sub_ne_zero.mpr (ha.trans hb).ne']; ring,abs_neg] at h'
  exact h'


/-- Actual closed-interval mode fit with both endpoints held. -/
def HeldEndpointsFaceFits {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P,
    m.estimate n ω∈domain ∧ (m.estimate n ω).1=a ∧ (m.estimate n ω).2.1=b ∧
    ∀ t∈Icc a b, likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,t) ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)

theorem heldEndpoints_face_consistency {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsFaceFits s m) :
    Consistent P m.estimate (a,b,b) := by
  apply heldFace_consistency hab s m
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω h
  exact ⟨h.1,h.2.2.2 b ⟨hab.le,le_rfl⟩⟩

/-- The held-endpoints mode at a right collision is n-tight. The
geometric count grid rules out every intermediate-scale displacement;
the exact local count bracket is valid on the held slice. -/
theorem heldEndpoints_face_mode_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldEndpointsFaceFits s m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω).2.2-b)) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let ε := 1/(100*d)
  have hε : 0<ε := by positivity
  let q : ℝ := 101/100
  have hq : 1<q := by norm_num [q]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  let F := (2/d/ε^2)*(1-q⁻¹)⁻¹
  have ht : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (F/M)) atTop (𝓝 0) := by
    have ht' := tendsto_inv_atTop_zero.const_mul F
    simpa [div_eq_mul_inv] using ENNReal.tendsto_ofReal ht'
  obtain ⟨M,hM,hMη⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Iio_mem_nhds hη2))).exists
  let R := M+2*d
  have hR : 0<R := by dsimp [R]; positivity
  refine ⟨R,hR.le,?_⟩
  have hc := heldEndpoints_face_consistency hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have hbad := (hc (d/100) (by positivity)).eventually (Iio_mem_nhds hη2)
  filter_upwards [hbad,eventually_gt_atTop (0:ℕ),hm] with n hbad' hn hfitn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let G : Set Ω := {ω | ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j}
  let Cbad : Set Ω := {ω | d/100 ≤ dist (m.estimate n ω) (a,b,b)}
  have hG : P Gᶜ < η/2 := by
    have hg := face_tail_grid hab s hn hM hε hq
    change P Gᶜ ≤ _ at hg
    refine hg.trans_lt ?_
    convert hMη using 1
    congr 1
    dsimp [F]
    ring
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  have hsub : {ω | R < ‖(n:ℝ)*((m.estimate n ω).2.2-b)‖} ≤ᵐ[P] Gᶜ ∪ Cbad := by
    filter_upwards [hfitn,hsupp,face_sample_no_ties hab s] with ω hfit hx hinj
    intro hω
    by_contra hnot
    have hgrid : ω∈G := by
      by_contra h; exact hnot (Or.inl h)
    have hdist : dist (m.estimate n ω) (a,b,b)<d/100 :=
      lt_of_not_ge (fun h ↦ hnot (Or.inr h))
    let C := (m.estimate n ω).2.2
    have he : m.estimate n ω=(a,b,C) := Prod.ext hfit.2.1 (Prod.ext hfit.2.2.1 rfl)
    have hCa : a≤C := by rw [he] at hfit; exact hfit.1.2.1
    have hCb : C≤b := by rw [he] at hfit; exact hfit.1.2.2
    rw [he,Prod.dist_eq,Prod.dist_eq,dist_self,dist_self,Real.dist_eq] at hdist
    have hCnear : |C-b|<d/100 := ((le_max_right _ _).trans (le_max_right _ _)).trans_lt hdist
    have hCgt : a<C := by dsimp [d] at *; linarith [(abs_lt.mp hCnear).1]
    change R<‖(n:ℝ)*(C-b)‖ at hω
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos hn',abs_of_nonpos (sub_nonpos.mpr hCb)] at hω
    have hbig : R<(n:ℝ)*(b-C) := by linarith only [hω]
    have hClt : C<b := by
      by_contra! h; have he : C=b := le_antisymm hCb h
      rw [he,sub_self,mul_zero] at hbig
      exact hR.not_gt hbig
    have ht : M/(n:ℝ)≤b-C := by
      apply (div_le_iff₀ hn').mpr
      dsimp [R] at hbig
      nlinarith only [hbig,hd]
    have htw : b-C≤d/100 := by linarith [(abs_lt.mp hCnear).1]
    have hg := face_tail_grid_interpolate hab s hn ω hM (fun j ↦ hgrid j) ht htw
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    have hmax : ∀ t∈Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,C) := by
      intro t ht
      rw [← he]
      exact hfit.2.2.2 t (Ioo_subset_Icc_self ht)
    have hbr := heldEndpoints_count_bracket hn hCgt hClt x (fun i ↦ hx i)
      (fun i j hij ↦ Fin.ext (hinj hij)) hmax
    have hcount : countSet s (Ioi (b-(b-C))) n ω =
        ∑ i : Fin n, if C<x i then (1:ℝ) else 0 := by
      unfold countSet
      rw [← Fin.sum_univ_eq_sum_range (fun i ↦ (Ioi (b-(b-C))).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
      simp [x,Set.indicator_apply]
    rw [hcount] at hg
    have hsmall : (95/100:ℝ)*(n:ℝ)*(b-C)/d≤1 := by
      have h1 := hg.1
      rw [show (195/100:ℝ)*(n:ℝ)*(b-C)/(b-a) = (195/100:ℝ)*((n:ℝ)*(b-C)/(b-a)) by ring] at h1
      dsimp [d]
      rw [show (95/100:ℝ)*(n:ℝ)*(b-C)/(b-a) = (95/100:ℝ)*((n:ℝ)*(b-C)/(b-a)) by ring]
      linarith only [h1,(abs_le.mp hbr).2]
    have hu := (div_le_iff₀ hd).mp hsmall
    dsimp [R] at hbig
    nlinarith only [hu,hbig,hM,hd]
  exact (measure_mono_ae hsub).trans_lt ((measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hG hbad'))

end Asymptotics.Endpoint.Triang
end
