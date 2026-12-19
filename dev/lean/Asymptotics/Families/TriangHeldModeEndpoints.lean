module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TriangHeldEndpointSupport
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangLimit

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators
namespace Asymptotics.Endpoint.Triang

open Edge.Gaussian (fixed_curvature_cutoff two_scale_inverse_change secant_square_bound inverse_linearization_point)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {p : Param}

def TruthCompetitive (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n>0,∀ᵐ ω ∂P, m.estimate n ω∈domain ∧
    likelihood (fun i : Fin n ↦ s.obs i ω) p ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω)

def HeldModeDomain (c : ℝ) : Set Param := {q | q∈domain ∧ q.2.2=c}

def HeldModeGlobalFits (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n>0,∀ᵐ ω ∂P, m.estimate n ω∈HeldModeDomain p.2.2 ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (HeldModeDomain p.2.2) (m.estimate n ω)

theorem heldMode_competitive (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : HeldModeGlobalFits s m) : TruthCompetitive s m := by
  intro n hn
  filter_upwards [hm n hn] with ω hw
  exact ⟨hw.1.1,hw.2 ⟨⟨ha.trans hb,ha.le,hb.le⟩,rfl⟩⟩

theorem competitive_compact_containment {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : TruthCompetitive s m) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ K := by
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  let f := fun x ↦ (density (a,b,c) x)⁻¹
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
  have hleft : 0 < ν.real (Ioc a ((a+c)/2)) := by
    change 0 < (law (a,b,c)).real (Ioc a ((a+c)/2))
    rw [Measure.real,left_mass (p := (a,b,c)) ha hb (by linarith) (by linarith)]
    apply ENNReal.toReal_pos
    · apply ENNReal.ofReal_ne_zero_iff.mpr
      unfold leftSlope
      exact div_pos (mul_pos (div_pos (by norm_num) (mul_pos (by linarith) (by linarith)))
        (sq_pos_of_ne_zero (by linarith))) (by norm_num)
    · exact ENNReal.ofReal_ne_top
  have hright : 0 < ν.real (Ioc ((b+c)/2) b) := by
    change 0 < (law (a,b,c)).real (Ioc ((b+c)/2) b)
    rw [Measure.real,right_mass (p := (a,b,c)) ha hb (by linarith) (by linarith)]
    apply ENNReal.toReal_pos
    · apply ENNReal.ofReal_ne_zero_iff.mpr
      unfold rightSlope
      exact div_pos (mul_pos (div_pos (by norm_num) (mul_pos (by linarith) (by linarith)))
        (sq_pos_of_ne_zero (by linarith))) (by norm_num)
    · exact ENNReal.ofReal_ne_top
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a < x ∧ x < b) (by fun_prop)).mpr
      (law_support (p := (a,b,c)) ha hb)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ domain ∧
      likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,c) ≤
        likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun _ h ↦ (hn h).elim
  have hmean := s.empiricalMean_tendsto_ae (show Measurable f from (density_measurable _).inv)
    (reciprocal_integrable (p := (a,b,c)) ha hb)
  filter_upwards [hsupp,hmax,hmean,band_eventually_hit s measurableSet_Ioc hleft,
    band_eventually_hit s measurableSet_Ioc hright] with ω hw hmax' hmean' hL hR
  have hu : (∫ x, f x ∂ν) < |(∫ x, f x ∂ν)|+1 := by linarith [le_abs_self (∫ x, f x ∂ν)]
  filter_upwards [eventually_gt_atTop (0:ℕ),hL,hR,hmean'.eventually (Iio_mem_nhds hu)] with n hn hL' hR' hmean''
  let q := m.estimate n ω
  have hq := (hmax' n hn).1
  have hqmax := (hmax' n hn).2
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,c) ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hqmax
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ interior_density_positive
      (p := (a,b,c)) ha hb (hw i).1 (hw i).2).trans_le hcompare
  have hfeas (i : Fin n) := feasible_of_positive hpos i
  have hwidth := width_bound hn (p := (a,b,c)) ha hb (fun i ↦ hw i) hq hcompare
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (density (a,b,c) (s.obs i ω))⁻¹)] at hwidth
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
    change a < s.obs i ω ∧ s.obs i ω ≤ (a+c)/2 at hi
    change (b+c)/2 < s.obs j ω ∧ s.obs j ω ≤ b at hj
    dsimp [l]
    linarith [hfi.1,hfj.2,hi.2,hj.1]
  have hobs := hw i
  have hbox : a-H ≤ q.1 ∧ q.2.1 ≤ b+H := by
    exact ⟨by linarith [hfi.2,hobs.1],by linarith [hfi.1,hobs.2]⟩
  exact ⟨⟨⟨hbox.1, hq.1.le.trans hbox.2⟩,
    ⟨hbox.1.trans hq.1.le,hbox.2⟩,
    ⟨hbox.1.trans hq.2.1,hq.2.2.trans hbox.2⟩⟩,
    hlow,hq.2⟩

theorem competitive_consistency (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : TruthCompetitive s m) : Consistent P m.estimate p := by
  let := law_probability ha hb
  obtain ⟨K,hK,hdom,hcont⟩ := competitive_compact_containment ha hb s m hm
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
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo p.1 p.2.1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ p.1 < x ∧ x < p.2.1) (by fun_prop)).mpr
      (law_support ha hb)
  have hmax : ∀ᵐ ω ∂P, ∀ n > 0, m.estimate n ω ∈ domain ∧
      likelihood (fun i : Fin n ↦ s.obs i ω) p ≤
        likelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0 < n
    · exact (hm n hn).mono fun ω hw _ ↦ hw
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  let G (n : ℕ) : Set Ω := {ω | m.estimate n ω ∈ Metric.ball p ε}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact ((m.measurable_estimate n) Metric.isOpen_ball.measurableSet).nullMeasurableSet
    · filter_upwards [hcont,hall,henv,hsupp,hmax] with ω hSω hω henv' hx hmax'
      have hgood : ∀ᶠ n in atTop, ∀ i : F, empiricalMean s (g i) n ω < 1 :=
        eventually_all.mpr fun i ↦ (hω i).eventually (Iio_mem_nhds (hgap i))
      filter_upwards [hSω,hgood,eventually_gt_atTop (0:ℕ)] with n hnS hng hn
      by_contra hnot
      have hA : m.estimate n ω ∈ A := ⟨hnS,hnot⟩
      obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hA)
      obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
      let q := m.estimate n ω
      have hcompare : likelihood (fun j : Fin n ↦ s.obs j ω) p ≤
          likelihood (fun j : Fin n ↦ s.obs j ω) q :=
        (hmax' n hn).2
      have hsum := sqrt_ratio_competitive ha hb (fun j ↦ hx j) (hmax' n hn).1 hcompare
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

theorem heldMode_consistent (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : HeldModeGlobalFits s m) : Consistent P m.estimate p :=
  competitive_consistency ha hb s m (heldMode_competitive ha hb s m hm)


theorem heldMode_left_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : IsMaxOn (likelihood x) (HeldModeDomain c) (a,b,c)) :
    (∑ i,leftRem (a,b,c) (x i)) = ∑ i,(x i-a)⁻¹ := by
  let f : ℝ → ℝ := fun t ↦ ∑ i, Real.log (density (t,b,c) (x i))
  have hD : HasDerivAt f (∑ i,(leftRem (a,b,c) (x i)-(x i-a)⁻¹)) a := by
    have h := HasDerivAt.sum (u := Finset.univ) fun i _ ↦ endpoint_log_derivative ha hb (hx i).1 (hx i).2
    convert h using 1
    funext t
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMax f a := by
    have hnear : ∀ᶠ t : ℝ in 𝓝 a, ∀ i : Fin n, t<x i :=
      eventually_all.mpr fun i ↦ Iio_mem_nhds (hx i).1
    filter_upwards [Iio_mem_nhds ha,hnear] with t ht htx
    have ht' : t<c := ht
    have hcmp : likelihood x (t,b,c) ≤ likelihood x (a,b,c) :=
      hm ⟨⟨ht'.trans hb,ht'.le,hb.le⟩,rfl⟩
    have hpos (i : Fin n) := interior_density_positive (p := (t,b,c)) ht' hb (htx i) (hx i).2
    have hcpos (i : Fin n) := interior_density_positive (p := (a,b,c)) ha hb (hx i).1 (hx i).2
    have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos i) hcmp
    unfold likelihood at hlog
    rw [Real.log_prod (fun i _ ↦ (hpos i).ne'),Real.log_prod (fun i _ ↦ (hcpos i).ne')] at hlog
    exact hlog
  have h := hloc.hasDerivAt_eq_zero hD
  rw [Finset.sum_sub_distrib,sub_eq_zero] at h
  exact h

theorem heldMode_right_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : IsMaxOn (likelihood x) (HeldModeDomain c) (a,b,c)) :
    (∑ i,rightRem (a,b,c) (x i)) = ∑ i,(b-x i)⁻¹ := by
  let y := fun i : Fin n ↦ -x i
  have hy (i : Fin n) : -b < y i ∧ y i < -a := by dsimp [y]; constructor <;> linarith [(hx i).1,(hx i).2]
  have hmax : IsMaxOn (likelihood y) (HeldModeDomain (-c)) (-b,-a,-c) := by
    intro q hq
    rcases q with ⟨A,B,C⟩
    have hC : C = -c := hq.2
    have hq' := hq.1
    change A<B ∧ A≤C ∧ C≤B at hq'
    have hd : (-B,-A,-C) ∈ domain := ⟨by linarith [hq'.1],by linarith [hq'.2.2],by linarith [hq'.2.1]⟩
    have he : likelihood y (A,B,C)=likelihood x (-B,-A,-C) := by
      unfold likelihood y
      apply Finset.prod_congr rfl
      intro i _
      simpa using density_neg (-B) (-A) (-C) (x i)
    have he' : likelihood y (-b,-a,-c)=likelihood x (a,b,c) := by
      unfold likelihood y
      exact Finset.prod_congr rfl fun i _ ↦ density_neg a b c (x i)
    change likelihood y (A,B,C) ≤ likelihood y (-b,-a,-c)
    rw [he,he']
    exact hm ⟨hd,by change -C=c; linarith⟩
  have hh := heldMode_left_score_zero (a:=-b) (b:=-a) (c:=-c)
    (by linarith) (by linarith) y hy hmax
  have hrem (i : Fin n) : leftRem (-b,-a,-c) (y i)=rightRem (a,b,c) (x i) := by
    unfold leftRem rightRem y
    have h : -a- -b=b-a := by ring
    have h' : -c- -b=b-c := by ring
    have h'' : -x i- -b=b-x i := by ring
    rw [h,h',h'']
    by_cases hc : c≤x i
    · rw [ite_eq_left (by linarith),ite_eq_left hc]
    · rw [ite_eq_right (by linarith),ite_eq_right hc]
  simp_rw [hrem] at hh
  convert hh using 1
  apply Finset.sum_congr rfl
  intro i _
  dsimp [y]
  congr 1
  ring

theorem heldMode_fit_equations_ae (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : HeldModeGlobalFits s m)
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 ∧ q.2.2<q.2.1 →
      (∀ i ∈ Finset.range n, p.1<s.obs i ω ∧ s.obs i ω<p.2.1 ∧
          q.1<s.obs i ω ∧ s.obs i ω<q.2.1) ∧
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹) ∧
      (∑ i ∈ Finset.range n,rightRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(q.2.1-s.obs i ω)⁻¹) ∧
      q.2.2=p.2.2 := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo p.1 p.2.1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ p.1 < x ∧ x < p.2.1) (by fun_prop)).mpr
      (law_support ha hb)
  filter_upwards [hm n hn,hsupp,sample_no_ties ha hb s] with ω hfit hx hinj
  let q := m.estimate n ω
  dsimp only
  intro hq
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) p ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hfit.2 ⟨⟨ha.trans hb,ha.le,hb.le⟩,rfl⟩
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ interior_density_positive
      ha hb (hx i).1 (hx i).2).trans_le hcompare
  have hfeas (i : Fin n) : q.1 < s.obs i ω ∧ s.obs i ω < q.2.1 := by
    have h := feasible_of_positive hpos i
    have hne1 : s.obs i ω ≠ q.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_left hq.1 hq.2 le_rfl hq.1.le,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hne2 : s.obs i ω ≠ q.2.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_right hq.1 hq.2 hq.2.le le_rfl,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    exact ⟨lt_of_le_of_ne h.1 hne1.symm,lt_of_le_of_ne h.2 hne2⟩
  have hqmode : q.2.2=p.2.2 := hfit.1.2
  have hfit' : IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (HeldModeDomain q.2.2) q := by
    rw [hqmode]
    exact hfit.2
  have hleft := heldMode_left_score_zero hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas hfit'
  have hright := heldMode_right_score_zero hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas hfit'
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ leftRem q (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω-q.1)⁻¹)] at hleft
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ rightRem q (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ (q.2.1-s.obs i ω)⁻¹)] at hright
  exact ⟨fun i hi ↦ ⟨(hx i).1,(hx i).2,hfeas ⟨i,Finset.mem_range.mp hi⟩⟩,hleft,hright,hqmode⟩


theorem heldMode_localization_point {a b c A B C : ℝ} {n : ℕ}
    (ha : a<c) (hb : c<b) (hA : A<C) (hB : C<B)
    (x : ℕ → ℝ) (hmode : C=c)
    (hx : ∀ i ∈ Finset.range n,a<x i ∧ x i<b ∧ A<x i ∧ x i<B)
    {δ δa δb K U V J H r N : ℝ}
    (hδ : 0<δ) (hδa : 0<δa) (hδb : 0<δb)
    (hgap : δ≤c-a ∧ δ≤b-c ∧ δ≤C-A ∧ δ≤B-C)
    (hnear : |A-a|≤δa ∧ |B-b|≤δb ∧ (a+c)/2≤C ∧ C≤(b+c)/2)
    (hr : 0<r) (hN : 0<N) (hNr : N≤r)
    (hN2 : N^2=(n:ℝ)) (hK : 0<K) (hU : 0≤U) (hV : 0≤V)
    (hJ : 0<J) (hH : 0<H)
    (habsorb : 20/δ^2≤J)
    (hlarge : 2*V+8*U/δ^2 < H*K/r^2)
    (hleft : (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(x i-A)⁻¹)
    (hright : (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(B-x i)⁻¹)
    (hscoreA : |(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹)|≤V*r)
    (hscoreB : |(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹)|≤V*r)
    (hclearA : ∀ i ∈ Finset.range n,K/r≤x i-a)
    (hclearB : ∀ i ∈ Finset.range n,K/r≤b-x i)
    (hfixedA : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δa (x i-a))^2)
    (hfixedB : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δb (b-x i))^2)
    (hcritA : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(x i-a)⁻¹^2)
    (hcritB : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(b-x i)⁻¹^2) :
    r*|A-a|≤K ∧ r*|B-b|≤K ∧ N*|C-c|≤8*K+2*U := by
  let E := |A-a|+|B-b|
  let M := |C-c|
  have hE : 0≤E := by dsimp [E]; positivity
  have hM : 0≤M := abs_nonneg _
  have hw : 0<b-a := sub_pos.mpr (ha.trans hb)
  have hmode' : M≤4*E+2*U/N := by
    have hM0 : M=0 := by dsimp [M]; rw [hmode,sub_self,abs_zero]
    rw [hM0]
    positivity
  have htot : totalError (A,B,C) (a,b,c) ≤ 5*E+2*U/N := by
    change E+M≤_
    linarith
  have hrems := rem_sum_difference hδ (p:=(a,b,c)) (q:=(A,B,C))
    ⟨hgap.1,hgap.2.1⟩ ⟨hgap.2.2.1,hgap.2.2.2⟩ n x
  have hL := two_scale_inverse_change (d:=fun i ↦ x i-a) (z:=a-A)
    (fun i hi ↦ sub_pos.mpr (hx i hi).1)
    (fun i hi ↦ by linarith [(hx i hi).2.2.1])
    hδa hJ.le hH.le (div_pos hK hr) (by simpa [abs_sub_comm] using hnear.1)
    hclearA hfixedA hcritA
  have hR := two_scale_inverse_change (d:=fun i ↦ b-x i) (z:=B-b)
    (fun i hi ↦ sub_pos.mpr (hx i hi).2.1)
    (fun i hi ↦ by linarith [(hx i hi).2.2.2])
    hδb hJ.le hH.le (div_pos hK hr) hnear.2.1 hclearB hfixedB hcritB
  have hLe : (fun i ↦ (x i-a+(a-A))⁻¹)=(fun i ↦ (x i-A)⁻¹) := by
    funext i; congr 1; ring
  have hRe : (fun i ↦ (b-x i+(B-b))⁻¹)=(fun i ↦ (B-x i)⁻¹) := by
    funext i; congr 1; ring
  rw [hLe,←hleft,abs_sub_comm a A] at hL
  rw [hRe,←hright] at hR
  have hLU : |(∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-
        (∑ i ∈ Finset.range n,(x i-a)⁻¹)| ≤ (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rw [show (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹) =
      ((∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i)))+
      ((∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-(∑ i ∈ Finset.range n,(x i-a)⁻¹)) by ring]
    exact (abs_add_le _ _).trans (add_le_add hrems.1 hscoreA)
  have hRU : |(∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-
        (∑ i ∈ Finset.range n,(b-x i)⁻¹)| ≤ (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rw [show (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹) =
      ((∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i)))+
      ((∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-(∑ i ∈ Finset.range n,(b-x i)⁻¹)) by ring]
    exact (abs_add_le _ _).trans (add_le_add hrems.2 hscoreB)
  have hLower := add_le_add (hL.trans hLU) (hR.trans hRU)
  have hcoeff : (n:ℝ)*4*totalError (A,B,C) (a,b,c)/δ^2 ≤ J*(n:ℝ)*E+8*U/δ^2*N := by
    have hh := mul_le_mul_of_nonneg_left htot (show 0≤(n:ℝ)*4/δ^2 by positivity)
    have he : (n:ℝ)*4/δ^2*(5*E+2*U/N) =
        (20/δ^2)*(n:ℝ)*E+8*U/δ^2*N := by rw [←hN2]; field_simp; ring
    rw [he] at hh
    have h := mul_le_mul_of_nonneg_right habsorb (mul_nonneg (Nat.cast_nonneg n) hE)
    ring_nf at hh h ⊢
    linarith only [hh,h]
  have hmin : H*(min |A-a| (K/r)+min |B-b| (K/r)) ≤ 2*V*r+8*U/δ^2*N := by
    change J*(n:ℝ)*|A-a|+H*min |A-a| (K/r)+
      (J*(n:ℝ)*|B-b|+H*min |B-b| (K/r)) ≤
      ((n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r)+
      ((n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r) at hLower
    dsimp [E] at hcoeff
    ring_nf at hLower hcoeff ⊢
    linarith only [hLower,hcoeff]
  have hlarge' : (2*V+8*U/δ^2)*r < H*(K/r) := by
    rw [show H*K/r^2=(H*(K/r))/r by ring] at hlarge
    exact (lt_div_iff₀ hr).mp hlarge
  have hsmallA : |A-a|≤K/r := by
    by_contra! hn
    rw [min_eq_right hn.le] at hmin
    have h0 := mul_nonneg hH.le (le_min (abs_nonneg (B-b)) (div_nonneg hK.le hr.le))
    have h1 := mul_le_mul_of_nonneg_left hNr (show 0≤8*U/δ^2 by positivity)
    nlinarith only [hmin,h0,h1,hlarge']
  have hsmallB : |B-b|≤K/r := by
    by_contra! hn
    rw [min_eq_right hn.le] at hmin
    have h0 := mul_nonneg hH.le (le_min (abs_nonneg (A-a)) (div_nonneg hK.le hr.le))
    have h1 := mul_le_mul_of_nonneg_left hNr (show 0≤8*U/δ^2 by positivity)
    nlinarith only [hmin,h0,h1,hlarge']
  have h1 := (le_div_iff₀ hr).mp hsmallA
  have h2 := (le_div_iff₀ hr).mp hsmallB
  refine ⟨by linarith [mul_comm r |A-a|],by linarith [mul_comm r |B-b|],?_⟩
  have hN1 := mul_le_mul_of_nonneg_left hmode' hN.le
  have hN2' := mul_le_mul_of_nonneg_right hNr hE
  have hEq : N*(2*U/N)=2*U := by field_simp
  dsimp [E,M] at hN1 hN2'
  nlinarith only [hN1,hN2',hEq,h1,h2]


set_option maxHeartbeats 600000 in
theorem heldMode_localization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : HeldModeGlobalFits s m) (hc : Consistent P m.estimate p) :
    BoundedInProbability P (scaledError m p) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let r := rate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let W := b-a
  have hW : 0<W := sub_pos.mpr (ha.trans hb)
  let δ := min (c-a) (b-c)/4
  have hδ : 0<δ := div_pos (lt_min (sub_pos.mpr ha) (sub_pos.mpr hb)) (by norm_num)
  have hδ1 : 4*δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδ2 : 4*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  let J := 20/δ^2+1
  have hJ : 0<J := by dsimp [J]; positivity
  let ka := 1/((b-a)*(c-a))
  let kb := 1/((b-a)*(b-c))
  have hka : 0<ka := div_pos (by norm_num) (mul_pos hW (sub_pos.mpr ha))
  have hkb : 0<kb := div_pos (by norm_num) (mul_pos hW (sub_pos.mpr hb))
  let κ := min ka kb
  have hκ : 0<κ := lt_min hka hkb
  have hEdgeA := zero_left_edge (w:=b-a) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hEdgeB := zero_left_edge (w:=b-a) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  have hDensityA := zero_left_density (w:=b-a) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hDensityB := zero_left_density (w:=b-a) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  obtain ⟨δa,hδa,hfixedA⟩ := fixed_curvature_cutoff hEdgeA hDensityA (leftSample s) J hJ
  obtain ⟨δb,hδb,hfixedB⟩ := fixed_curvature_cutoff hEdgeB hDensityB (rightSample s) J hJ
  let ρ := min δ (min δa δb)
  have hρ : 0<ρ := lt_min hδ (lt_min hδa hδb)
  have hρδ : ρ≤δ := min_le_left _ _
  have hρa : ρ≤δa := (min_le_right _ _).trans (min_le_left _ _)
  have hρb : ρ≤δb := (min_le_right _ _).trans (min_le_right _ _)
  let LA n ω := Edge.score (law (0,b-a,c-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  let LB n ω := Edge.score (law (0,b-a,b-c)) 2 (r n) n (fun i ↦ b-s.obs i ω) 0
  have hLA : BoundedInProbability P LA := by
    apply boundedInProbability_of_limit (left_critical_score ha hb s 0)
  have hLB : BoundedInProbability P LB := by
    apply boundedInProbability_of_limit (right_critical_score ha hb s 0)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨Va,hVa,hVaTail⟩ := hLA ((η/2)/2) hη4
  obtain ⟨Vb,hVb,hVbTail⟩ := hLB ((η/2)/2) hη4
  let V := max Va Vb+1
  have hV : 0≤V := by dsimp [V]; linarith [le_max_left Va Vb]
  let U : ℝ := 0
  have hU : 0≤U := by unfold U; norm_num
  let K := (2*V+8*U/δ^2+1)/(κ/8)
  have hK : 0<K := by dsimp [K]; positivity
  let bound := 8*K+2*U
  refine ⟨bound,by dsimp [bound]; positivity,?_⟩
  let Anear n := {ω | ρ≤dist (m.estimate n ω) (a,b,c)}
  have hNear : Tendsto (fun n ↦ P (Anear n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hc) ρ hρ
  let RA n ω := ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω
  let RB n ω := ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω
  let Arem n := {ω | 1≤|RA n ω|}
  let Brem n := {ω | 1≤|RB n ω|}
  have hremA : Tendsto (fun n ↦ P (Arem n)) atTop (𝓝 0) := by
    simpa only [Arem,RA,LA,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).1 1 (by norm_num))
  have hremB : Tendsto (fun n ↦ P (Brem n)) atTop (𝓝 0) := by
    simpa only [Brem,RB,LB,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).2 1 (by norm_num))
  let Afixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δa (s.obs i ω-a))^2)<4*J*(n:ℝ)}
  let Bfixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δb (b-s.obs i ω))^2)<4*J*(n:ℝ)}
  have hfixedA' : Tendsto (fun n ↦ P (Afixed n)) atTop (𝓝 0) := hfixedA
  have hfixedB' : Tendsto (fun n ↦ P (Bfixed n)) atTop (𝓝 0) := hfixedB
  let Acrit n := {ω | (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2}
  let Bcrit n := {ω | (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2<κ/2}
  have hcritA : Tendsto (fun n ↦ P (Acrit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (left_square_lln ha hb s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [min_le_left ka kb])]
    linarith [min_le_left ka kb]
  have hcritB : Tendsto (fun n ↦ P (Bcrit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (right_square_lln ha hb s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [min_le_right ka kb])]
    linarith [min_le_right ka kb]
  let Aclear n := {ω | ∃ i : Fin n,s.obs i ω-a≤K/r n}
  let Bclear n := {ω | ∃ i : Fin n,b-s.obs i ω≤K/r n}
  have hclearA : Tendsto (fun n ↦ P (Aclear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeA (leftSample s) K hK)
  have hclearB : Tendsto (fun n ↦ P (Bclear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeB (rightSample s) K hK)
  let Bad n := Anear n ∪ (Arem n ∪ (Brem n ∪ (Afixed n ∪ (Bfixed n ∪
    (Acrit n ∪ (Bcrit n ∪ (Aclear n ∪ Bclear n)))))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hNear (vanishing_union hremA (vanishing_union hremB
      (vanishing_union hfixedA' (vanishing_union hfixedB' (vanishing_union hcritA
        (vanishing_union hcritB (vanishing_union hclearA hclearB)))))))
  let SbadA n := {ω | Va<‖LA n ω‖}
  let SbadB n := {ω | Vb<‖LB n ω‖}
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_ge_atTop (2:ℕ),hVaTail,hVbTail,
    hBad.eventually (Iio_mem_nhds hη2),hlog.eventually (eventually_gt_atTop (max 1 (8*J/κ)))] with
      n hn hsa hsb hbad hlogn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hN : 0<N n := Real.sqrt_pos.mpr hn'
  have hlog1 : 1<Real.log (n:ℝ) := (le_max_left _ _).trans_lt hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hr2 : (r n)^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn'.le (by linarith))
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
  have hNr : N n≤r n := Real.sqrt_le_sqrt (by nlinarith)
  have hN1 : 1≤N n := by
    change 1≤Real.sqrt (n:ℝ)
    rw [← Real.sqrt_one]
    exact Real.sqrt_le_sqrt (by exact_mod_cast (show 1≤n by omega))
  have hsub : {ω | bound<‖scaledError m (a,b,c) n ω‖} ≤ᵐ[P]
      (SbadA n ∪ SbadB n) ∪ Bad n := by
    filter_upwards [heldMode_fit_equations_ae ha hb s m hm hn0] with ω hEq
    intro hbadfit
    by_contra hnot
    have hnS : ω∉(SbadA n ∪ SbadB n) ∧ ω∉Bad n := by
      exact ⟨fun h ↦ hnot (Or.inl h),fun h ↦ hnot (Or.inr h)⟩
    have hgood : ω∉Anear n ∧ ω∉Arem n ∧ ω∉Brem n ∧ ω∉Afixed n ∧ ω∉Bfixed n ∧
        ω∉Acrit n ∧ ω∉Bcrit n ∧ ω∉Aclear n ∧ ω∉Bclear n := by
      simpa only [Bad,mem_union,not_or] using hnS.2
    let q := m.estimate n ω
    have hnear : dist q (a,b,c)<ρ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    have hna := abs_lt.mp hnear.1
    have hnb := abs_lt.mp hnear.2.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap1 : δ≤q.2.2-q.1 := by linarith [hna.2,hnc.1]
    have hgap2 : δ≤q.2.1-q.2.2 := by linarith [hnb.1,hnc.2]
    have hq1 : q.1<q.2.2 := by linarith
    have hq2 : q.2.2<q.2.1 := by linarith
    have hEq' := hEq ⟨hq1,hq2⟩
    have hscoreA : |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n|≤V := by
      have h1 : |RA n ω|≤1 := (lt_of_not_ge hgood.2.1).le
      have h2 : |LA n ω|≤Va := le_of_not_gt (fun h ↦ hnS.1 (Or.inl h))
      change |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n+LA n ω|≤1 at h1
      have h := abs_sub (RA n ω) (LA n ω)
      rw [show RA n ω-LA n ω=((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n by dsimp [RA]; ring] at h
      dsimp [V]
      linarith [show |RA n ω|≤1 from (lt_of_not_ge hgood.2.1).le,le_max_left Va Vb]
    have hscoreB : |((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n|≤V := by
      have h1 : |RB n ω|≤1 := (lt_of_not_ge hgood.2.2.1).le
      have h2 : |LB n ω|≤Vb := le_of_not_gt (fun h ↦ hnS.1 (Or.inr h))
      have h := abs_sub (RB n ω) (LB n ω)
      rw [show RB n ω-LB n ω=((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n by dsimp [RB]; ring] at h
      dsimp [V]
      linarith [le_max_right Va Vb]
    rw [abs_div,abs_of_pos hr] at hscoreA hscoreB
    have hH : 0<(κ/8)*(r n)^2 := mul_pos (by positivity) (sq_pos_of_pos hr)
    have hJcrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤κ/2*(r n)^2 := by
      rw [hr2]
      have h := (div_lt_iff₀ hκ).mp ((le_max_right 1 (8*J/κ)).trans_lt hlogn)
      have h' := mul_le_mul_of_nonneg_right h.le hn'.le
      change 8*J*(n:ℝ) ≤ Real.log (n:ℝ)*κ*(n:ℝ) at h'
      nlinarith only [h']
    have hCritA : 2*(J*(n:ℝ)+(κ/8)*(r n)^2) ≤ ∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.2.2.1))
    have hCritB : 2*(J*(n:ℝ)+(κ/8)*(r n)^2) ≤ ∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.2.2.2.1))
    have hlarge : 2*V+8*U/δ^2 < ((κ/8)*(r n)^2)*K/(r n)^2 := by
      rw [show ((κ/8)*(r n)^2)*K/(r n)^2=(κ/8)*K by field_simp]
      dsimp [K]
      field_simp [hκ.ne']
      <;> nlinarith
    have hh := heldMode_localization_point ha hb hq1 hq2 (fun i ↦ s.obs i ω) hEq'.2.2.2
      hEq'.1 hδ hδa hδb ⟨by linarith,by linarith,hgap1,hgap2⟩
      ⟨hnear.1.le.trans hρa,hnear.2.1.le.trans hρb,by linarith,by linarith⟩
      hr hN hNr hN2 hK hU hV hJ hH (by dsimp [J]; linarith) hlarge
      hEq'.2.1 hEq'.2.2.1 ((div_le_iff₀ hr).mp hscoreA) ((div_le_iff₀ hr).mp hscoreB)
      (fun i hi ↦ (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le)
      (fun i hi ↦ (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le)
      (le_of_not_gt hgood.2.2.2.1) (le_of_not_gt hgood.2.2.2.2.1) hCritA hCritB
    have hnorm : ‖scaledError m (a,b,c) n ω‖≤bound := by
      unfold scaledError
      rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,
        abs_mul,abs_mul,abs_mul,abs_of_pos hr,abs_of_pos hN]
      exact max_le (hh.1.trans (by dsimp [bound]; linarith)) (max_le
        (hh.2.1.trans (by dsimp [bound]; linarith)) hh.2.2)
    exact not_lt_of_ge hnorm hbadfit
  have hS : P (SbadA n∪SbadB n)<η/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hsa hsb
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hS hbad



noncomputable def heldModeError (m : EstimatorSequence Ω Param) (p : Param)
    (n : ℕ) (ω : Ω) : ℝ×ℝ :=
  ((scaledError m p n ω).1,(scaledError m p n ω).2.1)

noncomputable def heldModeOracle (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) : ℝ×ℝ :=
  ((oracleVector s n ω).1,(oracleVector s n ω).2.1)

set_option maxHeartbeats 1000000 in
theorem heldMode_endpoint_linearization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : HeldModeGlobalFits s m) (hc : Consistent P m.estimate p)
    (ht : BoundedInProbability P (scaledError m p)) :
    TendstoInMeasure P (fun n ω ↦ heldModeError m p n ω-heldModeOracle s n ω)
      atTop (fun _ ↦ 0) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let := law_probability (p:=(a,b,c)) ha hb
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let W := b-a
  let ka := 1/(W*(c-a))
  let kb := 1/(W*(b-c))
  let M := max ka kb
  let κ := min ka kb
  let δ := min (c-a) (b-c)/4
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let r := rate
  have hW : 0<W := sub_pos.mpr (ha.trans hb)
  have hka : 0<ka := by dsimp [ka,W]; positivity
  have hkb : 0<kb := by dsimp [kb,W]; positivity
  have hM : 0<M := lt_of_lt_of_le hka (le_max_left _ _)
  have hκ : 0<κ := lt_min hka hkb
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hδa : 4*δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδb : 4*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  have hEdgeA := zero_left_edge (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hEdgeB := zero_left_edge (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let LA n ω := Edge.score (law (0,b-a,c-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  let LB n ω := Edge.score (law (0,b-a,b-c)) 2 (r n) n (fun i ↦ b-s.obs i ω) 0
  let RA n ω := ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω
  let RB n ω := ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω
  have hNinf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := by
    have hh := (Real.tendsto_sqrt_atTop.comp hlog).inv_tendsto_atTop
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hp : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [N,r,rate,Function.comp_def] at *
    rw [Real.sqrt_mul hp.le]
    field_simp [Real.sqrt_pos.mpr hp |>.ne']
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K0,hK0,hTail⟩ := ht (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let D := K*(2*(M+1)+1)+2
  have hD : 0<D := by dsimp [D]; positivity
  let t := min (1/2) (ε*κ/(4*D))
  have ht0 : 0<t := by dsimp [t]; positivity
  have ht2 : t≤1/2 := min_le_left _ _
  have htD : t*D≤ε*κ/4 := by
    have hh := (le_div_iff₀ (show 0<4*D by positivity)).mp (min_le_right (1/2:ℝ) (ε*κ/(4*D)))
    linarith only [hh]
  let Near n := {ω | δ≤dist (m.estimate n ω) (a,b,c)}
  let RemA n := {ω | t≤|RA n ω|}
  let RemB n := {ω | t≤|RB n ω|}
  let CritA n := {ω | t≤|(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka|}
  let CritB n := {ω | t≤|(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb|}
  let ClearA n := {ω | ∃ i : Fin n,s.obs i ω-a≤(K/t)/r n}
  let ClearB n := {ω | ∃ i : Fin n,b-s.obs i ω≤(K/t)/r n}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hc) δ hδ
  have hnRemA : Tendsto (fun n ↦ P (RemA n)) atTop (𝓝 0) := by
    simpa only [RemA,RA,LA,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).1 t ht0)
  have hnRemB : Tendsto (fun n ↦ P (RemB n)) atTop (𝓝 0) := by
    simpa only [RemB,RB,LB,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).2 t ht0)
  have hnCritA : Tendsto (fun n ↦ P (CritA n)) atTop (𝓝 0) := by
    simpa only [CritA,r,rate,ka,W,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (left_square_lln ha hb s) t ht0)
  have hnCritB : Tendsto (fun n ↦ P (CritB n)) atTop (𝓝 0) := by
    simpa only [CritB,r,rate,kb,W,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (right_square_lln ha hb s) t ht0)
  have hnClearA : Tendsto (fun n ↦ P (ClearA n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeA (leftSample s) (K/t) (div_pos hK ht0))
  have hnClearB : Tendsto (fun n ↦ P (ClearB n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeB (rightSample s) (K/t) (div_pos hK ht0))
  let Bad n := Near n ∪ (RemA n ∪ (RemB n ∪ (CritA n ∪ (CritB n ∪
       (ClearA n ∪ ClearB n)))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnRemA (vanishing_union hnRemB
      (vanishing_union hnCritA (vanishing_union hnCritB
        (vanishing_union hnClearA hnClearB)))))
  filter_upwards [eventually_ge_atTop (2:ℕ),hTail,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (1:ℝ)),
    hratio.eventually (Iio_mem_nhds (show 0<t*δ^2/(6*K) by positivity))] with n hn htail hbad hlogn hrat
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hN : 0<N n := Real.sqrt_pos.mpr hn'
  have hlog1 : 1<Real.log (n:ℝ) := hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
  have hNr : N n≤r n := Real.sqrt_le_sqrt (by nlinarith only [mul_le_mul_of_nonneg_left hlog1.le hn'.le])
  have hsub : {ω | ε≤‖heldModeError m (a,b,c) n ω-heldModeOracle s n ω-0‖} ≤ᵐ[P]
      ({ω | K0<‖scaledError m (a,b,c) n ω‖} ∪ Bad n) := by
    filter_upwards [heldMode_fit_equations_ae ha hb s m hm hn0] with ω heq
    intro hfail
    by_contra hnot
    have hgood : ω∉Near n ∧ ω∉RemA n ∧ ω∉RemB n ∧ ω∉CritA n ∧
        ω∉CritB n ∧ ω∉ClearA n ∧ ω∉ClearB n := by
      have hh : ω∉Bad n := fun h ↦ hnot (Or.inr h)
      simpa only [Bad,mem_union,not_or] using hh
    let q := m.estimate n ω
    have hnear : dist q (a,b,c)<δ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<δ ∧ |q.2.1-b|<δ ∧ |q.2.2-c|<δ at hnear
    have hna := abs_lt.mp hnear.1
    have hnb := abs_lt.mp hnear.2.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap1 : δ≤q.2.2-q.1 := by linarith only [hna.2,hnc.1,hδa,hδ]
    have hgap2 : δ≤q.2.1-q.2.2 := by linarith only [hnb.1,hnc.2,hδb,hδ]
    have hq1 : q.1<q.2.2 := by linarith only [hgap1,hδ]
    have hq2 : q.2.2<q.2.1 := by linarith only [hgap2,hδ]
    have heq' := heq ⟨hq1,hq2⟩
    have hbox : ‖scaledError m (a,b,c) n ω‖≤K := (le_of_not_gt (fun hh ↦ hnot (Or.inl hh))).trans (by dsimp [K]; linarith)
    unfold scaledError at hbox
    rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,
      abs_mul,abs_mul,abs_mul,abs_of_pos hr,abs_of_pos hN,max_le_iff,max_le_iff] at hbox
    have hBA : |q.1-a|≤K/r n := (le_div_iff₀ hr).mpr (by linarith only [hbox.1])
    have hBB : |q.2.1-b|≤K/r n := (le_div_iff₀ hr).mpr (by linarith only [hbox.2.1])
    have hBC : |q.2.2-c|≤K/N n := (le_div_iff₀ hN).mpr (by linarith only [hbox.2.2])
    have htot : totalError q (a,b,c)≤3*K/N n := by
      have h := div_le_div_of_nonneg_left hK.le hN hNr
      change |q.1-a|+|q.2.1-b|+|q.2.2-c|≤3*K/N n
      rw [show 3*K/N n=3*(K/N n) by ring]
      linarith only [hBA,hBB,hBC,h]
    have hpδ : δ≤((a,b,c):Param).2.2-((a,b,c):Param).1 ∧ δ≤((a,b,c):Param).2.1-((a,b,c):Param).2.2 := by
      change δ≤c-a ∧ δ≤b-c
      exact ⟨by linarith only [hδa,hδ],by linarith only [hδb,hδ]⟩
    have hrem := rem_sum_difference hδ hpδ
      ⟨hgap1,hgap2⟩ n (fun i ↦ s.obs i ω)
    have hsmallRem : (n:ℝ)*(2*totalError q (a,b,c)/δ^2)/r n≤t := by
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hh' := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh hn'.le) hr.le
      refine hh'.trans ?_
      have he : (n:ℝ)*(2*(3*K/N n)/δ^2)/r n=(6*K/δ^2)*(N n/r n) := by
        rw [← hN2]
        field_simp [hN.ne']
        <;> ring
      rw [he]
      have ht' := (lt_div_iff₀ (show 0<6*K by positivity)).mp hrat
      rw [show 6*K/δ^2*(N n/r n)=(6*K*(N n/r n))/δ^2 by ring]
      apply (div_le_iff₀ (sq_pos_of_pos hδ)).mpr
      nlinarith only [ht']
    have hclearA (i : ℕ) (hi : i∈Finset.range n) : K/r n≤t*(s.obs i ω-a) := by
      have hh : (K/t)/r n < s.obs i ω-a :=
        lt_of_not_ge (fun hh ↦ hgood.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have he := (div_lt_iff₀ ht0).mp (show K/r n/t < s.obs i ω-a by rwa [div_right_comm])
      linarith only [he]
    have hclearB (i : ℕ) (hi : i∈Finset.range n) : K/r n≤t*(b-s.obs i ω) := by
      have hh : (K/t)/r n < b-s.obs i ω :=
        lt_of_not_ge (fun hh ↦ hgood.2.2.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have he := (div_lt_iff₀ ht0).mp (show K/r n/t < b-s.obs i ω by rwa [div_right_comm])
      linarith only [he]
    have hcritA : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka|≤t :=
      (lt_of_not_ge hgood.2.2.2.1).le
    have hcritB : |(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb|≤t :=
      (lt_of_not_ge hgood.2.2.2.2.1).le
    have hqA := secant_square_bound hr ht0.le ht2 (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).1)
      (z:=a-q.1) (fun i hi ↦ (by rw [abs_sub_comm]; exact hBA.trans (hclearA i hi)))
    have hqB := secant_square_bound hr ht0.le ht2 (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).2.1)
      (z:=q.2.1-b) (fun i hi ↦ hBB.trans (hclearB i hi))
    have hcoefA : |(∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-ka|≤t*(2*(M+1)+1) := by
      have hh := abs_sub_le ((∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2)
        ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2) ka
      have hq := (abs_le.mp hcritA).2
      have hq' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2≤M+1 by
        linarith only [hq,le_max_left ka kb,ht2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hqA,hcritA,hq']
    have hcoefB : |(∑ i ∈ Finset.range n,((b-s.obs i ω)*(b-s.obs i ω+(q.2.1-b)))⁻¹)/(r n)^2-kb|≤t*(2*(M+1)+1) := by
      have hh := abs_sub_le ((∑ i ∈ Finset.range n,((b-s.obs i ω)*(b-s.obs i ω+(q.2.1-b)))⁻¹)/(r n)^2)
        ((∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2) kb
      have hq := (abs_le.mp hcritB).2
      have hq' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2≤M+1 by
        linarith only [hq,le_max_right ka kb,ht2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hqB,hcritB,hq']
    have hlinA := inverse_linearization_point hr hka (z:=a-q.1) (S:=LA n ω)
      (R0:=∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))
      (R1:=∑ i ∈ Finset.range n,leftRem q (s.obs i ω))
      (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).1) (fun i hi ↦ by linarith only [(heq'.1 i hi).2.2.1])
      (by rw [heq'.2.1]; congr 1; ext i; congr 1; ring)
    have hlinB := inverse_linearization_point hr hkb (z:=q.2.1-b) (S:=LB n ω)
      (R0:=∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))
      (R1:=∑ i ∈ Finset.range n,rightRem q (s.obs i ω))
      (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).2.1) (fun i hi ↦ by linarith only [(heq'.1 i hi).2.2.2])
      (by rw [heq'.2.2.1]; congr 1; ext i; congr 1; ring)
    have hRA : |RA n ω|≤t := (lt_of_not_ge hgood.2.1).le
    have hRB : |RB n ω|≤t := (lt_of_not_ge hgood.2.2.1).le
    have hmulA : |r n*(a-q.1)|≤K := by rw [abs_mul,abs_of_pos hr,abs_sub_comm]; exact hbox.1
    have hmulB : |r n*(q.2.1-b)|≤K := by rw [abs_mul,abs_of_pos hr]; exact hbox.2.1
    have hboundA : |r n*(a-q.1)-LA n ω/ka|≤ε/4 := by
      apply hlinA.trans
      apply (div_le_iff₀ hka).mpr
      have hh := mul_le_mul hmulA hcoefA (abs_nonneg _) hK.le
      have hrm := (div_le_div_of_nonneg_right hrem.1 hr.le).trans hsmallRem
      have hh' := mul_le_mul_of_nonneg_left (min_le_left ka kb) (show 0≤ε/4 by positivity)
      change |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω|≤t at hRA
      dsimp only [D] at htD
      nlinarith only [hh,hrm,hRA,htD,hh']
    have hboundB : |r n*(q.2.1-b)-LB n ω/kb|≤ε/4 := by
      apply hlinB.trans
      apply (div_le_iff₀ hkb).mpr
      have hh := mul_le_mul hmulB hcoefB (abs_nonneg _) hK.le
      have hrm := (div_le_div_of_nonneg_right hrem.2 hr.le).trans hsmallRem
      have hh' := mul_le_mul_of_nonneg_left (min_le_right ka kb) (show 0≤ε/4 by positivity)
      change |((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω|≤t at hRB
      dsimp only [D] at htD
      nlinarith only [hh,hrm,hRB,htD,hh']
    have haSlope : 2/leftSlope (a,b,c)=1/ka := by unfold leftSlope; dsimp [ka,W]; field_simp
    have hbSlope : 2/rightSlope (a,b,c)=1/kb := by unfold rightSlope; dsimp [kb,W]; field_simp
    change ε≤‖heldModeError m (a,b,c) n ω-heldModeOracle s n ω-0‖ at hfail
    rw [sub_zero] at hfail
    unfold heldModeError heldModeOracle scaledError oracleVector at hfail
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hfail
    change ε≤max |r n*(q.1-a)-(-(2/leftSlope (a,b,c))*LA n ω)|
      |r n*(q.2.1-b)-(2/rightSlope (a,b,c))*LB n ω| at hfail
    rw [haSlope,hbSlope] at hfail
    have ha' : |r n*(q.1-a)-(-(1/ka)*LA n ω)|=|r n*(a-q.1)-LA n ω/ka| := by rw [← abs_neg]; congr 1; ring
    have hb' : |r n*(q.2.1-b)-(1/kb)*LB n ω|=|r n*(q.2.1-b)-LB n ω/kb| := by congr 1; ring
    rw [ha',hb'] at hfail
    exact not_le_of_gt (max_lt (lt_of_le_of_lt hboundA (by linarith))
      (lt_of_le_of_lt hboundB (by linarith))) hfail
  apply le_of_lt
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hbad

/-- Both free endpoints have independent critical Gaussian limits when the
interior mode is fixed. -/
theorem heldMode_endpoints_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : HeldModeGlobalFits s m) :
    Consistent P m.estimate p ∧
    TendstoInDistribution (heldModeError m p) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (2/leftSlope p).toNNReal).prod
        (gaussianReal 0 (2/rightSlope p).toNNReal)) := by
  let f : Param → ℝ×ℝ := fun x ↦ (x.1,x.2.1)
  have hf : Continuous f := by unfold f; fun_prop
  have h := (joint_score_limit ha hb s).continuous_comp hf
  have hmap : (limitLaw p).map f =
      (gaussianReal 0 (2/leftSlope p).toNNReal).prod
        (gaussianReal 0 (2/rightSlope p).toNNReal) := by
    unfold limitLaw
    rw [show f=Prod.map id Prod.fst from rfl,
      ← Measure.map_prod_map _ _ measurable_id measurable_fst, Measure.map_id]
    simp
  have ho : TendstoInDistribution (heldModeOracle s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (2/leftSlope p).toNNReal).prod
        (gaussianReal 0 (2/rightSlope p).toNNReal)) := by
    refine ⟨h.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have heq : (limitLaw p).map (f ∘ id) =
      (gaussianReal 0 (2/leftSlope p).toNNReal).prod
        (gaussianReal 0 (2/rightSlope p).toNNReal) := by simpa only [Function.comp_id] using hmap
    have hh := h.tendsto
    have eq : (⟨(limitLaw p).map (f ∘ id), inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
        ⟨(gaussianReal 0 (2/leftSlope p).toNNReal).prod
          (gaussianReal 0 (2/rightSlope p).toNNReal), inferInstance⟩ := Subtype.ext heq
    rw [eq] at hh
    have hfun : ∀ n, heldModeOracle s n = f ∘ oracleVector s n := fun n ↦ rfl
    simp only [Measure.map_id] at ⊢
    apply hh.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext (congrArg (fun g ↦ P.map g) (hfun n).symm)
  have hc := heldMode_consistent ha hb s m hm
  refine ⟨hc,limit_of_sub_tendstoInMeasure ho (fun n ↦ ?_)
    (heldMode_endpoint_linearization ha hb s m hm hc
      (heldMode_localization ha hb s m hm hc))⟩
  unfold heldModeError scaledError
  have := m.measurable_estimate n
  fun_prop

end Asymptotics.Endpoint.Triang
end
