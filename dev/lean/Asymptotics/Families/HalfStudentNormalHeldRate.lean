module
public import Asymptotics.Families.HalfStudentNormalReported

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalHeldRate
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk
open TwoPieceStudentRegular (V)
open Twopiece2HalfJoint (studentLoss studentLoss_nonneg)
open HalfHeldCrossingRate (edgeSum edgeMean)

theorem loss_difference_lower {t u v : ℝ} (ht : 0≤t) (huv : v^2≤u^2) :
    (u^2-v^2)/(2*(1+t*u^2))≤studentLoss t u-studentLoss t v := by
  unfold studentLoss
  split
  · subst t
    ring_nf
    rfl
  rename_i ht0
  have ht' : 0<t := lt_of_le_of_ne ht (Ne.symm ht0)
  have hu : 0<1+t*u^2 := by positivity
  have hv : 0<1+t*v^2 := by positivity
  have hnon : 0≤t*(u^2-v^2)/(1+t*v^2) := by positivity [sub_nonneg.mpr huv]
  have h := log_lower hnon
  have he : 1+t*(u^2-v^2)/(1+t*v^2)=(1+t*u^2)/(1+t*v^2) := by field_simp; ring
  rw [he,log_div hu.ne' hv.ne'] at h
  have h' := mul_le_mul_of_nonneg_left h (show 0≤(1+t)/(2*t) by positivity)
  have he' : (1+t)/(2*t)*(t*(u^2-v^2)/(1+t*v^2)/((1+t*u^2)/(1+t*v^2)))=
      (1+t)*(u^2-v^2)/(2*(1+t*u^2)) := by field_simp [ht0,hu.ne',hv.ne']
  rw [he'] at h'
  have hh : (u^2-v^2)/(2*(1+t*u^2))≤(1+t)*(u^2-v^2)/(2*(1+t*u^2)) := by
    apply div_le_div_of_nonneg_right _ (by positivity)
    nlinarith [mul_nonneg ht (sub_nonneg.mpr huv)]
  linarith

/-- The lower inward side of the moving join costs linearly for
observations in a fixed positive band, uniformly over nearby
Student widths and shapes. -/
theorem outward_loss {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D)
    (hr : b/2≤q 2) (hr' : q 2≤2*b) (ht : q 3≤1/1000)
    (hd : -b≤q 0) (hd' : q 0≤0) {x : ℝ} (hx : x∈Icc b (2*b)) :
    (-q 0)/(5*b)≤studentLoss (q 3) (max (x-q 0) 0/q 2)-studentLoss (q 3) (x/q 2) := by
  have hR : 0<q 2 := (half_pos hb).trans_le hr
  have hx0 : 0<x := hb.trans_le hx.1
  rw [max_eq_left (by linarith)]
  let u := (x-q 0)/q 2
  let v := x/q 2
  have hv : 0≤v := div_nonneg hx0.le hR.le
  have hvu : v≤u := by dsimp [v,u]; gcongr; linarith
  have hu : 0≤u := hv.trans hvu
  have hsq : v^2≤u^2 := pow_le_pow_left₀ hv hvu 2
  have hu6 : u≤6 := by
    apply (div_le_iff₀ hR).mpr
    linarith [hx.2]
  have hu36 : u^2≤36 := by nlinarith [pow_le_pow_left₀ hu hu6 2]
  have hden : 1+q 3*u^2≤(5/4:ℝ) := by
    have hh := mul_le_mul ht hu36 (sq_nonneg u) (by norm_num : (0:ℝ)≤1/1000)
    linarith
  have hgain : 2*(-q 0)*x/(q 2)^2≤u^2-v^2 := by
    dsimp [u,v]
    rw [div_pow,div_pow,← sub_div]
    apply div_le_div_of_nonneg_right _ (sq_nonneg _)
    nlinarith [sq_nonneg (q 0)]
  have hscale : (q 2)^2≤(2*b)^2 := pow_le_pow_left₀ hR.le hr' 2
  have hA : (-q 0)/(2*b)≤u^2-v^2 := by
    apply le_trans _ hgain
    have hh : 2*(-q 0)*b/(2*b)^2≤2*(-q 0)*x/(q 2)^2 := by
      calc
        _ ≤ 2*(-q 0)*b/(q 2)^2 := div_le_div_of_nonneg_left (by positivity [neg_nonneg.mpr hd']) (by positivity) hscale
        _ ≤ _ := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hx.1 (by linarith : 0≤2*(-q 0))) (sq_nonneg _)
    convert hh using 1
    field_simp
  change _≤studentLoss (q 3) u-studentLoss (q 3) v
  apply le_trans _ (loss_difference_lower hq.2.2.2.1 hsq)
  have hh : ((-q 0)/(2*b))/(2*(5/4:ℝ))≤(u^2-v^2)/(2*(1+q 3*u^2)) := by
    calc
      _ ≤ ((-q 0)/(2*b))/(2*(1+q 3*u^2)) := div_le_div_of_nonneg_left (by positivity [neg_nonneg.mpr hd']) (by positivity [hq.2.2.2.1]) (by linarith)
      _ ≤ _ := div_le_div_of_nonneg_right hA (by positivity [hq.2.2.2.1])
  convert hh using 1 <;> ring

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def edgeContrast {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  ∑ i∈Finset.range n,(-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
      studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
      studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1))

theorem fit_density_pos {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    {q : V} (hf : fit s n ω q) (i : ℕ) (hi : i∈Finset.range n) : 0<density (s.obs i ω) q := by
  apply lt_of_le_of_ne (density_nonneg hf.1 _)
  intro he
  have hz : ∏ j∈Finset.range n,density (s.obs j ω) q/H b (s.obs j ω)=0 :=
    Finset.prod_eq_zero hi (by rw [← he,zero_div])
  linarith [hf.2]

theorem fit_contrast {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (hr : 0<q 2) :
    0≤edgeContrast s n ω q+∑ i∈Finset.range n,bulkLog (uCoord b q) (q 3) (s.obs i ω/b) := by
  have hprod := hf.2
  have hp : 0<∏ i∈Finset.range n,H b (s.obs i ω) := Finset.prod_pos fun i _ ↦ H_pos hb _
  rw [Finset.prod_div_distrib] at hprod
  have hlog := log_le_log hp ((one_le_div hp).mp hprod)
  rw [log_prod (fun i _ ↦ (H_pos hb _).ne'),log_prod (fun i hi ↦ (fit_density_pos hb s n ω hf i hi).ne')] at hlog
  have he (i : ℕ) (hi : i∈Finset.range n) :
      log (density (s.obs i ω) q)-log (H b (s.obs i ω))=
      (-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
      studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
      studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1))+
        bulkLog (uCoord b q) (q 3) (s.obs i ω/b) := by
    linarith [contrast_formula hf.1 hr (hobs i) (fit_density_pos hb s n ω hf i hi),
      bulk_log_eq hb hf.1 hr (hobs i)]
  have hh := Finset.sum_congr rfl he
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib] at hh
  unfold edgeContrast
  linarith

theorem width_log_lower {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D)
    (hr : 0<q 2) (hT : q 1+q 2≤100/99*b) :
    (99/100)*q 1/b≤log (1+q 1/q 2) := by
  have hL := log_lower (div_nonneg hq.1 hr.le)
  have he : 1+q 1/q 2=(q 1+q 2)/q 2 := by field_simp; ring
  rw [he,div_div_div_cancel_right₀ hr.ne'] at hL
  rw [he]
  apply le_trans _ hL
  have h := div_le_div_of_nonneg_left hq.1 hq.2.2.1 hT
  convert h using 1 <;> ring

theorem edge_upper_inward {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hq : q∈D) (hr : 0<q 2) (hd : 0≤q 0)
    (hT : q 1+q 2≤100/99*b)
    (hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b) :
    edgeContrast s n ω q≤(81/100)*(n:ℝ)*q 0/b-(99/100)*(n:ℝ)*q 1/b-crossSum s n ω q := by
  have hg := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ gain_upper hq hr (hobs i) hd
  simp only [Finset.sum_sub_distrib] at hg
  have he : ∑ i∈Finset.range n,(1+q 3)*q 0*s.obs i ω/(q 2)^2=
      (n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2) := by
    unfold empiricalMean
    simp only [smul_eq_mul,id_eq,← Finset.sum_div,← Finset.mul_sum]
    field_simp [Nat.cast_ne_zero.mpr hn.ne',hr.ne']
  rw [he] at hg
  have hB := mul_le_mul_of_nonneg_left hM (mul_nonneg (Nat.cast_nonneg n) hd)
  have hN := mul_le_mul_of_nonneg_left (width_log_lower hb hq hr hT) (Nat.cast_nonneg (α:=ℝ) n)
  have hB' : (n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2)≤(81/100)*(n:ℝ)*q 0/b := by convert hB using 1 <;> ring
  have hN' : (99/100)*(n:ℝ)*q 1/b≤(n:ℝ)*log (1+q 1/q 2) := by convert hN using 1 <;> ring
  unfold edgeContrast crossSum
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,Finset.sum_neg_distrib]
  linarith only [hg,hB',hN']

noncomputable def band (b x : ℝ) := (Icc b (2*b)).indicator (fun _ ↦ (1:ℝ)) x

theorem band_measurable (b : ℝ) : Measurable (band b) := measurable_const.indicator measurableSet_Icc

theorem band_integrable {b : ℝ} (hb : 0<b) : Integrable (band b) (Q b) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  exact (integrable_const _).indicator measurableSet_Icc

theorem band_mean_pos {b : ℝ} (hb : 0<b) : 0<∫ x,band b x ∂Q b := by
  unfold band
  rw [integral_indicator measurableSet_Icc]
  have hpos : 0<Q b (Icc b (2*b)) := by
    by_contra! h
    have hac := restrict_ac hb (le_antisymm h bot_le)
    rw [Measure.restrict_apply measurableSet_Icc,show Icc b (2*b)∩Ioi 0=Icc b (2*b) from inter_eq_left.mpr (fun x hx ↦ hb.trans_le hx.1)] at hac
    rw [Real.volume_Icc] at hac
    exact (ENNReal.ofReal_pos.mpr (by linarith : 0<2*b-b)).ne' hac
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  simp only [integral_const,smul_eq_mul,mul_one,Measure.restrict_apply_univ,measureReal_def]
  exact ENNReal.toReal_pos hpos.ne' (measure_ne_top _ _)

theorem edge_upper_outward {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hq : q∈D)
    (hr : b/2≤q 2) (hr' : q 2≤2*b) (ht : q 3≤1/1000) (hd : -b≤q 0) (hd' : q 0≤0)
    (hT : q 1+q 2≤100/99*b) :
    edgeContrast s n ω q≤-(99/100)*(n:ℝ)*q 1/b-
      (-q 0)/(5*b)*(n:ℝ)*empiricalMean s (band b) n ω := by
  have hR : 0<q 2 := (half_pos hb).trans_le hr
  have hg (x : ℝ) (hx : 0<x) :
      studentLoss (q 3) (x/q 2)-studentLoss (q 3) (max (x-q 0) 0/q 2)≤
        -((-q 0)/(5*b)*band b x) := by
    by_cases hx' : x∈Icc b (2*b)
    · have h := outward_loss hb hq hr hr' ht hd hd' hx'
      rw [band,indicator_of_mem hx']
      simp
      linarith
    · rw [band,indicator_of_notMem hx',mul_zero,neg_zero]
      have hsq : (x/q 2)^2≤(max (x-q 0) 0/q 2)^2 := by
        apply pow_le_pow_left₀ (div_nonneg hx.le hR.le)
        apply div_le_div_of_nonneg_right _ hR.le
        exact (show x≤x-q 0 by linarith).trans (le_max_left _ _)
      exact sub_nonpos.mpr (loss_mono hq.2.2.2.1 hsq)
  have hS := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ hg (s.obs i ω) (hobs i)
  rw [Finset.sum_sub_distrib,Finset.sum_neg_distrib,← Finset.mul_sum] at hS
  have he : ∑ i∈Finset.range n,band b (s.obs i ω)=(n:ℝ)*empiricalMean s (band b) n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul]
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  rw [he] at hS
  have hN := mul_le_mul_of_nonneg_left (width_log_lower hb hq hR hT) (Nat.cast_nonneg (α:=ℝ) n)
  have hN' : (99/100)*(n:ℝ)*q 1/b≤(n:ℝ)*log (1+q 1/q 2) := by convert hN using 1 <;> ring
  have hc := cross_nonneg s n ω hq
  unfold edgeContrast crossSum at *
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,Finset.sum_neg_distrib]
  have hS' : (∑ i∈Finset.range n,studentLoss (q 3) (s.obs i ω/q 2))-(∑ i∈Finset.range n,studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2))≤ -((-q 0)/(5*b)*(n:ℝ)*empiricalMean s (band b) n ω) := by convert hS using 1 <;> ring
  rw [mul_neg]
  have hh := sub_le_sub (add_le_add (neg_le_neg hN') hS') hc
  convert hh using 1 <;> ring

theorem edge_sum_lower_fit {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (ht : q 3≤1/1000)
    (hd : 0<q 0) {k : ℝ} (hk : (2/5:ℝ)≤k) (ha : q 1≤k*q 0) :
    (99/100)/(2*k^2)*edgeSum s n 1 1 (q 0) ω≤crossSum s n ω q := by
  unfold crossSum edgeSum
  rw [Finset.mul_sum]
  exact Finset.sum_le_sum fun i hi ↦ edge_lower hf.1 ht hk (hobs i) hd ha (fit_density_pos hb s n ω hf i hi)

theorem edge_margin {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (hr : 0<q 2)
    (hT : q 1+q 2≤100/99*b) (ht : q 3≤1/1000)
    (hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b)
    (hd : 0<q 0) (he : (79/300)*(n:ℝ)*q 0/b≤edgeSum s n 1 1 (q 0) ω) :
    edgeContrast s n ω q≤ -(1/10000)*(n:ℝ)*q 0/b := by
  have hL := edge_upper_inward hb s hn ω hobs hf.1 hr hd.le hT hM
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hpositive : 0<(n:ℝ)*q 0/b := by positivity
  have H (k : ℝ) (hk : (2/5:ℝ)≤k) (hak : q 1≤k*q 0) :
      (99/100)/(2*k^2)*((79/300)*(n:ℝ)*q 0/b)≤crossSum s n ω q :=
    (mul_le_mul_of_nonneg_left he (by positivity)).trans (edge_sum_lower_fit hb s n ω hobs hf ht hd hk hak)
  have Hwidth (k : ℝ) (h : k*q 0≤q 1) :
      (99/100)*k*((n:ℝ)*q 0/b)≤(99/100)*(n:ℝ)*q 1/b := by
    have hh := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right h hb.le) (show 0≤(99/100:ℝ)*(n:ℝ) by positivity)
    convert hh using 1 <;> ring
  by_cases h1 : q 1≤(2/5)*q 0
  · have h := H (2/5) (by norm_num) h1
    have hnon : 0≤(99/100)*(n:ℝ)*q 1/b := by positivity [hf.1.1]
    norm_num at h
    ring_nf at h hL hnon hpositive ⊢
    linarith
  by_cases h2 : q 1≤(11/20)*q 0
  · have h := H (11/20) (by norm_num) h2
    have hW := Hwidth (2/5) (le_of_not_ge h1)
    norm_num at h hW
    ring_nf at h hW hL hpositive ⊢
    linarith
  by_cases h3 : q 1≤(7/10)*q 0
  · have h := H (7/10) (by norm_num) h3
    have hW := Hwidth (11/20) (le_of_not_ge h2)
    norm_num at h hW
    ring_nf at h hW hL hpositive ⊢
    linarith
  by_cases h4 : q 1≤(9/10)*q 0
  · have h := H (9/10) (by norm_num) h4
    have hW := Hwidth (7/10) (le_of_not_ge h3)
    norm_num at h hW
    ring_nf at h hW hL hpositive ⊢
    linarith
  · have hW := Hwidth (9/10) (le_of_not_ge h4)
    have h := cross_nonneg s n ω hf.1
    norm_num at hW
    ring_nf at hW hL hpositive ⊢
    linarith

theorem local_ball_held {b δ d : ℝ} (hb : 0<b) (hδ : 0<δ) (hd : 0<d) :
    ∃ r>0,∀ q : V,dist q (truth b)<r →
    b/2≤q 2 ∧ q 2≤2*b ∧ q 1+q 2≤100/99*b ∧
      (1+q 3)*(4/5*b)/(q 2)^2≤(81/100)/b ∧ |uCoord b q|<δ ∧ q 3<δ ∧ q 3≤1/1000 ∧
      -b≤q 0 ∧ q 0<d := by
  obtain ⟨r,hr,hr'⟩ := bulk_ball hb hδ
  obtain ⟨e,he,he'⟩ := local_ball hb hd
  have hc (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have h1 := (hc 2).continuousAt.eventually (Ioi_mem_nhds (show b/2<(truth b) 2 by change b/2<b; linarith))
  have h2 := (hc 2).continuousAt.eventually (Iio_mem_nhds (show (truth b) 2<2*b by change b<2*b; linarith))
  have h3 := (hc 0).continuousAt.eventually (Ioi_mem_nhds (show -b<(truth b) 0 by change -b<0; linarith))
  obtain ⟨f,hf,hff⟩ := Metric.mem_nhds_iff.mp ((h1.and h2).and h3)
  refine ⟨min r (min e f),lt_min hr (lt_min he hf),fun q hq ↦ ?_⟩
  obtain ⟨_,hT,hbulk,hu,ht⟩ := hr' q (hq.trans_le (min_le_left _ _))
  obtain ⟨_,_,ht',_,hd'⟩ := he' q (hq.trans_le ((min_le_right _ _).trans (min_le_left _ _)))
  obtain ⟨⟨hr1,hr2⟩,hd1⟩ := hff (hq.trans_le ((min_le_right _ _).trans (min_le_right _ _)))
  exact ⟨hr1.le,hr2.le,hT,hbulk,hu,ht,ht',hd1.le,hd'⟩

theorem cap_bulk {X Y U T B : ℝ} (hB : 0≤B) (hX : |X|≤B) (hY : |Y|≤B) :
    U*X+T*Y-(1/32)*(U^2+T^2)≤16*B^2 := by
  have hx := pow_le_pow_left₀ (abs_nonneg _) hX 2
  have hy := pow_le_pow_left₀ (abs_nonneg _) hY 2
  rw [sq_abs] at hx hy
  nlinarith [sq_nonneg (U-16*X),sq_nonneg (T-16*Y)]

noncomputable def radiusD (b B C c : ℝ) := C+10000*b*(16*B^2)+5*b*(16*B^2)/c
noncomputable def radiusA (b B C c : ℝ) := (100/99)*(b*(16*B^2)+(81/100)*radiusD b B C c)
noncomputable def radiusAll (b B C c : ℝ) :=
  radiusD b B C c+radiusA b B C c+128*(B+(81/100)*radiusD b B C c/b+1)

/-- Deterministic two-rate confinement on the high probability local
moment and peeling events. It uses comparison with the truth only,
so the competitor need not be an all-free maximizer. -/
theorem local_fit_bound {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q)
    (hr : b/2≤q 2) (hr' : q 2≤2*b) (hT : q 1+q 2≤100/99*b)
    (hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b)
    (ht : q 3≤1/1000) (hd : -b≤q 0)
    {B C c : ℝ} (hB : 0≤B) (hC : 0<C) (hc : 0<c)
    (hband : c≤empiricalMean s (band b) n ω)
    (hX : |normalizedScore s (fun x ↦ uScore (x/b)) n ω|≤B)
    (hY : |normalizedScore s (fun x ↦ tScore (x/b)) n ω|≤B)
    (hup : (∑ i∈Finset.range n,bulkLog (uCoord b q) (q 3) (s.obs i ω/b))≤
      uCoord b q*(∑ i∈Finset.range n,uScore (s.obs i ω/b))+
      q 3*(∑ i∈Finset.range n,tScore (s.obs i ω/b))-
      (1/32)*(n:ℝ)*((uCoord b q)^2+(q 3)^2))
    (hpeel : C/(n:ℝ)≤q 0 → (79/300)*(n:ℝ)*q 0/b≤edgeSum s n 1 1 (q 0) ω) :
    ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))‖≤radiusAll b B C c := by
  let X := normalizedScore s (fun x ↦ uScore (x/b)) n ω
  let Y := normalizedScore s (fun x ↦ tScore (x/b)) n ω
  let U := sqrt n*uCoord b q
  let W := sqrt n*q 3
  let K := 16*B^2
  let L := ∑ i∈Finset.range n,bulkLog (uCoord b q) (q 3) (s.obs i ω/b)
  have hR : 0<q 2 := (half_pos hb).trans_le hr
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hsq : U^2+W^2=(n:ℝ)*((uCoord b q)^2+(q 3)^2) := by
    unfold U W
    rw [mul_pow,mul_pow,sq_sqrt hn'.le]
    ring
  have hbulk : L≤U*X+W*Y-(1/32)*(U^2+W^2) := by
    rw [hsq]
    rw [scaled_score_eq s hn ω (fun x ↦ uScore (x/b)),scaled_score_eq s hn ω (fun x ↦ tScore (x/b))] at hup
    convert hup using 1 <;> simp [U,W,X,Y,L] <;> ring
  have hcap : L≤K := hbulk.trans (cap_bulk hB hX hY)
  have hfit := fit_contrast hb s hn ω hobs hf hR
  have he : -K≤edgeContrast s n ω q := by linarith
  have hK : 0≤K := by dsimp [K]; positivity
  let R := radiusD b B C c
  have hR0 : 0≤R := by dsimp [R,radiusD]; positivity
  have hRC : C≤R := by
    dsimp [R,radiusD]
    linarith [show 0≤10000*b*(16*B^2) by positivity,show 0≤5*b*(16*B^2)/c by positivity]
  have hR1 : 10000*b*K≤R := by
    dsimp [R,radiusD,K]
    linarith [show 0≤5*b*(16*B^2)/c by positivity]
  have hR2 : 5*b*K/c≤R := by
    dsimp [R,radiusD,K]
    linarith [show 0≤10000*b*(16*B^2) by positivity]
  have hda : |(n:ℝ)*q 0|≤R ∧ (n:ℝ)*q 1≤radiusA b B C c ∧
      edgeContrast s n ω q≤(81/100)*R/b := by
    by_cases hd0 : 0≤q 0
    · have hE := edge_upper_inward hb s hn ω hobs hf.1 hR hd0 hT hM
      have hdB : (n:ℝ)*q 0≤R := by
        by_cases hh : C/(n:ℝ)≤q 0
        · have hd' : 0<q 0 := (div_pos hC hn').trans_le hh
          have h := edge_margin hb s hn ω hobs hf hR hT ht hM hd' (hpeel hh)
          have hb' : (1/10000)*(n:ℝ)*q 0/b≤K := by
            apply neg_le_neg_iff.mp
            convert he.trans h using 1 <;> ring
          have hmul := mul_le_mul_of_nonneg_right hb' hb.le
          rw [div_mul_cancel₀ _ hb.ne'] at hmul
          have hnq : (n:ℝ)*q 0≤10000*b*K := by linarith
          exact hnq.trans hR1
        · have hh' := (lt_div_iff₀ hn').mp (lt_of_not_ge hh)
          exact (by linarith : (n:ℝ)*q 0≤C).trans hRC
      have hC0 := cross_nonneg s n ω hf.1
      have hdR : (81/100)*(n:ℝ)*q 0/b≤(81/100)*R/b := by
        have hh := mul_le_mul_of_nonneg_left hdB (show 0≤(81/100:ℝ) by norm_num)
        exact div_le_div_of_nonneg_right (by convert hh using 1 <;> ring) hb.le
      have ha : (99/100)*(n:ℝ)*q 1/b≤K+(81/100)*R/b := by linarith
      have hmul := mul_le_mul_of_nonneg_right ha hb.le
      have hmul' : (99/100)*(n:ℝ)*q 1≤b*K+(81/100)*R := by
        rw [add_mul,div_mul_cancel₀ _ hb.ne',div_mul_cancel₀ _ hb.ne'] at hmul
        linarith
      have hA : (n:ℝ)*q 1≤radiusA b B C c := by
        dsimp [radiusA,R,K] at hmul' ⊢
        linarith
      exact ⟨by rwa [abs_of_nonneg (mul_nonneg hn'.le hd0)],hA,by linarith [show 0≤(99/100)*(n:ℝ)*q 1/b by positivity [hf.1.1]]⟩
    · have hd0' : q 0≤0 := le_of_not_ge hd0
      have hE := edge_upper_outward hb s hn ω hobs hf.1 hr hr' ht hd hd0' hT
      have hL : (-q 0)/(5*b)*(n:ℝ)*c≤(-q 0)/(5*b)*(n:ℝ)*empiricalMean s (band b) n ω := by
        exact mul_le_mul_of_nonneg_left hband (by positivity [neg_nonneg.mpr hd0'])
      have hnon : 0≤(99/100)*(n:ℝ)*q 1/b := by positivity [hf.1.1]
      have htotal : (99/100)*(n:ℝ)*q 1/b+(-q 0)/(5*b)*(n:ℝ)*c≤K := by
        have hh := he.trans (hE.trans (sub_le_sub_left hL _))
        apply neg_le_neg_iff.mp
        convert hh using 1 <;> ring
      have hD : (-q 0)/(5*b)*(n:ℝ)*c≤K := (le_add_of_nonneg_left hnon).trans htotal
      have hD' : (n:ℝ)*(-q 0)≤5*b*K/c := by
        apply (le_div_iff₀ hc).mpr
        have hh := mul_le_mul_of_nonneg_right hD (show 0≤5*b by positivity)
        field_simp [hb.ne'] at hh
        nlinarith
      have hA0 : (99/100)*(n:ℝ)*q 1/b≤K :=
        (le_add_of_nonneg_right (by positivity [neg_nonneg.mpr hd0'] : 0≤(-q 0)/(5*b)*(n:ℝ)*c)).trans htotal
      have hA' := mul_le_mul_of_nonneg_right hA0 hb.le
      rw [div_mul_cancel₀ _ hb.ne'] at hA'
      have hA : (n:ℝ)*q 1≤radiusA b B C c := by
        change (n:ℝ)*q 1≤(100/99)*(b*K+(81/100)*R)
        linarith
      refine ⟨?_,hA,?_⟩
      · rw [abs_of_nonpos (mul_nonpos_of_nonneg_of_nonpos hn'.le hd0'),← mul_neg]
        exact hD'.trans hR2
      · calc
          _ ≤ -(99/100)*(n:ℝ)*q 1/b-(-q 0)/(5*b)*(n:ℝ)*c := hE.trans (sub_le_sub_left hL _)
          _ ≤ 0 := by
            have hh : 0≤(-q 0)/(5*b)*(n:ℝ)*c := by positivity [neg_nonneg.mpr hd0']
            have hnneg : -(99/100)*(n:ℝ)*q 1/b≤0 := by
              convert neg_nonpos.mpr hnon using 1 <;> ring
            exact sub_nonpos.mpr (hnneg.trans hh)
          _ ≤ _ := by positivity
  let T := B+(81/100)*R/b
  have hT0 : 0≤T := by dsimp [T]; positivity
  have hBT : B≤T := le_add_of_nonneg_right (by positivity)
  have hl : -T≤U*X+W*Y-(1/32)*(U^2+W^2) := by
    linarith [hda.2.2]
  have hco := coercive hT0 (hX.trans hBT) (hY.trans hBT) hl
  rw [Prod.norm_def,Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs]
  have hA0 : 0≤radiusA b B C c := (mul_nonneg hn'.le hf.1.1).trans hda.2.1
  rw [abs_of_nonneg (mul_nonneg hn'.le hf.1.1)]
  change max (max |(n:ℝ)*q 0| ((n:ℝ)*q 1)) (max |U| |W|)≤radiusAll b B C c
  unfold radiusAll
  apply max_le
  · apply max_le
    · linarith [hda.1,show 0≤128*(T+1) by positivity]
    · linarith [hda.2.1,show 0≤128*(T+1) by positivity]
  · linarith

theorem band_event {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    ∃ c>0,Tendsto (fun n ↦ P {ω | ¬c≤empiricalMean s (band b) n ω}) atTop (𝓝 0) := by
  let _ : IsProbabilityMeasure (Q b) := SgedHalfFaceExperiment.half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  let c := (∫ x,band b x ∂Q b)/2
  have hc : 0<c := half_pos (band_mean_pos hb)
  refine ⟨c,hc,?_⟩
  have h := empirical_near s (band_measurable b) (band_integrable hb) hc
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω hgood
  apply hω
  have hg := (abs_lt.mp hgood).1
  dsimp [c] at *
  linarith

/-- Full two-rate localization at every feasible half-normal truth,
including held mean, held SD and both held. The hypothesis is only
likelihood competition with the true member: no score equation,
unconstrained competitor or localization assumption is needed. -/
theorem competitive_joint_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := m.estimate n ω
      (((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))) := by
  have hb' : 0<sqrt 2*b := by positivity
  have hmean : 79/300/b<edgeMean 2 (sqrt 2*b) 1 1 := by
    unfold edgeMean
    norm_num
    have h := (normal_peak_bounds hb).1
    have he : (79/300:ℝ)/b=(79/100/b)/3 := by ring
    rw [he]
    exact div_lt_div_of_pos_right h (by norm_num)
  obtain ⟨d,hd,C,hC,hpeel⟩ := HalfHeldCrossingRate.edge_uniform_lower
    (v:=2) (b:=sqrt 2*b) (a:=1) (d:=1) (M:=79/300/b)
    (by norm_num) hb' one_pos one_pos (by positivity) hmean s
  obtain ⟨δ,hδ,hδ1,hup⟩ := bulk_upper s
  obtain ⟨r,hr,hball⟩ := local_ball_held hb hδ hd
  obtain ⟨c,hc,hband⟩ := band_event hb s
  have hloc := likelihood_consistent hb s m hf
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | dist (m.estimate n ω) (truth b)<r}
  let J (n : ℕ) := {ω | empiricalMean s id n ω<4/5*b}
  let F (n : ℕ) := {ω | ¬fit s n ω (m.estimate n ω)}
  let E := {ω | ∀ i,0<s.obs i ω}
  let M (n : ℕ) := {ω | ¬momentsEvent s n ω}
  let A (n : ℕ) := {ω | ¬c≤empiricalMean s (band b) n ω}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    change Tendsto (fun n ↦ P {ω | ¬dist (m.estimate n ω) (truth b)<r}) atTop (𝓝 0)
    simpa only [not_lt] using hloc r hr
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    have h := HalfNormalProfileRate.mean_upper_event hb' s (e:=4/5*b-HalfNormalProfileRate.m (sqrt 2*b))
      (sub_pos.mpr (mean_bounds hb))
    have he : HalfNormalProfileRate.m (sqrt 2*b)+(4/5*b-HalfNormalProfileRate.m (sqrt 2*b))=4/5*b := by ring
    rwa [he] at h
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hf
  have hE : P Eᶜ=0 := ae_iff.mp (positive_sample s)
  have hMom : Tendsto (fun n ↦ P (M n)) atTop (𝓝 0) := moments_event hb s
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := hband
  have ht : Tendsto (fun n ↦ P (G n)ᶜ+P (J n)ᶜ+P (F n)+P (M n)+P (A n)) atTop (𝓝 0) := by
    simpa only [add_zero] using ((((hG.add hJ).add hF).add hMom).add hA)
  let X := normalizedScore s (fun x ↦ uScore (x/b))
  let Y := normalizedScore s (fun x ↦ tScore (x/b))
  obtain ⟨hX,hY⟩ := bulk_scores_tight hb s
  have htight : BoundedInProbability P (fun n ω ↦ (X n ω,Y n ω)) := HalfNormalMLE.tight_prod _ _ hX hY
  intro η hη
  let e := min η 1 / 2 / 2
  have he : 0<e := ENNReal.div_pos (ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)).ne' (by norm_num)
  have heη : e+e+e≤η := by
    have hh : e+e=min η 1/2 := ENNReal.add_halves _
    calc
      e+e+e ≤ (e+e)+(e+e) := by gcongr; exact le_add_of_nonneg_right bot_le
      _ = min η 1 := by rw [hh,ENNReal.add_halves]
      _ ≤ η := min_le_left _ _
  obtain ⟨B,hB,hBt⟩ := htight e he
  obtain ⟨L,hL,hLt⟩ : ∃ L>0,ENNReal.ofReal (C/L)<e := by
    have hlim : Tendsto (fun B : ℝ ↦ ENNReal.ofReal (C/B)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp
        (tendsto_inv_atTop_zero.const_mul C)
    exact ((eventually_gt_atTop (0:ℝ)).and (hlim.eventually (Iio_mem_nhds he))).exists
  refine ⟨radiusAll b B L c,by unfold radiusAll radiusA radiusD; positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually (Iio_mem_nhds he),hBt] with n hn hnG hnB
  let Bad := {ω | B<‖(X n ω,Y n ω)‖}
  let Peel := {ω | ∃ w : ℝ,L/(n:ℝ)≤w ∧ w<d ∧ edgeSum s n 1 1 w ω<(79/300/b)*(n:ℝ)*w}
  have hsub : {ω | radiusAll b B L c<‖(((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*(m.estimate n ω) 1),
      (sqrt n*uCoord b (m.estimate n ω),sqrt n*(m.estimate n ω) 3))‖}⊆
      ((((((G n)ᶜ∪(J n)ᶜ)∪F n)∪M n)∪A n)∪Eᶜ∪Bad)∪Peel := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    obtain ⟨⟨⟨⟨⟨⟨⟨hg,hj⟩,hfit⟩,hMom'⟩,hband'⟩,hobs⟩,hnot⟩,hpeel'⟩ := hbad
    let q := m.estimate n ω
    have hf' : fit s n ω q := by simpa [F,q] using hfit
    have hme : momentsEvent s n ω := by simpa [M] using hMom'
    have hbnd : c≤empiricalMean s (band b) n ω := by simpa [A] using hband'
    obtain ⟨hR,hR',hT,hcoef,hu,ht',hshape,hd1,hd2⟩ := hball q hg
    have hr' : 0<q 2 := (half_pos hb).trans_le hR
    have hcoef' : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b := by
      apply le_trans _ hcoef
      gcongr
      · linarith [hf'.1.2.2.2.1]
      · exact (show empiricalMean s id n ω<4/5*b from hj).le
    have hhi := hup hn ω (uCoord b q) (q 3) hu ⟨hf'.1.2.2.2.1,ht'.le⟩ hme
    have hnorm : ‖(X n ω,Y n ω)‖≤B := not_lt.mp hnot
    rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hnorm
    have hew : L/(n:ℝ)≤q 0 → (79/300)*(n:ℝ)*q 0/b≤edgeSum s n 1 1 (q 0) ω := by
      intro h
      by_contra! hn
      apply hpeel'
      refine ⟨q 0,h,hd2,?_⟩
      convert hn using 1 <;> ring
    have h := local_fit_bound hb s hn ω hobs hf' hR hR' hT hcoef' hshape hd1 hB hL hc hbnd
      hnorm.1 hnorm.2 hhi hew
    exact not_lt_of_ge h hω
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P (G n)ᶜ+P (J n)ᶜ+P (F n)+P (M n)+P (A n)+P Eᶜ+P Bad+P Peel := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left
            ((measure_union_le _ _).trans (add_le_add_left
              ((measure_union_le _ _).trans (add_le_add_left
                ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)) _)) _)) _)
    _ ≤ P (G n)ᶜ+P (J n)ᶜ+P (F n)+P (M n)+P (A n)+P Bad+ENNReal.ofReal (C/L) := by
      rw [hE,add_zero]
      exact add_le_add_right (hpeel hn hL) _
    _ < e+e+e := ENNReal.add_lt_add (ENNReal.add_lt_add hnG hnB) hLt
    _ ≤ η := heη

open HalfStudentNormalReported (inwardParam inwardEstimator density_inward inward_mem)
open HalfHeldCrossingRate (translatedLaw toInward)

/-- Truth competition in the original physical data coordinates. -/
noncomputable def translatedCompetition {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ 1≤∏ i∈Finset.range n,density (s.obs i ω) q/H b (toInward right e (s.obs i ω))

theorem translated_competitive_joint_rate (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedCompetition right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n:ℕ) ω ↦
      let q := inwardParam right e (m.estimate n ω)
      (((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))) := by
  let s' : IIDSample P (Q b) := HalfNormalMLE.inwardSample right e (sqrt 2*b) s
  let m' := inwardEstimator right e m
  have hfit : Tendsto (fun n ↦ P {ω | ¬fit s' n ω (m'.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hgood
    apply hbad
    refine ⟨inward_mem right e hgood.1,?_⟩
    have ho (i : ℕ) : s'.obs i ω=toInward right e (s.obs i ω) := rfl
    change 1≤∏ i∈Finset.range n,density (s'.obs i ω) (inwardParam right e (m.estimate n ω))/H b (s'.obs i ω)
    simp_rw [ho,density_inward]
    exact hgood.2
  exact competitive_joint_rate hb s' m' hfit

end Sample
#print axioms translated_competitive_joint_rate
#print axioms competitive_joint_rate
#print axioms edge_margin
#print axioms edge_upper_outward
#print axioms fit_contrast
end Asymptotics.HalfStudentNormalHeldRate
end
