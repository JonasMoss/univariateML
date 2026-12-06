module
public import Asymptotics.Families.HalfStudentNormalConfine
import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalRate
open HalfStudentNormalConfine
open TwoPieceStudentRegular (V kernel)
open Twopiece2HalfJoint (studentLoss studentLoss_nonneg)
open SgedHalfFaceExperiment (halfLaw peak)
open HalfHeldCrossingRate (edgeSum edgeLoss edgeMean)

/-- The loss is monotone in the squared residual, including the
normal seam. -/
theorem loss_mono {t u v : ℝ} (ht : 0≤t) (huv : u^2≤v^2) :
    studentLoss t u≤studentLoss t v := by
  unfold studentLoss
  split
  · linarith
  · apply mul_le_mul_of_nonneg_left _ (by positivity)
    apply log_le_log (by positivity)
    gcongr

theorem log_lower {x : ℝ} (hx : 0≤x) : x/(1+x)≤log (1+x) := by
  have hp : 0<1+x := by positivity
  have h := log_le_sub_one_of_pos (inv_pos.mpr hp)
  rw [log_inv] at h
  have he : (1+x)⁻¹-1= - (x/(1+x)) := by field_simp; ring
  rw [he] at h
  linarith

theorem loss_lower {t z : ℝ} (ht : 0≤t) (hz : t*z^2≤1/100) :
    (99/100:ℝ)*z^2/2≤studentLoss t z := by
  unfold studentLoss
  split
  · nlinarith [sq_nonneg z]
  rename_i ht0
  have ht' : 0<t := lt_of_le_of_ne ht (Ne.symm ht0)
  have h := mul_le_mul_of_nonneg_left (log_lower (mul_nonneg ht (sq_nonneg z)))
    (show 0≤(1+t)/(2*t) by positivity)
  apply le_trans _ h
  have he : (1+t)/(2*t)*(t*z^2/(1+t*z^2))=(1+t)*z^2/(2*(1+t*z^2)) := by
    field_simp [ht0,show 1+t*z^2≠0 by positivity]
  rw [he]
  apply (le_div_iff₀ (by positivity : 0<2*(1+t*z^2))).mpr
  nlinarith [mul_le_mul_of_nonneg_right hz (sq_nonneg z),mul_nonneg ht (sq_nonneg z)]

theorem loss_difference {t u v : ℝ} (ht : 0≤t) (huv : v^2≤u^2) :
    studentLoss t u-studentLoss t v≤(1+t)*(u^2-v^2)/2 := by
  unfold studentLoss
  split
  · subst t
    ring_nf
    rfl
  rename_i ht0
  have ht' : 0<t := lt_of_le_of_ne ht (Ne.symm ht0)
  have hp : 0<1+t*v^2 := by positivity
  have hu : 0<1+t*u^2 := by positivity
  have h := log_le_sub_one_of_pos (div_pos hu hp)
  rw [log_div hu.ne' hp.ne'] at h
  have he : (1+t*u^2)/(1+t*v^2)-1=t*(u^2-v^2)/(1+t*v^2) := by field_simp; ring
  rw [he] at h
  have h' := mul_le_mul_of_nonneg_left h (show 0≤(1+t)/(2*t) by positivity)
  have h'' : (1+t)/(2*t)*(t*(u^2-v^2)/(1+t*v^2))≤(1+t)*(u^2-v^2)/2 := by
    have hh : (1+t)/(2*t)*(t*(u^2-v^2)/(1+t*v^2))=
        ((1+t)*(u^2-v^2)/2)/(1+t*v^2) := by
      field_simp [ht0,hp.ne']
    rw [hh]
    exact div_le_self (by exact div_nonneg (mul_nonneg (by linarith) (sub_nonneg.mpr huv)) two_pos.le) (by linarith [mul_nonneg ht (sq_nonneg v)])
  linarith only [h',h'']

theorem kernel_log {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (z : ℝ) :
    log (kernel t z)=log (kernel t 0)-studentLoss t z := by
  rw [kernel_eq ht,kernel_eq ht]
  unfold SkewStudentNormalCDF.kernelExt
  rw [log_exp,log_exp]
  simp only [zero_pow (by norm_num : (2:ℕ)≠0),mul_zero,zero_mul,zero_div,sub_zero]
  by_cases hz : t=0
  · subst t
    simp [studentLoss,Binet.logQuot_zero]
  · by_cases hz' : z=0
    · subst z
      simp [studentLoss]
    · rw [Binet.logQuot_formula (mul_ne_zero hz (pow_ne_zero _ hz')),studentLoss,ite_eq_right hz]
      field_simp [hz,hz']

noncomputable def sameBulk (q : V) : V := WithLp.toLp 2 ![0,0,q 2,q 3]

theorem sameBulk_mem {q : V} (hq : q∈D) (hr : 0<q 2) : sameBulk q∈D := by
  exact ⟨le_rfl,hr.le,by simpa [sameBulk] using hr,hq.2.2.2⟩

theorem sameBulk_density {q : V} (hr : 0<q 2) {x : ℝ} (hx : 0<x) :
    density x (sameBulk q)=2/q 2*kernel (q 3) (x/q 2) := by
  simp [density,side,sameBulk,hx,not_lt_of_ge hx.le,hr.ne']

/-- Exact loss comparison with the zero-leakage member at the
same surviving width and inverse df. -/
theorem contrast_formula {q : V} (hq : q∈D) (hr : 0<q 2) {x : ℝ} (hx : 0<x)
    (hf : 0<density x q) :
    log (density x q)-log (density x (sameBulk q))=
      -log (1+q 1/q 2)+studentLoss (q 3) (x/q 2)-
      studentLoss (q 3) (max (x-q 0) 0/q 2)-
      studentLoss (q 3) (max (q 0-x) 0/q 1) := by
  have ht : q 3∈Icc (0:ℝ) 1 := ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩
  have hT := hq.2.2.1
  have hlog : log (2/(q 1+q 2))-log (2/q 2)= -log (1+q 1/q 2) := by
    rw [← log_div (by positivity) (by positivity),← log_inv]
    congr 1
    field_simp [hr.ne',hT.ne',show 1+q 1/q 2≠0 by positivity [hq.1]]
    rw [add_comm (q 2) (q 1),div_self hT.ne']
  have hbase := sameBulk_density hr hx
  rw [hbase,log_mul (by positivity) (kernel_pos _ _).ne',kernel_log ht]
  by_cases hl : x<q 0
  · have ha : q 1≠0 := by
      intro he
      rw [density,ite_eq_left hl,side,ite_eq_left he] at hf
      exact lt_irrefl _ hf
    rw [density,ite_eq_left hl,side,ite_eq_right ha,log_mul (by positivity) (kernel_pos _ _).ne',kernel_log ht,
      max_eq_right (sub_nonpos.mpr hl.le),zero_div,Twopiece2HalfJoint.studentLoss_zero,
      max_eq_left (sub_nonneg.mpr hl.le)]
    have hs : studentLoss (q 3) ((x-q 0)/q 1)=studentLoss (q 3) ((q 0-x)/q 1) := by
      unfold studentLoss
      rw [show (x-q 0)/q 1= -((q 0-x)/q 1) by ring,neg_sq]
    linarith
  · by_cases hh : q 0<x
    · rw [density,ite_eq_right hl,ite_eq_left hh,side,ite_eq_right hr.ne',
        log_mul (by positivity) (kernel_pos _ _).ne',kernel_log ht,
        max_eq_left (sub_nonneg.mpr hh.le),max_eq_right (sub_nonpos.mpr hh.le),zero_div,
        Twopiece2HalfJoint.studentLoss_zero]
      linarith
    · have he : x=q 0 := le_antisymm (not_lt.mp hh) (not_lt.mp hl)
      rw [density,ite_eq_right hl,ite_eq_right hh,log_mul (by positivity) (kernel_pos _ _).ne',he,sub_self,max_self,zero_div,zero_div,
        Twopiece2HalfJoint.studentLoss_zero]
      linarith

theorem gain_upper {q : V} (hq : q∈D) (hr : 0<q 2) {x : ℝ} (hx : 0<x)
    (hd : 0≤q 0) :
    studentLoss (q 3) (x/q 2)-studentLoss (q 3) (max (x-q 0) 0/q 2)
      ≤(1+q 3)*q 0*x/(q 2)^2 := by
  have hm : 0≤max (x-q 0) 0 := le_max_right _ _
  have hm' : max (x-q 0) 0≤x := max_le (by linarith) hx.le
  have hs : (max (x-q 0) 0/q 2)^2≤(x/q 2)^2 :=
    pow_le_pow_left₀ (div_nonneg hm hr.le) (div_le_div_of_nonneg_right hm' hr.le) 2
  apply (loss_difference hq.2.2.2.1 hs).trans
  have hh : x^2-(max (x-q 0) 0)^2≤2*q 0*x := by
    rcases le_or_gt x (q 0) with h|h
    · rw [max_eq_right (by linarith)]
      nlinarith [mul_nonneg (show 0≤q 0-x by linarith) hx.le]
    · rw [max_eq_left (by linarith)]
      nlinarith [sq_nonneg (q 0)]
  rw [div_pow,div_pow,← sub_div]
  have h := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right hh (sq_nonneg (q 2))) (show 0≤1+q 3 by linarith [hq.2.2.2.1])
  ring_nf at h ⊢
  linarith

theorem loss_strict {t u v : ℝ} (ht : 0≤t) (huv : u^2<v^2) :
    studentLoss t u<studentLoss t v := by
  unfold studentLoss
  split
  · linarith
  rename_i ht0
  have ht' : 0<t := lt_of_le_of_ne ht (Ne.symm ht0)
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply log_lt_log (by positivity)
  gcongr

theorem edge_lower {q : V} (hq : q∈D) (ht : q 3≤1/1000)
    {k x : ℝ} (hk : 2/5≤k) (hx : 0<x) (hd : 0<q 0) (ha : q 1≤k*q 0)
    (hf : 0<density x q) :
    (99/100:ℝ)/(2*k^2)*edgeLoss 2 1 1 (q 0) x≤
      studentLoss (q 3) (max (q 0-x) 0/q 1) := by
  have hk0 : 0<k := by linarith
  by_cases h : x<q 0
  · have ha0 : 0<q 1 := by
      by_contra! hn
      have hz : q 1=0 := le_antisymm hn hq.1
      rw [density,ite_eq_left h,side,ite_eq_left hz] at hf
      exact lt_irrefl _ hf
    let z := (q 0-x)/(k*q 0)
    have hz : 0≤z := div_nonneg (sub_nonneg.mpr h.le) (by positivity)
    have hz' : z≤1/k := by
      dsimp [z]
      rw [mul_comm k (q 0),← div_div]
      apply div_le_div_of_nonneg_right _ hk0.le
      exact (div_le_one hd).mpr (by linarith)
    have hs : (z)^2≤((q 0-x)/q 1)^2 := by
      apply pow_le_pow_left₀ hz
      exact div_le_div_of_nonneg_left (sub_nonneg.mpr h.le) ha0 ha
    have ht' : q 3*z^2≤1/100 := by
      have hh : z≤5/2 := hz'.trans (by
        apply (div_le_iff₀ hk0).mpr
        linarith)
      have hsq : z^2≤(5/2:ℝ)^2 := pow_le_pow_left₀ hz hh 2
      calc
        _ ≤ (1/1000:ℝ)*(5/2)^2 := mul_le_mul ht hsq (sq_nonneg _) (by norm_num)
        _ ≤ _ := by norm_num
    have hL := (loss_lower hq.2.2.2.1 ht').trans (loss_mono hq.2.2.2.1 hs)
    rw [max_eq_left (sub_nonneg.mpr h.le)]
    apply le_trans _ hL
    unfold edgeLoss z
    rw [Real.rpow_two,div_one,max_eq_left (by apply sub_nonneg.mpr; exact (div_le_one hd).mpr h.le)]
    field_simp [hk0.ne',hd.ne']
    ring_nf
    rfl
  · have he : edgeLoss 2 1 1 (q 0) x=0 := by
      unfold edgeLoss
      rw [Real.rpow_two,div_one,max_eq_right (by
        apply sub_nonpos.mpr
        exact (one_le_div hd).mpr (not_lt.mp h))]
      norm_num
    rw [he,mul_zero]
    exact studentLoss_nonneg hq.2.2.2.1 _

theorem normal_peak_bounds {b : ℝ} (hb : 0<b) :
    (79/100:ℝ)/b<peak 2 (sqrt 2*b) ∧ peak 2 (sqrt 2*b)<(4/5:ℝ)/b := by
  rw [HalfNormalProfileRate.peak_eq (show 0<sqrt 2*b by positivity)]
  have hπ := sqrt_pos.mpr pi_pos
  have h2 : 0<sqrt (2:ℝ) := by positivity
  have hp : (sqrt 2*sqrt π)^2=2*π := by rw [mul_pow,sq_sqrt (by norm_num),sq_sqrt pi_pos.le]
  have hp0 : 0<sqrt 2*sqrt π := mul_pos h2 hπ
  have hl : (5/2:ℝ)<sqrt 2*sqrt π := by nlinarith [pi_gt_d2]
  have hu : sqrt 2*sqrt π<200/79 := by nlinarith [pi_lt_d2]
  constructor
  · apply (div_lt_div_iff₀ hb (by positivity)).mpr
    have hh := mul_lt_mul_of_pos_right hu hb
    nlinarith
  · apply (div_lt_div_iff₀ (by positivity) hb).mpr
    have hh := mul_lt_mul_of_pos_right hl hb
    nlinarith

theorem mean_bounds {b : ℝ} (hb : 0<b) :
    HalfNormalProfileRate.m (sqrt 2*b)<(4/5:ℝ)*b := by
  unfold HalfNormalProfileRate.m
  have hπ := sqrt_pos.mpr pi_pos
  have hs : sqrt (2:ℝ)^2=2 := sq_sqrt (by norm_num)
  have hsp : sqrt π^2=π := sq_sqrt pi_pos.le
  have hh : sqrt (2:ℝ)<(4/5)*sqrt π := by nlinarith [pi_gt_d2,sqrt_nonneg (2:ℝ)]
  apply (div_lt_iff₀ hπ).mpr
  nlinarith [mul_lt_mul_of_pos_right hh hb]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def globalFit {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ ∀ p∈D,(∏ i ∈ Finset.range n,density (s.obs i ω) p)≤
    ∏ i ∈ Finset.range n,density (s.obs i ω) q

theorem global_competitive {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) : fit s n ω q := by
  refine ⟨hf.1,?_⟩
  have h := hf.2 (truth b) (truth_mem hb)
  simp_rw [truth_density hb (hobs _)] at h
  change (∏ i ∈ Finset.range n,H b (s.obs i ω))≤_ at h
  have hpos : 0<∏ i∈Finset.range n,H b (s.obs i ω) :=
    Finset.prod_pos fun i _ ↦ H_pos hb _
  rw [Finset.prod_div_distrib]
  exact (one_le_div hpos).mpr h

theorem global_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b) := by
  apply likelihood_consistent hb s m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono_ae
  filter_upwards [positive_sample s] with ω hω
  exact fun hbad hgood ↦ hbad (global_competitive hb s n ω hω hgood)

theorem sum_contrast {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hr : 0<q 2) (hf : globalFit s n ω q) :
    0≤∑ i∈Finset.range n,(-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
      studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
      studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1)) := by
  have hz (i : ℕ) : 0<density (s.obs i ω) (sameBulk q) := by
    rw [sameBulk_density hr (hobs i)]
    exact mul_pos (by positivity) (kernel_pos _ _)
  have h := hf.2 (sameBulk q) (sameBulk_mem hf.1 hr)
  have hp : 0<∏ i∈Finset.range n,density (s.obs i ω) (sameBulk q) :=
    Finset.prod_pos fun i _ ↦ hz i
  have hq0 (i : ℕ) (hi : i∈Finset.range n) : 0<density (s.obs i ω) q := by
    apply lt_of_le_of_ne (density_nonneg hf.1 _)
    intro he
    have hz : ∏ j ∈ Finset.range n,density (s.obs j ω) q=0 := Finset.prod_eq_zero hi he.symm
    linarith
  have hh := log_le_log hp h
  rw [log_prod (fun i hi ↦ (hz i).ne'),log_prod (fun i hi ↦ (hq0 i hi).ne')] at hh
  have he : ∑ i∈Finset.range n,(log (density (s.obs i ω) q)-log (density (s.obs i ω) (sameBulk q)))=
      ∑ i∈Finset.range n,(-log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
      studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
      studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1)) :=
    Finset.sum_congr rfl fun i hi ↦ contrast_formula hf.1 hr (hobs i) (hq0 i hi)
  rw [← he,Finset.sum_sub_distrib]
  linarith

theorem mode_nonneg {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hr : 0<q 2) (hf : globalFit s n ω q) : 0≤q 0 := by
  by_contra! h
  have hsum := sum_contrast hb s hn ω hobs hr hf
  have ht : 0≤q 3 := hf.1.2.2.2.1
  have hl : 0≤log (1+q 1/q 2) := log_nonneg (by linarith [div_nonneg hf.1.1 hr.le])
  have hneg (i : ℕ) : -log (1+q 1/q 2)+studentLoss (q 3) (s.obs i ω/q 2)-
      studentLoss (q 3) (max (s.obs i ω-q 0) 0/q 2)-
      studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1)<0 := by
    have hlt : (s.obs i ω/q 2)^2<(max (s.obs i ω-q 0) 0/q 2)^2 := by
      apply pow_lt_pow_left₀ _ (div_nonneg (hobs i).le hr.le) (by norm_num)
      apply div_lt_div_of_pos_right _ hr
      exact (show s.obs i ω<s.obs i ω-q 0 by linarith).trans_le (le_max_left _ _)
    have hv := loss_strict ht hlt
    linarith [studentLoss_nonneg ht (max (q 0-s.obs i ω) 0/q 1)]
  exact (not_lt_of_ge hsum) (Finset.sum_neg (fun i _ ↦ hneg i) (Finset.nonempty_range_iff.mpr hn.ne'))

noncomputable def crossSum {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  ∑ i∈Finset.range n,studentLoss (q 3) (max (q 0-s.obs i ω) 0/q 1)

theorem cross_nonneg {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) {q : V}
    (hq : q∈D) : 0≤crossSum s n ω q := Finset.sum_nonneg fun i _ ↦ studentLoss_nonneg hq.2.2.2.1 _

theorem local_inequality {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hr : 0<q 2) (hf : globalFit s n ω q)
    (hT : q 1+q 2≤(100/99)*b)
    (hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b) :
    0≤q 0 ∧ q 1≤q 0 ∧ (99/100)*(n:ℝ)*q 1/b+crossSum s n ω q≤(81/100)*(n:ℝ)*q 0/b := by
  have hd := mode_nonneg hb s hn ω hobs hr hf
  have hsum := sum_contrast hb s hn ω hobs hr hf
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hg := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ gain_upper hf.1 hr (hobs i) hd
  simp only [Finset.sum_sub_distrib] at hg hsum
  simp only [Finset.sum_add_distrib,Finset.sum_neg_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hsum
  have he : ∑ i∈Finset.range n,(1+q 3)*q 0*s.obs i ω/(q 2)^2=
      (n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2) := by
    unfold empiricalMean
    simp only [smul_eq_mul,id_eq,← Finset.sum_div,← Finset.mul_sum]
    field_simp [hn'.ne',hr.ne']
  rw [he] at hg
  have hG := mul_le_mul_of_nonneg_left hM (mul_nonneg hn'.le hd)
  have hL := log_lower (div_nonneg hf.1.1 hr.le)
  have hT0 := hf.1.2.2.1
  have hL' : q 1/(q 1+q 2)≤log (1+q 1/q 2) := by
    have he : 1+q 1/q 2=(q 1+q 2)/q 2 := by field_simp; ring
    rw [he] at hL ⊢
    rw [div_div_div_cancel_right₀ hr.ne'] at hL
    exact hL
  have hK : (99/100)*q 1/b≤log (1+q 1/q 2) := by
    apply le_trans _ hL'
    have h := div_le_div_of_nonneg_left hf.1.1 hT0 hT
    convert h using 1 <;> ring
  have hN := mul_le_mul_of_nonneg_left hK hn'.le
  have hfinal : (99/100)*(n:ℝ)*q 1/b+crossSum s n ω q≤(81/100)*(n:ℝ)*q 0/b := by
    have hh : (n:ℝ)*log (1+q 1/q 2)+crossSum s n ω q≤(n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2) := by
      unfold crossSum
      linarith only [hsum,hg]
    have hN' : (99/100)*(n:ℝ)*q 1/b≤(n:ℝ)*log (1+q 1/q 2) := by convert hN using 1 <;> ring
    have hG' : (n:ℝ)*q 0*((1+q 3)*empiricalMean s id n ω/(q 2)^2)≤(81/100)*(n:ℝ)*q 0/b := by convert hG using 1 <;> ring
    linarith only [hh,hN',hG']
  refine ⟨hd,?_,hfinal⟩
  have hX := cross_nonneg s n ω hf.1
  have hY : (99/100)*(n:ℝ)*q 1/b≤(81/100)*(n:ℝ)*q 0/b := by linarith
  have hB := mul_le_mul_of_nonneg_right hY hb.le
  have hC : (99/100)*(n:ℝ)*q 1≤(81/100)*(n:ℝ)*q 0 := by
    simpa only [div_mul_cancel₀ _ hb.ne'] using hB
  by_contra! hh
  nlinarith [mul_pos hn' (sub_pos.mpr hh),mul_nonneg hn'.le hd]

theorem edge_sum_lower {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) (ht : q 3≤1/1000)
    (hd : 0<q 0) {k : ℝ} (hk : (2/5:ℝ)≤k) (ha : q 1≤k*q 0) :
    (99/100)/(2*k^2)*edgeSum s n 1 1 (q 0) ω≤crossSum s n ω q := by
  have hp := global_competitive hb s n ω hobs hf
  have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<density (s.obs i ω) q := by
    apply lt_of_le_of_ne (density_nonneg hf.1 _)
    intro he
    have hz : ∏ j∈Finset.range n,density (s.obs j ω) q/H b (s.obs j ω)=0 :=
      Finset.prod_eq_zero hi (by rw [← he,zero_div])
    linarith [hp.2]
  unfold crossSum edgeSum
  rw [Finset.mul_sum]
  exact Finset.sum_le_sum fun i hi ↦ edge_lower hf.1 ht hk (hobs i) hd ha (hpos i hi)

/-- On the local event, a sufficiently large mode cannot win:
the lower crossing bound is combined with the leakage
normalization cost on a finite cover of their ratio. -/
theorem mode_excluded {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) (hr : 0<q 2)
    (hT : q 1+q 2≤(100/99)*b) (ht : q 3≤1/1000)
    (hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b)
    (hd : 0<q 0) (he : (79/300)*(n:ℝ)*q 0/b≤edgeSum s n 1 1 (q 0) ω) : False := by
  obtain ⟨_,ha,hL⟩ := local_inequality hb s hn ω hobs hr hf hT hM
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hpositive : 0<(n:ℝ)*q 0/b := by positivity
  have H (k : ℝ) (hk : (2/5:ℝ)≤k) (hak : q 1≤k*q 0) :
      (99/100)/(2*k^2)*((79/300)*(n:ℝ)*q 0/b)≤crossSum s n ω q :=
    (mul_le_mul_of_nonneg_left he (by positivity)).trans (edge_sum_lower hb s hn ω hobs hf ht hd hk hak)
  have Hwidth (k : ℝ) (h : k*q 0≤q 1) :
      (99/100)*k*((n:ℝ)*q 0/b)≤(99/100)*(n:ℝ)*q 1/b := by
    have hh := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right h hb.le) (show 0≤(99/100:ℝ)*(n:ℝ) by positivity)
    convert hh using 1 <;> ring
  by_cases h1 : q 1≤(2/5)*q 0
  · have h := H (2/5) (by norm_num) h1
    have hnon : 0≤(99/100)*(n:ℝ)*q 1/b := by positivity [hf.1.1]
    norm_num at h
    ring_nf at h hL hnon hpositive
    linarith
  by_cases h2 : q 1≤(11/20)*q 0
  · have h := H (11/20) (by norm_num) h2
    have hW := Hwidth (2/5) (le_of_not_ge h1)
    norm_num at h hW
    ring_nf at h hW hL hpositive
    linarith
  by_cases h3 : q 1≤(7/10)*q 0
  · have h := H (7/10) (by norm_num) h3
    have hW := Hwidth (11/20) (le_of_not_ge h2)
    norm_num at h hW
    ring_nf at h hW hL hpositive
    linarith
  by_cases h4 : q 1≤(9/10)*q 0
  · have h := H (9/10) (by norm_num) h4
    have hW := Hwidth (7/10) (le_of_not_ge h3)
    norm_num at h hW
    ring_nf at h hW hL hpositive
    linarith
  · have hW := Hwidth (9/10) (le_of_not_ge h4)
    have h := cross_nonneg s n ω hf.1
    norm_num at hW
    ring_nf at hW hL hpositive
    linarith

theorem local_ball {b : ℝ} (hb : 0<b) {δ : ℝ} (hδ : 0<δ) :
    ∃ r>0,∀ q : V,dist q (truth b)<r →
      0<q 2 ∧ q 1+q 2≤100/99*b ∧ q 3≤1/1000 ∧
        (1+q 3)*(4/5*b)/(q 2)^2≤(81/100)/b ∧ q 0<δ := by
  have hc (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hP : ContinuousAt (fun q : V ↦ (1+q 3)*(4/5*b)/(q 2)^2) (truth b) :=
    (((hc 3).continuousAt.const_add 1).mul_const _).div ((hc 2).continuousAt.pow 2) (pow_ne_zero _ hb.ne')
  have hP0 : (1+(truth b) 3)*(4/5*b)/((truth b) 2)^2<(81/100)/b := by
    simp [truth]
    field_simp
    nlinarith
  have h₁ := (hc 2).continuousAt.eventually (Ioi_mem_nhds (show 0<(truth b) 2 from hb))
  have h₂ := ((hc 1).add (hc 2)).continuousAt.eventually (Iio_mem_nhds (show (truth b) 1+(truth b) 2<100/99*b by simp [truth]; linarith))
  have h₃ := (hc 3).continuousAt.eventually (Iio_mem_nhds (show (truth b) 3<1/1000 by norm_num [truth]))
  have h₄ := hP.eventually (Iio_mem_nhds hP0)
  have h₅ := (hc 0).continuousAt.eventually (Iio_mem_nhds (show (truth b) 0<δ from hδ))
  obtain ⟨r,hr,hs⟩ := Metric.mem_nhds_iff.mp ((((h₁.and h₂).and h₃).and h₄).and h₅)
  refine ⟨r,hr,fun q hq ↦ ?_⟩
  obtain ⟨⟨⟨⟨ha,hb'⟩,hc'⟩,hd'⟩,he'⟩ := hs hq
  exact ⟨ha,hb'.le,hc'.le,hd'.le,he'⟩

/-- All-free half-normal SSTD corner: both edge coordinates are
globally n-tight, with the inverse-df parameter free throughout
the maximization, including finite-df and df-two competitors. -/
theorem global_edge_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ ((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*(m.estimate n ω) 1)) := by
  have hb' : 0<sqrt 2*b := by positivity
  have hmean : 79/300/b<edgeMean 2 (sqrt 2*b) 1 1 := by
    unfold edgeMean
    norm_num
    have h := (normal_peak_bounds hb).1
    have he : (79/300:ℝ)/b=(79/100/b)/3 := by ring
    rw [he]
    exact div_lt_div_of_pos_right h (by norm_num)
  obtain ⟨δ,hδ,C,hC,hpeel⟩ := HalfHeldCrossingRate.edge_uniform_lower
    (v:=2) (b:=sqrt 2*b) (a:=1) (d:=1) (M:=79/300/b)
    (by norm_num) hb' one_pos one_pos (by positivity) hmean s
  obtain ⟨r,hr,hball⟩ := local_ball hb hδ
  have hloc := global_consistent hb s m hf
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | dist (m.estimate n ω) (truth b)<r}
  let J (n : ℕ) := {ω | empiricalMean s id n ω<4/5*b}
  let F (n : ℕ) := {ω | ¬globalFit s n ω (m.estimate n ω)}
  let E := {ω | ∀ i,0<s.obs i ω}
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
  have ht := (hG.add hJ).add hF
  have ht' : Tendsto (fun n ↦ P (G n)ᶜ+P (J n)ᶜ+P (F n)) atTop (𝓝 0) := by simpa using ht
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have heη : e+e≤η := by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _
  obtain ⟨B,hB,hBt⟩ : ∃ B>0,ENNReal.ofReal (C/B)<e := by
    have hlim : Tendsto (fun B : ℝ ↦ ENNReal.ofReal (C/B)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp
        (tendsto_inv_atTop_zero.const_mul C)
    exact ((eventually_gt_atTop (0:ℝ)).and (hlim.eventually (Iio_mem_nhds he))).exists
  refine ⟨B,hB.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),ht'.eventually (Iio_mem_nhds he)] with n hn hnG
  let Bad := {ω | ∃ w : ℝ, B/(n:ℝ)≤w ∧ w<δ ∧ edgeSum s n 1 1 w ω<(79/300/b)*(n:ℝ)*w}
  have hsub : {ω | B<‖((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*(m.estimate n ω) 1)‖}⊆
      (((G n)ᶜ∪(J n)ᶜ)∪F n)∪Eᶜ∪Bad := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,mem_compl_iff,not_or,not_not] at hbad
    obtain ⟨⟨⟨⟨hg,hj⟩,hfit⟩,hobs⟩,hnot⟩ := hbad
    let q := m.estimate n ω
    have hfit' : globalFit s n ω q := by simpa [F,q] using hfit
    obtain ⟨hr',hT,hshape,hbulk,hdδ⟩ := hball q hg
    have hmean' : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b := by
      apply le_trans _ hbulk
      gcongr
      · linarith [hfit'.1.2.2.2.1]
      · exact (show empiricalMean s id n ω<4/5*b from hj).le
    obtain ⟨hd,ha,_⟩ := local_inequality hb s hn ω hobs hr' hfit' hT hmean'
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hdB : B<(n:ℝ)*q 0 := by
      change B<‖((n:ℝ)*q 0,(n:ℝ)*q 1)‖ at hω
      rw [Prod.norm_def,Real.norm_of_nonneg (mul_nonneg hn'.le hd),
        Real.norm_of_nonneg (mul_nonneg hn'.le hfit'.1.1),
        max_eq_left (mul_le_mul_of_nonneg_left ha hn'.le)] at hω
      exact hω
    have hqpos : 0<q 0 := by by_contra! hh; nlinarith [mul_nonpos_of_nonneg_of_nonpos hn'.le hh]
    have hdB' : B/(n:ℝ)≤q 0 := (div_le_iff₀ hn').mpr (by linarith [hdB])
    have he' : (79/300/b)*(n:ℝ)*q 0≤edgeSum s n 1 1 (q 0) ω := by
      by_contra! h
      exact hnot ⟨q 0,hdB',hdδ,h⟩
    apply mode_excluded hb s hn ω hobs hfit' hr' hT hshape hmean' hqpos
    convert he' using 1 <;> ring
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P (G n)ᶜ+P (J n)ᶜ+P (F n)+P Eᶜ+P Bad := by
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left
          ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _)
    _ ≤ P (G n)ᶜ+P (J n)ᶜ+P (F n)+ENNReal.ofReal (C/B) := by
      rw [hE,add_zero]
      exact add_le_add_right (hpeel hn hB) _
    _ < e+e := ENNReal.add_lt_add hnG hBt
    _ ≤ η := heη

end Sample

#print axioms global_edge_rate
#print axioms mode_excluded
#print axioms mode_nonneg
#print axioms global_consistent
#print axioms contrast_formula
#print axioms gain_upper
end Asymptotics.HalfStudentNormalRate
end
