module
public import Asymptotics.Families.HalfNormalSelectionRate
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfNormalSelectionWidth
open HalfNormalSelectionConfine HalfNormalSelectionRate
open HalfStudentNormalConfine (Q H kernel_pos)
open HalfNormalProfileRate (quadraticMean)
open SgedHalfFaceExperiment (halfLaw half_probability)

noncomputable def fixedEdge (q : V) (r : ℝ) : V := WithLp.toLp 2 ![q 0,r,r/(r+transition q)]

theorem fixed_mem {q : V} (hq : q∈D) (hs : 0<q 2) {r : ℝ} (hr : 0<r) :
    fixedEdge q r∈D := by
  have ha := transition_nonneg hq hs
  have hsum : 0<r+transition q := by positivity
  have h1 := div_pos hr hsum
  have h2 : r/(r+transition q)≤1 := (div_le_one hsum).mpr (by linarith)
  exact ⟨hr,by exact ⟨by change -(1:ℝ)≤r/(r+transition q); linarith,h2⟩⟩

theorem fixed_transition {q : V} (hq : q∈D) (hs : 0<q 2) {r : ℝ} (hr : 0<r) :
    transition (fixedEdge q r)=transition q := by
  have ha := transition_nonneg hq hs
  have hsum : 0<r+transition q := by positivity
  change r*(1-r/(r+transition q))/(r/(r+transition q))=transition q
  field_simp [hr.ne',hsum.ne']
  ring

theorem transition_zero_iff {q : V} (hq : q∈D) (hs : 0<q 2) :
    transition q=0 ↔ q 2=1 := by
  unfold transition
  constructor
  · intro h
    have hz := (div_eq_zero_iff.mp h).resolve_right hs.ne'
    have hz' := (mul_eq_zero.mp hz).resolve_left hq.1.ne'
    linarith
  · intro h; simp [h]

theorem fixed_sel {q : V} (hq : q∈D) (hs : 0<q 2) {r : ℝ} (hr : 0<r) (x : ℝ) :
    selection ((fixedEdge q r) 2) ((x-(fixedEdge q r) 0)/(fixedEdge q r) 1)=
    selection (q 2) ((x-q 0)/q 1) := by
  have hp := fixed_mem hq hs hr
  have hs' : 0<(fixedEdge q r) 2 := div_pos hr (by positivity [transition_nonneg hq hs])
  have ha := fixed_transition hq hs hr
  by_cases h : q 2=1
  · have h1 := (transition_zero_iff hp hs').mp (ha.trans ((transition_zero_iff hq hs).mpr h))
    rw [h1,h]
    simp only [selection,ite_true]
    change (if 0≤(x-q 0)/r then (1:ℝ) else 0)=(if 0≤(x-q 0)/q 1 then 1 else 0)
    have he1 : 0≤(x-q 0)/r ↔ 0≤x-q 0 := by rw [le_div_iff₀ hr,zero_mul]
    have he2 : 0≤(x-q 0)/q 1 ↔ 0≤x-q 0 := by rw [le_div_iff₀ hq.1,zero_mul]
    by_cases hz : 0≤x-q 0 <;> simp [he1,he2,hz]
  · have h1 : (fixedEdge q r) 2≠1 := by
      intro hz
      have h2 := (transition_zero_iff hp hs').mpr hz
      rw [ha] at h2
      exact h ((transition_zero_iff hq hs).mp h2)
    rw [selection_transition hp ⟨hs',lt_of_le_of_ne hp.2.2 h1⟩,
      selection_transition hq ⟨hs,lt_of_le_of_ne hq.2.2 h⟩,ha]
    rfl

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- SN's physical surviving-width profile is exact even with the hard
selection endpoint available: the selection factors cancel when the
physical transition width is held fixed. -/
theorem width_profile {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) {q : V} (hq : globalFit s n ω q) (hs : 0<q 2) :
    (q 1)^2=empiricalMean s (fun x ↦ (x-q 0)^2) n ω := by
  let S := ∑ i∈Finset.range n,(s.obs i ω-q 0)^2
  let G (r : ℝ) := -(n:ℝ)*log r-S/(2*r^2)
  have hsel (i : ℕ) (hi : i∈Finset.range n) : 0<selection (q 2) ((s.obs i ω-q 0)/q 1) :=
    sel_pos_of_density hq.1 (fit_pos s n ω hx hq i hi)
  have hmax : IsMaxOn G (Ioi (0:ℝ)) (q 1) := by
    intro r hr
    have hr' : 0<r := hr
    let p := fixedEdge q r
    have hp := fixed_mem hq.1 hs hr'
    have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<density (s.obs i ω) p := by
      unfold density
      rw [fixed_sel hq.1 hs hr']
      exact mul_pos (mul_pos (div_pos two_pos hr') (kernel_pos _ _)) (hsel i hi)
    have H := log_le_log (Finset.prod_pos hpos) (hq.2 p hp)
    rw [log_prod (fun i hi ↦ (hpos i hi).ne'),log_prod (fun i hi ↦ (fit_pos s n ω hx hq i hi).ne')] at H
    have he (i : ℕ) (hi : i∈Finset.range n) :
        log (density (s.obs i ω) p)-log (density (s.obs i ω) q)=
        log (q 1)-log r+(s.obs i ω-q 0)^2/(2*(q 1)^2)-(s.obs i ω-q 0)^2/(2*r^2) := by
      unfold density
      rw [fixed_sel hq.1 hs hr',log_mul (by positivity [kernel_pos 0 ((s.obs i ω-p 0)/p 1),hp.1]) (hsel i hi).ne',
        log_mul (by positivity [kernel_pos 0 ((s.obs i ω-q 0)/q 1),hq.1.1]) (hsel i hi).ne',
        log_mul (by positivity [hp.1]) (kernel_pos _ _).ne',
        log_mul (by positivity [hq.1.1]) (kernel_pos _ _).ne',
        show p 1=r by rfl,show p 0=q 0 by rfl,
        log_div two_ne_zero hr'.ne',log_div two_ne_zero hq.1.1.ne',
        HalfStudentNormalRate.kernel_log (by norm_num : (0:ℝ)∈Icc 0 1) ((s.obs i ω-q 0)/r),
        HalfStudentNormalRate.kernel_log (by norm_num : (0:ℝ)∈Icc 0 1) ((s.obs i ω-q 0)/q 1)]
      simp [Twopiece2HalfJoint.studentLoss]
      ring
    have heq := Finset.sum_congr (s₁:=Finset.range n) rfl he
    simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
      nsmul_eq_mul,← Finset.sum_div] at heq
    change _≤G (q 1)
    change (∑ i∈Finset.range n,log (density (s.obs i ω) p))-(∑ i∈Finset.range n,log (density (s.obs i ω) q))=
      (n:ℝ)*log (q 1)-(n:ℝ)*log r+S/(2*(q 1)^2)-S/(2*r^2) at heq
    unfold G
    ring_nf at heq ⊢
    linarith only [heq,H]
  have hd := ((hasDerivAt_log hq.1.1.ne').const_mul (-(n:ℝ))).sub
    ((hasDerivAt_const (q 1) S).div (((hasDerivAt_id (q 1)).pow 2).const_mul 2)
      (by change 2*(q 1)^2≠0; exact mul_ne_zero (by norm_num) (pow_ne_zero _ hq.1.1.ne')))
  have hd' : HasDerivAt G (-(n:ℝ)/(q 1)+S/(q 1)^3) (q 1) := by
    convert hd using 1
    · funext r; simp [G]
    · simp
      field_simp [hq.1.1.ne']
      ring
  have hz := (hmax.isLocalMax (Ioi_mem_nhds hq.1.1)).hasDerivAt_eq_zero hd'
  have hq1 := hq.1.1.ne'
  have hn0 : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  unfold empiricalMean
  change (q 1)^2=(n:ℝ)⁻¹*S
  field_simp [hq1] at hz
  field_simp [hn0]
  linarith

theorem profile_eq {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n)
    (ω : Ω) (hx : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) (hs : 0<q 2) :
    (q 1)^2-quadraticMean s n ω= -2*q 0*empiricalMean s id n ω+(q 0)^2 := by
  rw [width_profile s hn ω hx hf hs]
  unfold quadraticMean empiricalMean
  simp only [smul_eq_mul,id_eq]
  simp_rw [show ∀ x : ℝ,(x-q 0)^2=x^2-2*q 0*x+(q 0)^2 by intro x; ring]
  rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  ring

theorem width_correction_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω 1)^2-quadraticMean s n ω)) := by
  let _ := half_probability (v:=2) (by norm_num) (show 0<sqrt 2*b by positivity)
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (halfLaw 2 (sqrt 2*b)))
  have hrate := global_edge_rate hb s m hf
  have hcons := global_consistent hb s m hf
  rw [Consistent,tendstoInMeasure_iff_dist] at hcons
  obtain ⟨r,hr,hball⟩ := local_ball hb (δ:=1) one_pos
  let G (n : ℕ) := {ω | ¬dist (m.estimate n ω) (truth b)<r}
  let F (n : ℕ) := {ω | ¬globalFit s n ω (m.estimate n ω)}
  let J (n : ℕ) := {ω | ¬|empiricalMean s id n ω-HalfNormalProfileRate.m (sqrt 2*b)|<1}
  let E := {ω | ¬∀ i,0<s.obs i ω}
  have hG : Tendsto (fun n ↦ P (G n)) atTop (𝓝 0) := by simpa [G,not_lt] using hcons r hr
  have hJ : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := HalfStudentNormalBulk.empirical_near s measurable_id
      (HalfNormalProfileRate.x_integrable (show 0<sqrt 2*b by positivity)) (e:=1) one_pos
    rwa [show (∫ x,id x ∂Q b)=HalfNormalProfileRate.m (sqrt 2*b) from HalfNormalProfileRate.moment_one (by positivity)] at h
  have hE : P E=0 := ae_iff.mp (HalfStudentNormalConfine.positive_sample s)
  have hsum : Tendsto (fun n ↦ P (G n)+P (F n)+P (J n)) atTop (𝓝 0) := by simpa [F] using (hG.add hf).add hJ
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hBt⟩ := hrate e he
  let M := HalfNormalProfileRate.m (sqrt 2*b)+1
  have hM : 0<M := by unfold M HalfNormalProfileRate.m; positivity
  refine ⟨2*B*M+B^2,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hBt,hsum.eventually (Iio_mem_nhds he)] with n hn htail hsmall
  let T := {ω | B<‖((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*transition (m.estimate n ω))‖}
  have hsub : {ω | 2*B*M+B^2<‖(n:ℝ)*((m.estimate n ω 1)^2-quadraticMean s n ω)‖}⊆
      (((G n∪F n)∪J n)∪E)∪T := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,G,F,J,E,T,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨⟨hg,hf'⟩,hj⟩,hx⟩,ht⟩ := hbad
    let q := m.estimate n ω
    have hs := (hball q hg).2.1
    have h := profile_eq s hn ω hx hf' hs
    have hn1 : 1≤(n:ℝ) := Nat.one_le_cast.mpr hn
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hnorm := not_lt.mp ht
    rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hnorm
    have hd : |(n:ℝ)*q 0|≤B := hnorm.1
    have hd' : |q 0|≤B := by
      rw [abs_mul,abs_of_nonneg hn0.le] at hd
      exact (le_mul_of_one_le_left (abs_nonneg _) hn1).trans hd
    have hmean : |empiricalMean s id n ω|≤M := by
      have hh := abs_add_le (empiricalMean s id n ω-HalfNormalProfileRate.m (sqrt 2*b)) (HalfNormalProfileRate.m (sqrt 2*b))
      have hm0 : 0≤HalfNormalProfileRate.m (sqrt 2*b) := by unfold HalfNormalProfileRate.m; positivity
      rw [sub_add_cancel,abs_of_nonneg hm0] at hh
      unfold M
      linarith
    have hU := abs_add_le (-(2:ℝ)*((n:ℝ)*q 0)*empiricalMean s id n ω) (((n:ℝ)*q 0)*q 0)
    have heq : (n:ℝ)*((q 1)^2-quadraticMean s n ω)=
        -(2:ℝ)*((n:ℝ)*q 0)*empiricalMean s id n ω+((n:ℝ)*q 0)*q 0 := by rw [h]; ring
    change 2*B*M+B^2<‖(n:ℝ)*((q 1)^2-quadraticMean s n ω)‖ at hω
    rw [Real.norm_eq_abs,heq] at hω
    have h1 := mul_le_mul hd hmean (abs_nonneg _) hB
    have h2 := mul_le_mul hd hd' (abs_nonneg _) hB
    simp only [abs_mul,abs_neg,abs_of_nonneg (by norm_num : (0:ℝ)≤2)] at hU
    rw [abs_mul,abs_of_nonneg hn0.le] at h1 h2
    rw [abs_of_nonneg hn0.le] at hU
    ring_nf at h1 h2 hU hω
    linarith only [hU,h1,h2,hω]
  have hsmall' : P (G n)+P (F n)+P (J n)+P E<e := by rwa [hE,add_zero]
  exact ((measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add_left ((measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _))).trans_lt
    ((ENNReal.add_lt_add hsmall' htail).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))

/-- Actual scale marginal, not merely the formal normal score limit.
The moving join affects the fitted squared scale by only O_P(1/n). -/
theorem squared_width_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n:ℕ) ω ↦ sqrt n*((m.estimate n ω 1)^2-b^2)) atTop
      (fun z : ℝ ↦ (sqrt 2*b)^3/2*z) (fun _ ↦ P)
      (gaussianReal 0 (2/(sqrt 2*b)^2).toNNReal) := by
  let B := sqrt 2*b
  have hB : 0<B := by positivity
  have hq : HalfNormalProfileRate.q B=b^2 := by
    unfold HalfNormalProfileRate.q B
    rw [mul_pow,sq_sqrt (by norm_num)]; ring
  have hz := (HalfFaceGedBulk.score_clt (v:=2) (by norm_num) hB s).continuous_comp
    (g:=fun z : ℝ ↦ B^3/2*z) (by fun_prop)
  have hZ : TendstoInDistribution (fun (n:ℕ) ω ↦ sqrt n*(quadraticMean s n ω-b^2)) atTop
      (fun z : ℝ ↦ B^3/2*z) (fun _ ↦ P) (gaussianReal 0 (2/B^2).toNNReal) := by
    apply hz.congr
    · intro n
      exact ae_of_all _ fun ω ↦ by
        by_cases hn : n=0
        · subst n; simp [normalizedScore]
        · change B^3/2*normalizedScore s (HalfFaceGedBulk.score 2 B) n ω=sqrt n*(quadraticMean s n ω-b^2)
          rw [← hq]
          exact (HalfNormalMLE.score_moment hB s (Nat.pos_of_ne_zero hn) ω).symm
    · exact ae_of_all _ fun z ↦ rfl
  have h := HalfNormalMLE.sqrt_tight_vanishes _ (width_correction_rate hb s m hf)
  have herr : TendstoInMeasure P (fun (n:ℕ) ω ↦ sqrt n*((m.estimate n ω 1)^2-b^2)-
      sqrt n*(quadraticMean s n ω-b^2)) atTop (fun _ ↦ 0) := by
    apply h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    ring
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hZ herr (fun n ↦
    ((((PiLp.continuous_apply 2 _ (1:Fin 3)).measurable.comp (m.measurable_estimate n)).pow_const 2).sub_const _).aemeasurable.const_mul _)

end Sample
#print axioms squared_width_limit
#print axioms width_correction_rate
#print axioms width_profile
end Asymptotics.HalfNormalSelectionWidth
end
