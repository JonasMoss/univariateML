module
public import Asymptotics.Families.HalfSelectionLayer

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfNormalSelectionRate
open HalfNormalSelectionConfine
open HalfStudentNormalConfine (Q H H_pos positive_sample kernel_pos)
open SgedHalfFaceExperiment (halfLaw halfDensity peak halfDensity_nonneg peak_pos half_probability)
open HalfNormalSelectionMargin
open UnivariateML.SkewLSGaussian (Φ cdf_lt_one cdf_pos)
open Twopiece3UniformCounts (count count_nonneg)

noncomputable def transition (q : V) := q 1*(1-q 2)/q 2
noncomputable def sameBulk (q : V) : V := WithLp.toLp 2 ![0,q 1,1]
noncomputable def c (b : ℝ) := HalfNormalProfileRate.m (sqrt 2*b)/b^2
noncomputable def κ := (1-Φ 1)/32
theorem κ_pos : 0<κ := div_pos (sub_pos.mpr (cdf_lt_one _)) (by norm_num)
theorem κ_lt : κ<1 := by unfold κ; linarith [cdf_pos 1]
theorem c_pos {b : ℝ} (hb : 0<b) : 0<c b := by unfold c HalfNormalProfileRate.m; positivity
theorem c_eq_peak {b : ℝ} (hb : 0<b) : c b=peak 2 (sqrt 2*b) := by
  rw [HalfNormalProfileRate.peak_eq (show 0<sqrt 2*b by positivity)]
  unfold c HalfNormalProfileRate.m
  have h : sqrt (2:ℝ)≠0 := by positivity
  field_simp [hb.ne',h,(sqrt_pos.mpr pi_pos).ne']
  nlinarith [sq_sqrt (by norm_num : 0≤(2:ℝ))]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def globalFit {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ ∀ p∈D,(∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

theorem global_competitive {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) : fit s n ω q := by
  refine ⟨hf.1,?_⟩
  have h := hf.2 (truth b) (truth_mem hb)
  simp_rw [density_truth hb (hx _)] at h
  have hp : 0<∏ i∈Finset.range n,H b (s.obs i ω) := Finset.prod_pos fun i _ ↦ H_pos hb _
  rw [Finset.prod_div_distrib]
  exact (one_le_div hp).mpr h

theorem global_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b) := by
  apply likelihood_consistent hb s m
  have hE : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (HalfStudentNormalConfine.positive_sample s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have hsub : {ω | ¬fit s n ω (m.estimate n ω)}⊆{ω | ¬globalFit s n ω (m.estimate n ω)}∪{ω | ¬∀ i,0<s.obs i ω} := by
    intro ω hω
    by_contra hh
    have h1 : globalFit s n ω (m.estimate n ω) := by by_contra h; exact hh (Or.inl h)
    have h2 : ∀ i,0<s.obs i ω := by by_contra h; exact hh (Or.inr h)
    exact hω (global_competitive hb s n ω h2 h1)
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans_eq (by rw [hE,add_zero]))

theorem base_mem {q : V} (hq : q∈D) : sameBulk q∈D := by exact ⟨hq.1,by norm_num [sameBulk]⟩

theorem base_density {q : V} (hq : q∈D) {x : ℝ} (hx : 0<x) :
    density x (sameBulk q)=2/q 1*TwoPieceStudentRegular.kernel 0 (x/q 1) := by
  unfold density sameBulk selection
  simp [div_nonneg hx.le hq.1.le]

theorem fit_pos {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (hx : ∀ i,0<s.obs i ω)
    {q : V} (hf : globalFit s n ω q) (i : ℕ) (hi : i∈Finset.range n) :
    0<density (s.obs i ω) q := by
  have hbase (j : ℕ) : 0<density (s.obs j ω) (sameBulk q) := by
    rw [base_density hf.1 (hx j)]
    exact mul_pos (by positivity [hf.1.1]) (kernel_pos _ _)
  have hp := Finset.prod_pos (s:=Finset.range n) (fun j _ ↦ hbase j)
  apply lt_of_le_of_ne (density_nonneg hf.1 _)
  intro h
  have hz := Finset.prod_eq_zero (f:=fun j ↦ density (s.obs j ω) q) hi h.symm
  have ho := hf.2 (sameBulk q) (base_mem hf.1)
  linarith

theorem sel_pos_of_density {q : V} (hq : q∈D) {x : ℝ} (h : 0<density x q) :
    0<selection (q 2) ((x-q 0)/q 1) := by
  have hh : 0<2/q 1*TwoPieceStudentRegular.kernel 0 ((x-q 0)/q 1) := by positivity [hq.1,kernel_pos 0 ((x-q 0)/q 1)]
  exact pos_of_mul_pos_right h hh.le

theorem contrast {q : V} (hq : q∈D) {x : ℝ} (hx : 0<x) (hp : 0<density x q) :
    log (density x q)-log (density x (sameBulk q))=
      q 0*x/(q 1)^2-(q 0)^2/(2*(q 1)^2)+log (selection (q 2) ((x-q 0)/q 1)) := by
  have hsel := sel_pos_of_density hq hp
  rw [base_density hq hx]
  unfold density
  rw [log_mul (by positivity [hq.1,kernel_pos 0 ((x-q 0)/q 1)]) hsel.ne',
    log_mul (by positivity [hq.1]) (kernel_pos _ _).ne',
    log_mul (by positivity [hq.1]) (kernel_pos _ _).ne']
  rw [HalfStudentNormalRate.kernel_log (by norm_num : (0:ℝ)∈Icc 0 1) ((x-q 0)/q 1),HalfStudentNormalRate.kernel_log (by norm_num : (0:ℝ)∈Icc 0 1) (x/q 1)]
  simp [Twopiece2HalfJoint.studentLoss]
  ring

theorem sum_contrast {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) :
    0≤(n:ℝ)*q 0*(empiricalMean s id n ω)/(q 1)^2-(n:ℝ)*(q 0)^2/(2*(q 1)^2)+
      ∑ i∈Finset.range n,log (selection (q 2) ((s.obs i ω-q 0)/q 1)) := by
  have hp := hf.2 (sameBulk q) (base_mem hf.1)
  have hbase (i : ℕ) : 0<density (s.obs i ω) (sameBulk q) := by
    rw [base_density hf.1 (hx i)]
    exact mul_pos (by positivity [hf.1.1]) (kernel_pos _ _)
  have hh := log_le_log (Finset.prod_pos (s:=Finset.range n) (fun i _ ↦ hbase i)) hp
  rw [log_prod (fun i _ ↦ (hbase i).ne'),log_prod (fun i hi ↦ (fit_pos s n ω hx hf i hi).ne')] at hh
  have he := Finset.sum_congr (s₁:=Finset.range n) rfl (fun i hi ↦ contrast hf.1 (hx i) (fit_pos s n ω hx hf i hi))
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_div,
    ← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at he
  have hM : (∑ i∈Finset.range n,s.obs i ω)=(n:ℝ)*empiricalMean s id n ω := by
    unfold empiricalMean
    simp only [smul_eq_mul,id_eq]
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  rw [hM] at he
  have h' : 0≤(q 0*((n:ℝ)*empiricalMean s id n ω))/(q 1)^2-(n:ℝ)*((q 0)^2/(2*(q 1)^2))+
      ∑ i∈Finset.range n,log (selection (q 2) ((s.obs i ω-q 0)/q 1)) := by linarith
  ring_nf at h' ⊢
  exact h'

theorem mode_nonneg {b : ℝ} (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) {q : V} (hf : globalFit s n ω q) : 0≤q 0 := by
  have h := sum_contrast s hn ω hx hf
  have hlog : (∑ i∈Finset.range n,log (selection (q 2) ((s.obs i ω-q 0)/q 1)))≤0 :=
    Finset.sum_nonpos fun i hi ↦ log_nonpos (sel_bounds _ _).1 (sel_bounds _ _).2
  have hmean : 0<empiricalMean s id n ω := by
    unfold empiricalMean
    exact mul_pos (inv_pos.mpr (Nat.cast_pos.mpr hn)) (Finset.sum_pos (fun i _ ↦ hx i) (Finset.nonempty_range_iff.mpr hn.ne'))
  by_contra! hd
  have hneg : (n:ℝ)*q 0*empiricalMean s id n ω/(q 1)^2<0 := div_neg_of_neg_of_pos
    (mul_neg_of_neg_of_pos (mul_neg_of_pos_of_neg (Nat.cast_pos.mpr hn) hd) hmean)
    (sq_pos_of_pos hf.1.1)
  linarith [show 0≤(n:ℝ)*(q 0)^2/(2*(q 1)^2) by positivity]

theorem transition_nonneg {q : V} (hq : q∈D) (hs : 0<q 2) : 0≤transition q :=
  div_nonneg (mul_nonneg hq.1.le (sub_nonneg.mpr hq.2.2)) hs.le

theorem selection_transition {q : V} (hq : q∈D) (hs : q 2∈Ioo (0:ℝ) 1) (x : ℝ) :
    selection (q 2) ((x-q 0)/q 1)=Φ ((x-q 0)/transition q) := by
  unfold selection alpha transition
  rw [ite_eq_right hs.2.ne,ite_eq_right (show q 2≠ -1 by linarith [hs.1]),abs_of_pos hs.1]
  congr 1
  field_simp [hs.1.ne',hq.1.ne',sub_ne_zero.mpr (Ne.symm hs.2.ne)]

/-- The population margin and uniform count allowance imply a
deterministic n-rate inequality for every locally competitive fit. -/
theorem local_bound {b B : ℝ} (hb : 0<b) (hB : 0<B) (s : IIDSample P (Q b))
    {n : ℕ} (hn : 0<n) (ω : Ω) (hx : ∀ i,0<s.obs i ω) {q : V}
    (hf : globalFit s n ω q) (hs : 0<q 2)
    (hcoef : empiricalMean s id n ω/(q 1)^2≤c b*(1+κ/4))
    (hcount : ∀ y∈Ioc (0:ℝ) (2*max (q 0) (transition q)),
      c b*(1-κ/4)*(n:ℝ)*y-B≤count s n (Iic y) ω) :
    (n:ℝ)*max (q 0) (transition q)≤5*B/(c b*κ) := by
  have hd := mode_nonneg s hn ω hx hf
  have ha0 := transition_nonneg hf.1 hs
  have hc := c_pos hb
  have hκ := κ_pos
  have hκ1 := κ_lt
  have hM : 0<c b*(1-κ/4) := mul_pos hc (by linarith)
  by_cases hse : q 2=1
  · have hzero : transition q=0 := by simp [transition,hse]
    rw [hzero,max_eq_left hd]
    by_cases hd0 : q 0=0
    · rw [hd0,mul_zero]; positivity
    have hd' : 0<q 0 := lt_of_le_of_ne hd (Ne.symm hd0)
    have hcount0 : count s n (Iic (q 0/2)) ω=0 := by
      unfold count
      apply Finset.sum_eq_zero
      intro i hi
      have hp := fit_pos s n ω hx hf i hi
      have hh := sel_pos_of_density hf.1 hp
      have hxi : q 0≤s.obs i ω := by
        by_contra! hh'
        unfold selection at hh
        rw [if_pos hse,if_neg (not_le.mpr (div_neg_of_neg_of_pos (by linarith) hf.1.1))] at hh
        exact lt_irrefl _ hh
      rw [indicator_of_notMem (show s.obs i ω∉Iic (q 0/2) by intro h; have hh : s.obs i ω≤q 0/2 := h; linarith)]
    have h := hcount (q 0/2) ⟨half_pos hd',by rw [hzero,max_eq_left hd]; linarith⟩
    rw [hcount0] at h
    apply (le_div_iff₀ (mul_pos hc hκ)).mpr
    have hmargin : c b*κ≤2*c b*(1-κ/4) := by nlinarith [mul_nonneg hc.le (sub_nonneg.mpr hκ1.le)]
    have hh := mul_le_mul_of_nonneg_right hmargin (mul_nonneg (Nat.cast_nonneg n) hd)
    nlinarith only [hh,h,hB]
  · have hs' : q 2∈Ioo (0:ℝ) 1 := ⟨hs,lt_of_le_of_ne hf.1.2.2 hse⟩
    have ha : 0<transition q := div_pos (mul_pos hf.1.1 (sub_pos.mpr hs'.2)) hs
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    have hc' : ∀ y∈Ioc (0:ℝ) (2*max (q 0) (transition q)),
        (c b*(1-κ/4)*(n:ℝ))*y-B≤HalfSelectionLayer.finiteCount x y := by
      intro y hy
      unfold HalfSelectionLayer.finiteCount
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (Iic y).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
      exact hcount y hy
    have hl := HalfSelectionLayer.mark_layer x (fun i ↦ hx i) hd ha (by positivity) hB.le hc'
    unfold x at hl
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ mark (q 0) (transition q) (s.obs i ω))] at hl
    have hg := sum_contrast s hn ω hx hf
    simp_rw [selection_transition hf.1 hs'] at hg
    have hmark := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ mark_le_loss (q 0) (transition q) (s.obs i ω))
    rw [Finset.sum_neg_distrib] at hmark
    have hgain := mul_le_mul_of_nonneg_left hcoef (mul_nonneg (Nat.cast_nonneg n) hd)
    have hgain' : (n:ℝ)*q 0*empiricalMean s id n ω/(q 1)^2≤(n:ℝ)*q 0*(c b*(1+κ/4)) := by
      convert hgain using 1 <;> ring
    change c b*(1-κ/4)*(n:ℝ)*(q 0+κ*max (q 0) (transition q))-(5/4)*B≤∑ i∈Finset.range n,mark (q 0) (transition q) (s.obs i ω) at hl
    have hsum : c b*(1-κ/4)*(n:ℝ)*(q 0+κ*max (q 0) (transition q))-(5/4)*B≤
        (n:ℝ)*q 0*(c b*(1+κ/4)) := by
      linarith only [hl,hmark,hg,hgain',show 0≤(n:ℝ)*(q 0)^2/(2*(q 1)^2) by positivity]
    have hm := mul_le_mul_of_nonneg_left (le_max_left (q 0) (transition q)) (show 0≤c b*κ*(n:ℝ) by positivity)
    have hκb : κ/4≤1/4 := by linarith
    have hh := mul_le_mul_of_nonneg_right hκb (show 0≤c b*κ*(n:ℝ)*max (q 0) (transition q) by positivity)
    apply (le_div_iff₀ (mul_pos hc hκ)).mpr
    nlinarith only [hsum,hm,hh]

theorem local_ball {b δ : ℝ} (hb : 0<b) (hδ : 0<δ) :
    ∃ r>0,∀ q : V,dist q (truth b)<r→0<q 1 ∧ 0<q 2 ∧
      2*max (q 0) (transition q)<δ ∧
      (HalfNormalProfileRate.m (sqrt 2*b)*(1+κ/8))/(q 1)^2<c b*(1+κ/4) := by
  have h (i : Fin 3) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have ht : ContinuousAt transition (truth b) := by
    unfold transition
    exact (((h 1).mul (continuous_const.sub (h 2))).continuousAt).div (h 2).continuousAt (by simp [truth])
  have h1 := (h 1).continuousAt.eventually (Ioi_mem_nhds (show 0<(truth b) 1 from hb))
  have h2 := (h 2).continuousAt.eventually (Ioi_mem_nhds (show 0<(truth b) 2 by norm_num [truth]))
  have h3 := (((h 0).continuousAt.max ht).const_mul 2).eventually
    (Iio_mem_nhds (show 2*max ((truth b) 0) (transition (truth b))<δ by simpa [truth,transition] using hδ))
  have hc : ContinuousAt (fun q : V ↦ HalfNormalProfileRate.m (sqrt 2*b)*(1+κ/8)/(q 1)^2) (truth b) :=
    continuousAt_const.div ((h 1).continuousAt.pow 2) (pow_ne_zero _ hb.ne')
  have hc0 : HalfNormalProfileRate.m (sqrt 2*b)*(1+κ/8)/((truth b) 1)^2<c b*(1+κ/4) := by
    change HalfNormalProfileRate.m (sqrt 2*b)*(1+κ/8)/b^2<c b*(1+κ/4)
    unfold c
    have hh : 0<HalfNormalProfileRate.m (sqrt 2*b)/b^2 := c_pos hb
    have hκ := κ_pos
    have hp := mul_pos hh hκ
    ring_nf at hp ⊢
    linarith only [hp]
  have h4 := hc.eventually (Iio_mem_nhds hc0)
  obtain ⟨r,hr,hB⟩ := Metric.mem_nhds_iff.mp (((h1.and h2).and h3).and h4)
  exact ⟨r,hr,fun q hq ↦ by obtain ⟨⟨⟨a,b⟩,c⟩,d⟩ := hB hq; exact ⟨a,b,c,d⟩⟩

theorem normal_edge {b : ℝ} (hb : 0<b) : Edge.EdgeLaw (Q b) (c b) 1 := by
  rw [c_eq_peak hb,← show halfDensity 2 (sqrt 2*b) 0=peak 2 (sqrt 2*b) by simp [halfDensity,Real.zero_rpow (by norm_num : (2:ℝ)≠0)]]
  exact Twopiece2PoissonWindows.half_density_edge (by unfold halfDensity; fun_prop)
    (halfDensity_nonneg (by norm_num) (by positivity)) (by
      rw [show halfDensity 2 (sqrt 2*b) 0=peak 2 (sqrt 2*b) by simp [halfDensity,Real.zero_rpow (by norm_num : (2:ℝ)≠0)]]
      exact peak_pos (by norm_num) (by positivity)) _ rfl

/-- Global n-tightness of the inward join and physical Gaussian selection
width for all-free SN, including hard-face fits, without conditional
localization. -/
theorem global_edge_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ ((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*transition (m.estimate n ω))) := by
  let _ := half_probability (v:=2) (by norm_num) (show 0<sqrt 2*b by positivity)
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (halfLaw 2 (sqrt 2*b)))
  let M := c b*(1-κ/4)
  have hκ := κ_pos
  have hκ1 := κ_lt
  have hc := c_pos hb
  have hM : 0<M := mul_pos hc (by linarith)
  have hMc : M<c b := by unfold M; nlinarith [mul_pos hc hκ]
  obtain ⟨δ,hδ,C,hC,hpeel⟩ := HalfEdgeCountLower.count_lower (normal_edge hb) hM hMc s
  obtain ⟨r,hr,hball⟩ := local_ball hb hδ
  have hloc := global_consistent hb s m hf
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | ¬dist (m.estimate n ω) (truth b)<r}
  let J (n : ℕ) := {ω | ¬empiricalMean s id n ω<HalfNormalProfileRate.m (sqrt 2*b)*(1+κ/8)}
  let F (n : ℕ) := {ω | ¬globalFit s n ω (m.estimate n ω)}
  let E := {ω | ¬∀ i,0<s.obs i ω}
  have hG : Tendsto (fun n ↦ P (G n)) atTop (𝓝 0) := by simpa [G,not_lt] using hloc r hr
  have hJ : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := HalfNormalProfileRate.mean_upper_event (show 0<sqrt 2*b by positivity) s
      (e:=HalfNormalProfileRate.m (sqrt 2*b)*κ/8) (by unfold HalfNormalProfileRate.m; positivity [κ_pos])
    have he : HalfNormalProfileRate.m (sqrt 2*b)+HalfNormalProfileRate.m (sqrt 2*b)*κ/8=
      HalfNormalProfileRate.m (sqrt 2*b)*(1+κ/8) := by ring
    rwa [he] at h
  have hE : P E=0 := ae_iff.mp (HalfStudentNormalConfine.positive_sample s)
  have hsum : Tendsto (fun n ↦ P (G n)+P (J n)+P (F n)) atTop (𝓝 0) := by simpa [F] using (hG.add hJ).add hf
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hBt⟩ : ∃ B>0,ENNReal.ofReal (C/B)<e := by
    have hh : Tendsto (fun t : ℝ ↦ ENNReal.ofReal (C/t)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp
        (tendsto_inv_atTop_zero.const_mul C)
    exact ((eventually_gt_atTop (0:ℝ)).and (hh.eventually (Iio_mem_nhds he))).exists
  refine ⟨5*B/(c b*κ),by positivity [κ_pos],?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hsum.eventually (Iio_mem_nhds he)] with n hn hsmall
  let Bad := {ω | ∃ w∈Ioo (0:ℝ) δ,count s n (Iic w) ω<M*(n:ℝ)*w-B}
  have hsub : {ω | 5*B/(c b*κ)<‖((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*transition (m.estimate n ω))‖}⊆
      (((G n∪J n)∪F n)∪E)∪Bad := by
    intro ω hω
    by_contra hbad
    simp only [mem_union,not_or,G,J,F,E,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨⟨hg,hj⟩,hf'⟩,hx⟩,hno⟩ := hbad
    let q := m.estimate n ω
    obtain ⟨hr',hs,hd,hcoef⟩ := hball q hg
    have hm := mode_nonneg s hn ω hx hf'
    have ht := transition_nonneg hf'.1 hs
    have hcoef' : empiricalMean s id n ω/(q 1)^2≤c b*(1+κ/4) :=
      (div_le_div_of_nonneg_right hj.le (sq_nonneg _)).trans hcoef.le
    have hct : ∀ y∈Ioc (0:ℝ) (2*max (q 0) (transition q)),M*(n:ℝ)*y-B≤count s n (Iic y) ω := by
      intro y hy
      by_contra! h
      exact hno ⟨y,⟨hy.1,hy.2.trans_lt hd⟩,h⟩
    have h := local_bound hb hB s hn ω hx hf' hs hcoef' hct
    change 5*B/(c b*κ)<‖((n:ℝ)*q 0,(n:ℝ)*transition q)‖ at hω
    rw [Prod.norm_def,Real.norm_of_nonneg (mul_nonneg (Nat.cast_nonneg n) hm),
      Real.norm_of_nonneg (mul_nonneg (Nat.cast_nonneg n) ht),← mul_max_of_nonneg _ _ (Nat.cast_nonneg n)] at hω
    exact not_lt_of_ge h hω
  have hBnd := (hpeel hn hB).trans_lt hBt
  have hs' : P (G n)+P (J n)+P (F n)+P E<e := by rwa [hE,add_zero]
  exact ((measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add_left ((measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)) _))).trans_lt
    ((ENNReal.add_lt_add hs' hBnd).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))

end Sample
#print axioms global_edge_rate
#print axioms local_bound
end Asymptotics.HalfNormalSelectionRate
end
