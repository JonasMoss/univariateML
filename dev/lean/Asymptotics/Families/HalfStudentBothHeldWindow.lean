module
public import Asymptotics.Families.HalfStudentHeldBulkSmall
public import Asymptotics.Families.HalfStudentSignedWindow

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentBothHeldWindow
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate
open HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison
open HalfStudentBothHeldRegret HalfStudentHeldBulkSmall
open HalfStudentNormalHeldGeometry (H₀ mean bothHeldFit bothHeld_shape_rate H₀_pos)
open HalfStudentNormalMLE (chosen chosen_bound chosen_nonneg profile_eq scaleProfile scaleProfile_pos modeEst)
open HalfNormalProfileLimit (K mark markLaw markLaw_probability profileMap profileMap_cont selector selector_max selector_measurable
  GoodRadius goodRadius goodRadius_spec criterion_unique coord coord_exact coord_measurable)
open HalfFacePathLaw (markPath)
open TwoPieceStudentRegular (V)

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem chosen_profile_positive {b R : ℝ} (hb : 0<b) (hR : 0<R)
    (s : IIDSample P (Q b)) {n : ℕ} (hn : 0<n) (ω : Ω) (hx : ∀ i,0<s.obs i ω) :
    0<profile s n ω (R*(chosen R s n ω:ℝ)) := by
  classical
  let f (i : ℕ) := (n:ℝ)*s.obs i ω
  let d := min R ((Finset.range n).inf' (Finset.nonempty_range_iff.mpr hn.ne') f)
  have hd : 0<d := lt_min hR ((Finset.lt_inf'_iff _).mpr
    (fun i hi ↦ mul_pos (Nat.cast_pos.mpr hn) (hx i)))
  have hD : d≤R := min_le_left _ _
  have hcross : markSum s n ω d=0 := by
    apply Finset.sum_eq_zero
    intro i hi
    have h := (min_le_right R _).trans (Finset.inf'_le f hi)
    change d≤(n:ℝ)*s.obs i ω at h
    rw [max_eq_right (sub_nonpos.mpr h),zero_pow (by norm_num)]
  have hp : 0<profile s n ω d := by
    unfold profile optWidth
    rw [hcross,mul_zero]
    simp [HalfFaceNormalProfile.root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)]
    have h := HalfStudentHeldTrials.peak_slope_eq hb
    rw [h]
    positivity [H₀_pos]
  let k : K := ⟨d/R,by
    rw [mem_closedBall,Real.dist_eq,sub_zero,abs_of_nonneg (div_nonneg hd.le hR.le)]
    exact (div_le_one hR).mpr hD⟩
  have hk : R*(k:ℝ)=d := by change R*(d/R)=d; field_simp [hR.ne']
  have hh := mul_le_mul_of_nonneg_left (selector_max (profileMap (sqrt 2*b) R (markPath s (mark R) n ω)) (mem_univ k))
    (scaleProfile_pos hb).le
  change scaleProfile b*profileMap _ _ _ k≤scaleProfile b*profileMap _ _ _ (chosen R s n ω) at hh
  rw [← profile_eq hb,← profile_eq hb,hk] at hh
  exact hp.trans_le hh

noncomputable def nRate (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) : (ℝ×ℝ)×ℝ :=
  (((n:ℝ)*m.estimate n ω 0,(n:ℝ)*m.estimate n ω 1),(n:ℝ)*m.estimate n ω 3)

theorem competitive_failure {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬bothHeldFit s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  have hE : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (positive_sample s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have hsub : {ω | ¬bothHeldFit s n ω (m.estimate n ω)}⊆
      {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}∪{ω | ¬∀ i,0<s.obs i ω} := by
    intro ω hω
    by_contra h
    simp only [mem_union,mem_setOf_eq,not_or,not_not] at h
    exact hω (competitive hb s n ω h.2 h.1)
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans_eq (by rw [hE,add_zero]))

theorem fit_failure {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (competitive_failure hb s m hf)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono (fun ω h hg ↦ h hg.1))

theorem nRate_tight {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (nRate m) := by
  have ht := competitive_joint_rate hb s m (fit_failure hb s m hf)
  have hshape := bothHeld_shape_rate hb s m (competitive_failure hb s m hf)
  have he : BoundedInProbability P (fun (n:ℕ) ω ↦ ((n:ℝ)*m.estimate n ω 0,(n:ℝ)*m.estimate n ω 1)) := by
    intro η hη
    obtain ⟨B,hB,hBt⟩ := ht η hη
    refine ⟨B,hB,?_⟩
    filter_upwards [hBt] with n hn
    apply (measure_mono ?_).trans_lt hn
    intro ω hω
    change B<‖((n:ℝ)*m.estimate n ω 0,(n:ℝ)*m.estimate n ω 1)‖ at hω
    change B<‖(((n:ℝ)*m.estimate n ω 0,(n:ℝ)*m.estimate n ω 1),(sqrt n*uCoord b (m.estimate n ω),sqrt n*m.estimate n ω 3))‖
    rw [Prod.norm_def]
    exact hω.trans_le (le_max_left _ _)
  exact HalfNormalMLE.tight_prod _ _ he hshape

noncomputable def localGood {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  heldGlobalFit s n ω q ∧ (∀ i,0<s.obs i ω) ∧ 0<q 2 ∧ q 1+q 2≤100/99*b ∧
    (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b

theorem localGood_failure {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬localGood s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hball⟩ := HalfStudentNormalRate.local_ball hb (δ:=1) one_pos
  have hloc := likelihood_consistent hb s m (fit_failure hb s m hf)
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | ¬dist (m.estimate n ω) (truth b)<r}
  let J (n : ℕ) := {ω | ¬empiricalMean s id n ω<4/5*b}
  let E := {ω | ¬∀ i,0<s.obs i ω}
  have hG : Tendsto (fun n ↦ P (G n)) atTop (𝓝 0) := by simpa [G,not_lt] using hloc r hr
  have hJ : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := HalfNormalProfileRate.mean_upper_event (show 0<sqrt 2*b by positivity) s
      (e:=4/5*b-HalfNormalProfileRate.m (sqrt 2*b)) (sub_pos.mpr (mean_bounds hb))
    have he : HalfNormalProfileRate.m (sqrt 2*b)+(4/5*b-HalfNormalProfileRate.m (sqrt 2*b))=4/5*b := by ring
    rwa [he] at h
  have hE : P E=0 := ae_iff.mp (positive_sample s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using (hf.add hG).add hJ) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  let F := {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}
  have hsub : {ω | ¬localGood s n ω (m.estimate n ω)}⊆((F∪G n)∪J n)∪E := by
    intro ω hω
    by_contra! hbad
    simp only [mem_union,not_or,F,G,J,E,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨hf',hg⟩,hj⟩,hx⟩ := hbad
    let q := m.estimate n ω
    obtain ⟨hr',hT,ht,hcoef,_⟩ := hball q hg
    have hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b := by
      apply le_trans _ hcoef
      gcongr
      linarith [hf'.1.2.2.2.1]
    exact hω ⟨hf',hx,hr',hT,hM⟩
  calc
    _ ≤ P (((F∪G n)∪J n)∪E) := measure_mono hsub
    _ ≤ P F+P (G n)+P (J n)+P E := (measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ = _ := by rw [hE,add_zero]

noncomputable def edgeBad {b : ℝ} (s : IIDSample P (Q b)) (L ε : ℝ) (n : ℕ) : Set Ω :=
  {ω | ∃ q : V,q∈D ∧ 0<q 2 ∧ |(n:ℝ)*q 0|≤L ∧ (n:ℝ)*q 1≤L ∧
    crossSquare s n ω q≤L ∧ crossFourth s n ω q≤L ∧ |sqrt n*uCoord b q|≤L ∧
    |sqrt n*q 3|≤L ∧ ε < |edgeContrast s n ω q-edgeModel s n ω q|}

noncomputable def bulkBad {b : ℝ} (s : IIDSample P (Q b)) (L ε : ℝ) (n : ℕ) : Set Ω :=
  {ω | ∃ q : V,0≤q 3 ∧ |(n:ℝ)*uCoord b q|≤L ∧ |(n:ℝ)*q 3|≤L ∧ ε < |bulkSum s n ω q|}

noncomputable def regret {b : ℝ} (s : IIDSample P (Q b)) (R : ℝ) (n : ℕ) (ω : Ω) (q : V) :=
  profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0)+
    ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))

set_option maxHeartbeats 1000000 in
/-- Deterministic good-window comparison, with an actual feasible
profile trial at the random finite-window optimizer. -/
theorem good_regret {b R B ε : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B)
    (hε : 0<ε) (he1 : ε≤1) (s : IIDSample P (Q b)) :
    ∃ L>0,∀ᶠ n : ℕ in atTop,∀ ω q,
      localGood s n ω q→‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(n:ℝ)*q 3)‖≤B→
      ω∉edgeBad s L ε n→ω∉bulkBad s L ε n→ regret s R n ω q≤4*ε := by
  obtain ⟨δ,hδ,K,hK,htrial⟩ := held_profile_trial hb s
  obtain ⟨δ',hδ',C,hC,hchart⟩ := uChart_local_bound hb
  let M := 1+B+R+H₀*R+K*R
  have hM : 0<M := by unfold M; positivity [H₀_pos]
  have hMB : B≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le,mul_nonneg hK.le hR.le]
  have hMR : R≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le,mul_nonneg hK.le hR.le]
  have hMA : H₀*R≤M := by unfold M; linarith [mul_nonneg hK.le hR.le]
  have hMT : K*R≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le]
  let C₀ := 1+(81/100)*B/b
  have hC₀ : 0<C₀ := by unfold C₀; positivity
  let S := 2*(1+2*(exp C₀-1))*C₀
  have hExp : 0≤exp C₀-1 := sub_nonneg.mpr (one_le_exp_iff.mpr hC₀.le)
  have hS : 0≤S := by unfold S; positivity
  let L := 1+M+C*M+S+2*(exp C₀-1)*S+M/b+(M/b)^2
  have hL : 0<L := by unfold L; positivity
  have hLM : M≤L := by unfold L; linarith [mul_nonneg hC.le hM.le,mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLC : C*M≤L := by unfold L; linarith [mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLS : S≤L := by unfold L; linarith [mul_nonneg hC.le hM.le,mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLF : 2*(exp C₀-1)*S≤L := by unfold L; linarith [mul_nonneg hC.le hM.le,div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLA : M/b≤L := by unfold L; linarith [mul_nonneg hC.le hM.le,mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,sq_nonneg (M/b)]
  have hLA2 : (M/b)^2≤L := by unfold L; linarith [mul_nonneg hC.le hM.le,mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le]
  refine ⟨L,hL,?_⟩
  have hnR : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hnR.eventually (eventually_gt_atTop (M/min δ δ')),
    hnR.eventually (eventually_gt_atTop (1:ℝ))] with n hn hlarge hng
  intro ω q hloc hrate hedge hbulk
  obtain ⟨hf,hx,hr,hT,hmean⟩ := hloc
  simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff] at hrate
  let d := R*(chosen R s n ω:ℝ)
  have hdpos : 0<profile s n ω d := chosen_profile_positive hb hR s hn ω hx
  have hdn : 0≤d := chosen_nonneg hb hR s n ω hx
  have hdR : d≤R := (le_abs_self _).trans (chosen_bound hR s n ω)
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hsmall : M/(n:ℝ)<min δ δ' := by
    apply (div_lt_iff₀ hn0).mpr
    have hh := (div_lt_iff₀ (lt_min hδ hδ')).mp hlarge
    linarith
  obtain ⟨t,ht,r,hr',hp,hh,hpedge,hppos⟩ := htrial hn ω d hdpos
    ((div_le_div_of_nonneg_right (hdR.trans hMR) hn0.le).trans_lt (hsmall.trans_le (min_le_left _ _)))
  let p := trial s n ω d r t
  have hdp : (n:ℝ)*p 0=d := by change (n:ℝ)*(d/n)=d; field_simp [hn0.ne']
  have hap : (n:ℝ)*p 1=optWidth s n ω d := by change (n:ℝ)*(optWidth s n ω d/n)=_; field_simp [hn0.ne']
  have hcap : optWidth s n ω d≤H₀*d := by
    unfold profile at hdpos
    rw [HalfStudentHeldTrials.peak_slope_eq hb] at hdpos
    have h := mul_pos hb hdpos
    field_simp [hb.ne'] at h
    linarith [optWidth_nonneg hb s n ω d]
  have hprate : ‖(((n:ℝ)*p 0,(n:ℝ)*p 1),(n:ℝ)*p 3)‖≤M := by
    simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff,hdp,hap,abs_of_nonneg hdn,abs_of_nonneg (optWidth_nonneg hb s n ω d)]
    refine ⟨⟨hdR.trans hMR,hcap.trans ((mul_le_mul_of_nonneg_left hdR H₀_pos.le).trans hMA)⟩,?_⟩
    change |(n:ℝ)*t|≤M
    rw [abs_of_nonneg (mul_nonneg hn0.le ht.1)]
    have he := (le_div_iff₀ hn0).mp ht.2
    exact (by linarith only [he] : (n:ℝ)*t≤K*d).trans ((mul_le_mul_of_nonneg_left hdR hK.le).trans hMT)
  have hcoord (v : V) (hm : mean v=b*H₀) (hv : ‖(((n:ℝ)*v 0,(n:ℝ)*v 1),(n:ℝ)*v 3)‖≤M) :
      |(n:ℝ)*uCoord b v|≤L ∧ |(n:ℝ)*v 3|≤L := by
    simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff,abs_mul,abs_of_nonneg hn0.le] at hv
    have h0 : |v 0|≤M/n := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hv.1.1)
    have h1 : |v 1|≤M/n := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hv.1.2)
    have h3 : |v 3|≤M/n := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hv.2)
    have hbound := hchart v hm (h0.trans_lt (hsmall.trans_le (min_le_right _ _)))
      (h1.trans_lt (hsmall.trans_le (min_le_right _ _))) (h3.trans_lt (hsmall.trans_le (min_le_right _ _)))
    have hh := mul_le_mul_of_nonneg_left (hbound.trans (mul_le_mul_of_nonneg_left
      (max_le h0 (max_le h1 h3)) hC.le)) hn0.le
    rw [abs_mul,abs_of_nonneg hn0.le]
    have he : (n:ℝ)*(C*(M/n))=C*M := by field_simp [hn0.ne']
    rw [he] at hh
    refine ⟨hh.trans hLC,?_⟩
    rw [abs_mul,abs_of_nonneg hn0.le]
    exact hv.2.trans hLM
  have hqr : ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(n:ℝ)*q 3)‖≤M := by
    simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff]
    exact ⟨⟨hrate.1.1.trans hMB,hrate.1.2.trans hMB⟩,hrate.2.trans hMB⟩
  have hcq := hcoord q hf.2.1.1 hqr
  have hcp := hcoord p hh.1 hprate
  have hbq : |bulkSum s n ω q|≤ε := by by_contra! h; exact hbulk ⟨q,hf.1.2.2.2.1,hcq.1,hcq.2,h⟩
  have hbp : |bulkSum s n ω p|≤ε := by by_contra! h; exact hbulk ⟨p,hp.2.2.2.1,hcp.1,hcp.2,h⟩
  have hcross : crossSum s n ω q≤C₀ := by
    by_cases hd : 0≤q 0
    · have h := edge_upper_inward hb s hn ω hx hf.1 hr hd hT hmean
      have hfit := fit_contrast hb s hn ω hx (competitive hb s n ω hx hf).1 hr
      change 0≤edgeContrast s n ω q+bulkSum s n ω q at hfit
      have hh := mul_le_mul_of_nonneg_left ((le_abs_self _).trans hrate.1.1) (show 0≤(81/100:ℝ)/b by positivity)
      have ha : 0≤(99/100)*(n:ℝ)*q 1/b := by positivity [hf.1.1]
      unfold C₀
      ring_nf at h hh ha ⊢
      linarith [abs_le.mp hbq]
    · have hz : crossSum s n ω q=0 := by
        unfold crossSum
        apply Finset.sum_eq_zero
        intro i hi
        rw [max_eq_right (by linarith [le_of_not_ge hd,hx i] : q 0-s.obs i ω≤0),zero_div,Twopiece2HalfJoint.studentLoss_zero]
      rw [hz]
      exact hC₀.le
  obtain ⟨hSq,hFq⟩ := crossed_ratios_bounded s n ω hf.1 hcross
  have hSq' : crossSquare s n ω q≤S := hSq
  have hFq' : crossFourth s n ω q≤L :=
    (hFq.trans (mul_le_mul_of_nonneg_left hSq' (mul_nonneg (by norm_num) hExp))).trans hLF
  have hSp : crossSquare s n ω p≤M/b := by
    change crossSquare s n ω (trial s n ω d r t)≤_
    rw [trial_cross hb s hn]
    exact div_le_div_of_nonneg_right (hcap.trans ((mul_le_mul_of_nonneg_left hdR H₀_pos.le).trans hMA)) hb.le
  have hFp : crossFourth s n ω p≤L := (fourth_le_square s n ω p).trans
    ((pow_le_pow_left₀ (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hSp 2).trans hLA2)
  have hscale (z : ℝ) (hz : |(n:ℝ)*z|≤L) : |sqrt n*z|≤L := by
    have hh : (n:ℝ)=sqrt n*sqrt n := by rw [← pow_two,sq_sqrt hn0.le]
    have hs : 1≤sqrt (n:ℝ) := by rw [le_sqrt (by norm_num) hn0.le]; nlinarith
    rw [hh,mul_assoc,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at hz
    exact (by linarith [mul_nonneg (sub_nonneg.mpr hs) (abs_nonneg (sqrt n*z))] : |sqrt n*z|≤L)
  have hE (v : V) (hv : v∈D) (hrv : 0<v 2) (hvr : ‖(((n:ℝ)*v 0,(n:ℝ)*v 1),(n:ℝ)*v 3)‖≤M)
      (hBv : |(n:ℝ)*uCoord b v|≤L ∧ |(n:ℝ)*v 3|≤L)
      (hSv : crossSquare s n ω v≤L) (hFv : crossFourth s n ω v≤L) :
      |edgeContrast s n ω v-edgeModel s n ω v|≤ε := by
    simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff] at hvr
    by_contra! h
    exact hedge ⟨v,hv,hrv,hvr.1.1.trans hLM,(le_abs_self _).trans (hvr.1.2.trans hLM),hSv,hFv,
      hscale _ hBv.1,hscale _ hBv.2,h⟩
  exact held_regret hb s hn ω hf hx hr d r t hr' hp hh ε
    (hE q hf.1 hr hqr hcq (hSq'.trans hLS) hFq') hbq
    (hE p hp hr' hprate hcp (hSp.trans hLA) hFp) hbp

end Sample
#print axioms good_regret
#print axioms nRate_tight
end Asymptotics.HalfStudentBothHeldWindow
end
