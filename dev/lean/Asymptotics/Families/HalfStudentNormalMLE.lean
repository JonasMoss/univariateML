module
public import Asymptotics.Families.HalfStudentNormalEdgeWindow
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalMLE
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison HalfStudentNormalVector HalfStudentNormalEdgeWindow
open TwoPieceStudentRegular (V)
open HalfFaceNormalProfile (root root_cube root_nonneg root_continuous)
open HalfNormalProfileLimit (K mark markLaw markLaw_probability profileMap profileMap_cont selector selector_max selector_measurable GoodRadius goodRadius goodRadius_spec criterion_unique coord coord_exact coord_measurable)
open HalfFacePathLaw (markPath)
abbrev W := (ℝ×ℝ)×(ℝ×ℝ)
noncomputable def scaleProfile (b : ℝ) := 3*root b/(2*b)
theorem scaleProfile_pos {b : ℝ} (hb : 0<b) : 0<scaleProfile b := by
  unfold scaleProfile root
  positivity

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def fitVector (b : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) : W :=
  let q := m.estimate n ω
  (((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))

theorem fitVector_measurable (b : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) :
    Measurable (fitVector b m n) := by
  unfold fitVector uCoord
  have hm := m.measurable_estimate n
  have h (i : Fin 4) : Measurable (fun ω ↦ m.estimate n ω i) :=
    (PiLp.continuous_apply 2 _ i).measurable.comp hm
  fun_prop

theorem fitVector_tight {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fitVector b m) :=
  HalfNormalMLE.tight_prod _ _ (global_edge_rate hb s m hf) (global_bulk_rate hb s m hf)

noncomputable def payload {b : ℝ} (R : ℝ) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) :=
  (markPath s (mark R) n ω,normalizedScore s (score b) n ω)

theorem score_coordinates {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) :
    (normalizedScore s (score b) n ω) 0=X s n ω ∧
    (normalizedScore s (score b) n ω) 1=Y s n ω := by
  unfold normalizedScore score X Y
  simp [PiLp.smul_apply,normalizedScore,smul_eq_mul]

theorem mark_eq {b R : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (k : K) :
    markPath s (mark R) n ω k=markSum s n ω (R*(k:ℝ)) := by
  unfold markPath markSum
  simp only [ContinuousMap.sum_apply,mark,ContinuousMap.coe_mk]
  exact Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (max (R*(k:ℝ)-(n:ℝ)*s.obs i ω) 0)^2) n

theorem profile_eq {b R : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (k : K) :
    profile s n ω (R*(k:ℝ))=
      scaleProfile b*profileMap (sqrt 2*b) R (markPath s (mark R) n ω) k := by
  have hroot : root (HalfNormalProfileRate.q (sqrt 2*b))=root b^2 := by
    have hq : HalfNormalProfileRate.q (sqrt 2*b)=b^2 := by
      unfold HalfNormalProfileRate.q
      rw [mul_pow,sq_sqrt (by norm_num)]
      ring
    rw [hq]
    unfold root
    rw [← rpow_natCast_mul hb.le,← rpow_mul_natCast hb.le]
    congr 1
    ring
  have hroot0 : 0<root b := rpow_pos_of_pos hb _
  change peakSlope b*(R*(k:ℝ))-3*root (b*markSum s n ω (R*(k:ℝ)))/(2*b)=
    scaleProfile b*(HalfNormalProfileLimit.drift (sqrt 2*b)*(R*(k:ℝ))-root (markPath s (mark R) n ω k))
  unfold scaleProfile HalfNormalProfileLimit.drift peakSlope
  rw [mark_eq, hroot,show root (b*markSum s n ω (R*(k:ℝ)))=root b*root (markSum s n ω (R*(k:ℝ))) by
    unfold root
    exact mul_rpow hb.le (mark_nonneg s n ω _)]
  have hc := root_cube hb.le
  field_simp [hb.ne',hroot0.ne']
  rw [hc,show root b^4=b*root b by rw [show (4:ℕ)=3+1 by norm_num,pow_add,hc,pow_one]]
  ring

noncomputable def modeEst (m : EstimatorSequence Ω V) : EstimatorSequence Ω ℝ :=
  ⟨fun n ω ↦ m.estimate n ω 0,fun n ↦ (PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)⟩

noncomputable def chosen {b : ℝ} (R : ℝ) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) : K :=
  selector (profileMap (sqrt 2*b) R (markPath s (mark R) n ω))

theorem chosen_nonneg {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hx : ∀ i,0<s.obs i ω) : 0≤R*(chosen R s n ω:ℝ) := by
  let d := R*(chosen R s n ω:ℝ)
  have hmax := selector_max (profileMap (sqrt 2*b) R (markPath s (mark R) n ω))
  let z : K := ⟨0,by simp⟩
  have h := mul_le_mul_of_nonneg_left (hmax (mem_univ z)) (scaleProfile_pos hb).le
  change scaleProfile b*profileMap _ _ _ z≤scaleProfile b*profileMap _ _ _ (chosen R s n ω) at h
  rw [← profile_eq hb,← profile_eq hb] at h
  change profile s n ω (R*0)≤profile s n ω d at h
  by_contra! hd
  have hm (e : ℝ) (he : e≤0) : markSum s n ω e=0 := by
    apply Finset.sum_eq_zero
    intro i hi
    rw [max_eq_right (by linarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) n) (hx i).le]),zero_pow (by norm_num)]
  have hp : 0<peakSlope b := by unfold peakSlope HalfNormalProfileRate.m; positivity
  have hd' : d<0 := hd
  simp [profile,optWidth,hm d hd'.le,hm 0 le_rfl,root] at h
  nlinarith [mul_neg_of_pos_of_neg hp hd']

theorem chosen_bound {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) :
    |R*(chosen R s n ω:ℝ)|≤R := by
  have h := (chosen R s n ω).prop
  rw [mem_closedBall,Real.dist_eq,sub_zero] at h
  rw [abs_mul,abs_of_pos hR]
  exact mul_le_of_le_one_right hR.le h

noncomputable def localGood {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) : Prop :=
  globalFit s n ω q ∧ (∀ i,0<s.obs i ω) ∧ 0<q 2 ∧ 0≤q 0 ∧
    crossSum s n ω q≤(81/100)*(n:ℝ)*q 0/b

theorem localGood_failure {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬localGood s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hball⟩ := local_ball hb (δ:=1) one_pos
  have hloc := global_consistent hb s m hf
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
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  let F := {ω | ¬globalFit s n ω (m.estimate n ω)}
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
    obtain ⟨hd,_,hineq⟩ := local_inequality hb s hn ω hx hr' hf' hT hM
    exact hω ⟨hf',hx,hr',hd,by linarith [show 0≤(99/100:ℝ)*(n:ℝ)*q 1/b by positivity [hf'.1.1]]⟩
  calc
    _ ≤ P (((F∪G n)∪J n)∪E) := measure_mono hsub
    _ ≤ P F+P (G n)+P (J n)+P E := (measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ = _ := by rw [hE,add_zero]

noncomputable def edgeBad {b : ℝ} (s : IIDSample P (Q b)) (B ε : ℝ) (n : ℕ) : Set Ω :=
  {ω | ∃ q : V, q∈D ∧ 0<q 2 ∧ 0≤q 0 ∧
      (n:ℝ)*q 0≤B ∧ (n:ℝ)*q 1≤B ∧ crossSquare s n ω q≤B ∧ crossFourth s n ω q≤B ∧
      |sqrt n*uCoord b q|≤B ∧ |sqrt n*q 3|≤B ∧
      ε < |edgeContrast s n ω q-edgeModel s n ω q|}
noncomputable def bulkBad {b : ℝ} (s : IIDSample P (Q b)) (B ε : ℝ) (n : ℕ) : Set Ω :=
  {ω | ∃ u t : ℝ,0≤t ∧ |sqrt n*u|≤B ∧ |sqrt n*t|≤B ∧
      ε < |(∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b)) -
        quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)|}

noncomputable def radius (b R B : ℝ) :=
  let C := (81/100)*B/b
  let S := 2*(1+2*(exp C-1))*C
  let A := 1+b*B
  B+R+6*B+S+2*(exp C-1)*S+A+A/b+(A/b)^2+1

theorem radius_pos {b R B : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B) : 0<radius b R B := by
  have h : 0≤exp ((81/100)*B/b)-1 := sub_nonneg.mpr (one_le_exp_iff.mpr (by positivity))
  unfold radius
  positivity

theorem radius_bounds {b R B : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B) :
    let C := (81/100)*B/b
    let S := 2*(1+2*(exp C-1))*C
    let A := 1+b*B
    B≤radius b R B ∧ R≤radius b R B ∧ 6*B≤radius b R B ∧ S≤radius b R B ∧
      2*(exp C-1)*S≤radius b R B ∧ A≤radius b R B ∧ A/b≤radius b R B ∧
      (A/b)^2≤radius b R B := by
  let C := (81/100)*B/b
  let S := 2*(1+2*(exp C-1))*C
  let A := 1+b*B
  have hc : 0≤C := by unfold C; positivity
  have he : 0≤exp C-1 := sub_nonneg.mpr (one_le_exp_iff.mpr hc)
  have hs : 0≤S := by unfold S; positivity
  have ha : 0≤A := by unfold A; positivity
  have hs' : 0≤2*(exp C-1)*S := by positivity
  have ha' : 0≤A/b := div_nonneg ha hb.le
  let L := B+R+6*B+S+2*(exp C-1)*S+A+A/b+(A/b)^2+1
  change B≤L ∧ R≤L ∧ 6*B≤L ∧ S≤L ∧ 2*(exp C-1)*S≤L ∧ A≤L ∧ A/b≤L ∧ (A/b)^2≤L
  dsimp only [L]
  repeat' apply And.intro
  all_goals linarith [sq_nonneg (A/b)]

noncomputable def regret {b : ℝ} (R : ℝ) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  (profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0))+
    ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))+
    ((sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω))^2+
      (sqrt n*q 3-tOpt (X s n ω) (Y s n ω))^2)/16

set_option maxHeartbeats 800000 in
theorem good_regret {b R B ε : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) {n : ℕ} (hn : 0<n)
    (ω : Ω) (hlocal : localGood s n ω (m.estimate n ω))
    (hfit : ‖fitVector b m n ω‖≤B) (hpay : ‖payload R s n ω‖≤B)
    (hmode : |(n:ℝ)*(m.estimate n ω) 0|≤R) (hsn : 12*B<sqrt n)
    (he : ω∉edgeBad s (radius b R B) ε n) (hbulk : ω∉bulkBad s (radius b R B) ε n) :
    regret R s n ω (m.estimate n ω)≤4*ε := by
  let q := m.estimate n ω
  let d := R*(chosen R s n ω:ℝ)
  let U := uOpt (X s n ω) (Y s n ω)
  let T := tOpt (X s n ω) (Y s n ω)
  let p := optimalTrial s n ω d
  let L := radius b R B
  obtain ⟨hfit',hx,hr,hd,hcross⟩ := hlocal
  change ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))‖≤B at hfit
  simp only [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hfit
  change ‖(markPath s (mark R) n ω,normalizedScore s (score b) n ω)‖≤B at hpay
  rw [Prod.norm_def,max_le_iff] at hpay
  obtain ⟨hL,hLR,hL6,hLS,hLF,hLA,hLC,hLC4⟩ := radius_bounds hb hR hB
  have hC : crossSum s n ω q≤(81/100)*B/b := by
    apply hcross.trans
    have hh : (n:ℝ)*q 0≤B := (le_abs_self _).trans hfit.1.1
    have h := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh (by norm_num : (0:ℝ)≤81/100)) hb.le
    convert h using 1 <;> ring
  obtain ⟨hS,hF⟩ := crossed_ratios_bounded s n ω hfit'.1 hC
  have hS' : crossSquare s n ω q≤L := hS.trans hLS
  have hF' : crossFourth s n ω q≤L := by
    apply hF.trans
    apply le_trans (mul_le_mul_of_nonneg_left hS _ ) hLF
    exact mul_nonneg (by norm_num) (sub_nonneg.mpr (one_le_exp_iff.mpr (by positivity)))
  have hD : (n:ℝ)*q 0≤L := (le_abs_self _).trans (hfit.1.1.trans hL)
  have hA : (n:ℝ)*q 1≤L := (le_abs_self _).trans (hfit.1.2.trans hL)
  have hu : |sqrt n*uCoord b q|≤L := hfit.2.1.trans hL
  have ht : |sqrt n*q 3|≤L := hfit.2.2.trans hL
  have hE : |edgeContrast s n ω q-edgeModel s n ω q|≤ε := by
    by_contra! hh
    exact he ⟨q,hfit'.1,hr,hd,hD,hA,hS',hF',hu,ht,hh⟩
  have hQ : |bulkSum s n ω q-bulkModel s n ω q|≤ε := by
    by_contra! hh
    exact hbulk ⟨uCoord b q,q 3,hfit'.1.2.2.2.1,hu,ht,hh⟩
  obtain ⟨hxscore,hyscore⟩ := score_coordinates s n ω
  have hX : |X s n ω|≤B := by
    rw [← hxscore,← Real.norm_eq_abs]
    exact (PiLp.norm_apply_le _ _).trans hpay.2
  have hY : |Y s n ω|≤B := by
    rw [← hyscore,← Real.norm_eq_abs]
    exact (PiLp.norm_apply_le _ _).trans hpay.2
  have hT0 : 0≤T := by unfold T tOpt; positivity
  have hTB : T≤2*B := by
    unfold T tOpt
    have hh : max 0 (Y s n ω+2*X s n ω)≤3*B :=
      max_le (by positivity) (by linarith [le_abs_self (X s n ω),le_abs_self (Y s n ω)])
    linarith
  have hUB : |U|≤6*B := by
    unfold U uOpt
    rw [abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2)]
    have hh := abs_add_le (X s n ω) T
    rw [abs_of_nonneg hT0] at hh
    linarith
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hU0 : 0<1+U/sqrt n := by
    have hh : -sqrt n<U := by linarith [neg_abs_le U]
    have h := (lt_div_iff₀ hs).mpr (show (-1:ℝ)*sqrt n<U by linarith)
    linarith
  have hT1 : T/sqrt n≤1/2 := (div_le_iff₀ hs).mpr (by linarith)
  have hr' : 0<p 2 := by change 0<b/sqrt (1+U/sqrt n); positivity
  have hm : p∈D := trial_mem hb s hn ω d hr' ⟨div_nonneg hT0 hs.le,hT1⟩
  have hdn : 0≤d := chosen_nonneg hb hR s n ω hx
  have hdp : 0≤p 0 := div_nonneg hdn (Nat.cast_nonneg n)
  have hn0 : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  have hD' : (n:ℝ)*p 0=d := by change (n:ℝ)*(d/(n:ℝ))=d; field_simp
  have hA' : (n:ℝ)*p 1=optWidth s n ω d := by change (n:ℝ)*(optWidth s n ω d/(n:ℝ))=_; field_simp
  have hM : markSum s n ω d≤B := by
    rw [← mark_eq s n ω (chosen R s n ω)]
    exact ((le_abs_self _).trans (by rw [← Real.norm_eq_abs]; exact ContinuousMap.norm_coe_le_norm _ _)).trans hpay.1
  have hopt := optWidth_nonneg hb s n ω d
  have hoptB : optWidth s n ω d≤1+b*B := by
    have h := optWidth_cube hb s n ω d
    by_contra! hh
    have hnon : 1≤optWidth s n ω d := by nlinarith
    have hh' : optWidth s n ω d≤optWidth s n ω d^3 := by
      have h2 : 1≤optWidth s n ω d^2 := one_le_pow₀ hnon
      calc
        optWidth s n ω d = optWidth s n ω d*1 := by ring
        _ ≤ optWidth s n ω d*optWidth s n ω d^2 := mul_le_mul_of_nonneg_left h2 hopt
        _ = _ := by ring
    linarith [mul_le_mul_of_nonneg_left hM hb.le]
  have hsq : crossSquare s n ω p≤(1+b*B)/b := by
    change crossSquare s n ω (trial s n ω d _ _)≤_
    rw [trial_cross hb s hn]
    exact div_le_div_of_nonneg_right hoptB hb.le
  have hfour : crossFourth s n ω p≤L := (fourth_le_square s n ω p).trans
    ((pow_le_pow_left₀ (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hsq 2).trans hLC4)
  have htrial := trial_bulk_realize hb s hn ω d U T hU0
  have hpU : |sqrt n*uCoord b p|≤L := by rw [show sqrt n*uCoord b p=U from htrial.1]; exact hUB.trans hL6
  have hpT : |sqrt n*p 3|≤L := by
    rw [show sqrt n*p 3=T from htrial.2,abs_of_nonneg hT0]
    exact hTB.trans ((by linarith : 2*B≤6*B).trans hL6)
  have hEp : |edgeContrast s n ω p-edgeModel s n ω p|≤ε := by
    by_contra! hh
    apply he
    exact ⟨p,hm,hr',hdp,by rw [hD']; exact ((le_abs_self _).trans (chosen_bound hR s n ω)).trans hLR,
      by rw [hA']; exact hoptB.trans hLA,hsq.trans hLC,hfour,hpU,hpT,hh⟩
  have hQp : |bulkSum s n ω p-bulkModel s n ω p|≤ε := by
    by_contra! hh
    exact hbulk ⟨uCoord b p,p 3,hm.2.2.2.1,hpU,hpT,hh⟩
  let k := coord hR s (modeEst m) n ω
  have hk : R*(k:ℝ)=(n:ℝ)*q 0 := coord_exact hR s (modeEst m) n ω hmode
  have hpmax : profile s n ω ((n:ℝ)*q 0)≤profile s n ω d := by
    rw [← hk,profile_eq hb,show d=R*(chosen R s n ω:ℝ) by rfl,profile_eq hb]
    exact mul_le_mul_of_nonneg_left (selector_max _ (mem_univ k)) (scaleProfile_pos hb).le
  exact joint_regret hb s hn ω hfit' hx hr d hpmax hU0 hT1 ε hE hQ hEp hQp

noncomputable def proxyMap (b R : ℝ) (z : K×(C(K,ℝ)×E)) : W :=
  ((R*(z.1:ℝ),root (b*z.2.1 z.1)),
    (uOpt (z.2.2 0) (z.2.2 1), tOpt (z.2.2 0) (z.2.2 1)))

theorem proxyMap_cont (b R : ℝ) : Continuous (proxyMap b R) := by
  have h (i : Fin 2) : Continuous (fun z : K×(C(K,ℝ)×E) ↦ z.2.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd.snd
  have he : Continuous (fun z : K×(C(K,ℝ)×E) ↦ z.2.1 z.1) :=
    continuous_eval.comp (continuous_snd.fst.prodMk continuous_fst)
  unfold proxyMap uOpt tOpt
  exact ((continuous_subtype_val.comp continuous_fst).const_mul R |>.prodMk
    (root_continuous.comp (he.const_mul b)) |>.prodMk (by fun_prop))

noncomputable def proxy {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  proxyMap b R (coord hR s (modeEst m) n ω,payload R s n ω)

noncomputable def windowVector {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  if |(n:ℝ)*(m.estimate n ω) 0|≤R then fitVector b m n ω else proxy hR s m n ω

theorem proxy_measurable {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V) (n : ℕ) : AEMeasurable (proxy hR s m n) P := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR
  exact (proxyMap_cont b R).measurable.comp_aemeasurable
    ((coord_measurable hR s (modeEst m) n).prodMk ((mark_vector_limit hb hR s).forall_aemeasurable n))

theorem windowVector_measurable {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V) (n : ℕ) : AEMeasurable (windowVector hR s m n) P := by
  let A := {ω | |(n:ℝ)*(m.estimate n ω) 0|≤R}
  have hm : Measurable (fun ω ↦ (n:ℝ)*(m.estimate n ω) 0) :=
    ((PiLp.continuous_apply 2 _ 0).measurable.comp (m.measurable_estimate n)).const_mul _
  have hA : NullMeasurableSet A P := nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable hm.aemeasurable) aemeasurable_const
  have h : windowVector hR s m n=A.piecewise (fitVector b m n) (proxy hR s m n) := by
    funext ω
    by_cases he : ω∈A
    · exact (if_pos he).trans (piecewise_eq_of_mem A _ _ he).symm
    · exact (if_neg he).trans (piecewise_eq_of_notMem A _ _ he).symm
  rw [h]
  exact ((fitVector_measurable b m n).aestronglyMeasurable.restrict.piecewise hA
    (proxy_measurable hb hR s m n).aestronglyMeasurable.restrict).aemeasurable

noncomputable def windowBad {b R : ℝ} (hR : 0<R) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (ε : ℝ) (n : ℕ) : Set Ω :=
  {ω | (∃ k : K,profileMap (sqrt 2*b) R (markPath s (mark R) n ω)
        (coord hR s (modeEst m) n ω)+ε<profileMap (sqrt 2*b) R (markPath s (mark R) n ω) k) ∨
      ε≤‖windowVector hR s m n ω-proxy hR s m n ω‖}

set_option maxHeartbeats 600000 in
theorem good_not_bad {b R B ε : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B) (hε : 0<ε)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) {n : ℕ} (hn : 0<n)
    (ω : Ω) (hlocal : localGood s n ω (m.estimate n ω))
    (hfit : ‖fitVector b m n ω‖≤B) (hpay : ‖payload R s n ω‖≤B)
    (hsn : 12*B<sqrt n) :
    let δ := min (scaleProfile b*ε/8) (ε^2/(128*(1+b*B)))
    ω∉edgeBad s (radius b R B) δ n →
    ω∉bulkBad s (radius b R B) δ n →
    ω∉windowBad hR s m ε n := by
  let δ := min (scaleProfile b*ε/8) (ε^2/(128*(1+b*B)))
  change ω∉edgeBad s (radius b R B) δ n→ω∉bulkBad s (radius b R B) δ n→_
  intro he hbulk
  let q := m.estimate n ω
  let a := coord hR s (modeEst m) n ω
  let g := profileMap (sqrt 2*b) R (markPath s (mark R) n ω)
  by_cases hmode : |(n:ℝ)*q 0|≤R
  · have hh := good_regret hb hR hB s m hn ω hlocal hfit hpay hmode hsn he hbulk
    have hk : R*(a:ℝ)=(n:ℝ)*q 0 := coord_exact hR s (modeEst m) n ω hmode
    have hP : profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0)=
        scaleProfile b*(g (chosen R s n ω)-g a) := by
      rw [← hk,profile_eq hb,profile_eq hb]
      change scaleProfile b*g (chosen R s n ω)-scaleProfile b*g a=_
      ring
    have hP0 : 0≤profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0) := by
      rw [hP]
      exact mul_nonneg (scaleProfile_pos hb).le (sub_nonneg.mpr (selector_max g (mem_univ a)))
    have hW0 : 0≤((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1)) :=
      div_nonneg (sq_nonneg _) (mul_nonneg hb.le (mul_nonneg (Nat.cast_nonneg n) hlocal.1.1.1))
    have hU0 : 0≤((sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω))^2+
        (sqrt n*q 3-tOpt (X s n ω) (Y s n ω))^2)/16 := by positivity
    unfold regret at hh
    have hδ : δ≤scaleProfile b*ε/8 := min_le_left _ _
    have hδ' : δ≤ε^2/(128*(1+b*B)) := min_le_right _ _
    have hδ'' : 4*δ*(1+b*B)≤ε^2/32 := by
      have h := mul_le_mul_of_nonneg_right hδ' (show 0≤1+b*B by positivity)
      have h' : ε^2/(128*(1+b*B))*(1+b*B)=ε^2/128 := by field_simp
      rw [h'] at h
      linarith
    intro hw
    rcases hw with ⟨k,hk'⟩|hw
    · have h := selector_max g (mem_univ k)
      change g k≤g (chosen R s n ω) at h
      change g a+ε<g k at hk'
      have h' := mul_lt_mul_of_pos_left (show ε<g (chosen R s n ω)-g a by linarith) (scaleProfile_pos hb)
      rw [hP] at hh
      linarith only [h',hh,hW0,hU0,hδ,show 0<scaleProfile b*ε by positivity [scaleProfile_pos hb]]
    · have hW : |(n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0)|<ε := by
        by_cases hz : q 1=0
        · rw [no_cross_of_fit_zero hb s hn ω hlocal.1 hlocal.2.1 hz,hz,mul_zero,sub_self,abs_zero]
          exact hε
        have hA : 0<(n:ℝ)*q 1 := mul_pos (Nat.cast_pos.mpr hn) (lt_of_le_of_ne hlocal.1.1.1 (Ne.symm hz))
        have hgap : ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))≤4*δ := by linarith only [hh,hP0,hU0]
        have hgap' := (div_le_iff₀ (mul_pos hb hA)).mp hgap
        have hB' : (n:ℝ)*q 1≤B := by
          change ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))‖≤B at hfit
          simp only [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hfit
          exact (le_abs_self _).trans hfit.1.2
        have hδ0 : 0≤4*δ := hW0.trans hgap
        have hbound := mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left hB' hb.le) hδ0
        have hbound' : 4*δ*(b*B)≤4*δ*(1+b*B) := mul_le_mul_of_nonneg_left (by linarith) hδ0
        by_contra! hbad
        have hs := pow_le_pow_left₀ hε.le hbad 2
        rw [sq_abs] at hs
        nlinarith only [hgap',hbound,hbound',hδ'',hs,sq_pos_of_pos hε]
      have hU : |sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω)|<ε := by
        have hc : ((sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω))^2+
            (sqrt n*q 3-tOpt (X s n ω) (Y s n ω))^2)/16≤4*δ := by linarith only [hh,hP0,hW0]
        have hδ0 : 0≤4*δ := hU0.trans hc
        have hδ3 : 4*δ≤4*δ*(1+b*B) := by nlinarith [mul_nonneg hδ0 (mul_nonneg hb.le hB.le)]
        by_contra! hd
        have hs := pow_le_pow_left₀ hε.le hd 2
        rw [sq_abs] at hs
        nlinarith only [hc,hδ3,hδ'',hs,sq_nonneg (sqrt n*q 3-tOpt (X s n ω) (Y s n ω)),sq_pos_of_pos hε]
      have hT : |sqrt n*q 3-tOpt (X s n ω) (Y s n ω)|<ε := by
        have hc : ((sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω))^2+
            (sqrt n*q 3-tOpt (X s n ω) (Y s n ω))^2)/16≤4*δ := by linarith only [hh,hP0,hW0]
        have hδ0 : 0≤4*δ := hU0.trans hc
        have hδ3 : 4*δ≤4*δ*(1+b*B) := by nlinarith [mul_nonneg hδ0 (mul_nonneg hb.le hB.le)]
        by_contra! hd
        have hs := pow_le_pow_left₀ hε.le hd 2
        rw [sq_abs] at hs
        nlinarith only [hc,hδ3,hδ'',hs,sq_nonneg (sqrt n*uCoord b q-uOpt (X s n ω) (Y s n ω)),sq_pos_of_pos hε]
      have hvec : ‖windowVector hR s m n ω-proxy hR s m n ω‖<ε := by
        rw [windowVector,if_pos hmode]
        unfold fitVector proxy proxyMap payload
        change ‖((((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))-
          ((R*(a:ℝ),root (b*markPath s (mark R) n ω a)),
            (uOpt (normalizedScore s (score b) n ω 0) (normalizedScore s (score b) n ω 1),
             tOpt (normalizedScore s (score b) n ω 0) (normalizedScore s (score b) n ω 1))))‖<ε
        rw [hk,mark_eq,hk, (score_coordinates s n ω).1,(score_coordinates s n ω).2]
        simp only [Prod.sub_def,Prod.norm_def,Real.norm_eq_abs,max_lt_iff,sub_self,abs_zero]
        exact ⟨⟨hε,hW⟩,hU,hT⟩
      exact not_lt_of_ge hw hvec
  · have ha : a=chosen R s n ω := by
      unfold a coord chosen HalfNormalProfileLimit.approxPath
      rw [dif_neg (show ¬|(n:ℝ)*(modeEst m).estimate n ω|≤R from hmode)]
      rfl
    intro hw
    rcases hw with ⟨k,hk⟩|hw
    · change g a+ε<g k at hk
      rw [ha] at hk
      have hh := selector_max g (mem_univ k)
      change g k≤g (chosen R s n ω) at hh
      linarith
    · rw [windowVector,if_neg hmode,sub_self,norm_zero] at hw
      exact (not_le_of_gt hε) hw

theorem windowBad_tendsto {b R ε : ℝ} (hb : 0<b) (hR : 0<R) (hε : 0<ε)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (windowBad hR s m ε n)) atTop (𝓝 0) := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR
  have hpay := boundedInProbability_of_limit (mark_vector_limit hb hR s)
  have hfit := fitVector_tight hb s m hf
  have ht := HalfNormalMLE.tight_prod (fitVector b m) (payload R s) hfit hpay
  apply tendsto_order.2
  refine ⟨fun y hy ↦ Eventually.of_forall fun n ↦ hy.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B₀,hB₀,hBtail⟩ := ht e he
  let B := B₀+1
  have hB : 0<B := by dsimp [B]; linarith
  let δ := min (scaleProfile b*ε/8) (ε^2/(128*(1+b*B)))
  have hδ : 0<δ := by unfold δ; positivity [scaleProfile_pos hb]
  let L := radius b R B
  have hL : 0<L := radius_pos hb hR hB
  have hE : Tendsto (fun n ↦ P (edgeBad s L δ n)) atTop (𝓝 0) := edge_window hb hL hδ s
  have hQ : Tendsto (fun n ↦ P (bulkBad s L δ n)) atTop (𝓝 0) := bulk_window hb s hL hδ
  have hloc := localGood_failure hb s m hf
  have hsum : Tendsto (fun n ↦ P {ω | ¬localGood s n ω (m.estimate n ω)}+
      P (edgeBad s L δ n)+P (bulkBad s L δ n)) atTop (𝓝 0) := by
    simpa only [add_zero] using (hloc.add hE).add hQ
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hs.eventually (eventually_gt_atTop (12*B)),
    hBtail,hsum.eventually (Iio_mem_nhds he)] with n hn hsn htail hsmall
  let F := {ω | ¬localGood s n ω (m.estimate n ω)}
  let T := {ω | B₀<‖(fitVector b m n ω,payload R s n ω)‖}
  have hsub : windowBad hR s m ε n⊆((F∪edgeBad s L δ n)∪bulkBad s L δ n)∪T := by
    intro ω hw
    by_contra! hbad
    simp only [mem_union,not_or,F,T,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨hf',he'⟩,hq'⟩,ht'⟩ := hbad
    have hh := not_lt.mp ht'
    rw [Prod.norm_def,max_le_iff] at hh
    have hB' : B₀≤B := by dsimp [B]; linarith
    exact (good_not_bad hb hR hB hε s m hn ω hf' (hh.1.trans hB') (hh.2.trans hB') hsn he' hq') hw
  have hu : P (windowBad hR s m ε n)≤P F+P (edgeBad s L δ n)+P (bulkBad s L δ n)+P T := by
    exact (measure_mono hsub).trans ((measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
  exact hu.trans_lt ((ENNReal.add_lt_add hsmall htail).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))

noncomputable def limitMap (b R : ℝ) (z : C(K,ℝ)×E) : W :=
  proxyMap b R (selector (profileMap (sqrt 2*b) R z.1),z)
theorem limitMap_measurable (b R : ℝ) : Measurable (limitMap b R) :=
  (proxyMap_cont b R).measurable.comp
    ((selector_measurable.comp ((profileMap_cont (sqrt 2*b) R).measurable.comp measurable_fst)).prodMk measurable_id)

theorem window_limit {b R : ℝ} (hb : 0<b) (hR : GoodRadius (sqrt 2*b) R)
    (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := markLaw_probability (b:=sqrt 2*b) hR.1
    TendstoInDistribution (windowVector hR.1 s m) atTop (limitMap b R) (fun _ ↦ P)
      ((markLaw (sqrt 2*b) R).prod normal) := by
  let _ := markLaw_probability (b:=sqrt 2*b) hR.1
  let N := (markLaw (sqrt 2*b) R).prod normal
  let G (z : C(K,ℝ)×E) := profileMap (sqrt 2*b) R z.1
  have hG : Continuous G := (profileMap_cont _ _).comp continuous_fst
  have hz : TendstoInDistribution (payload R s) atTop id (fun _ ↦ P) N := mark_vector_limit hb hR.1 s
  have huniq : ∀ᵐ z ∂N,∀ k : K,IsMaxOn (G z) univ k→k=selector (G z) := by
    let pred (p : C(K,ℝ)) : Prop := ∀ k l : K,IsMaxOn (profileMap (sqrt 2*b) R p) univ k →
      IsMaxOn (profileMap (sqrt 2*b) R p) univ l → k=l
    have hp : ∀ᵐ p ∂markLaw (sqrt 2*b) R,pred p := criterion_unique hR
    have hm : Measure.map Prod.fst N=markLaw (sqrt 2*b) R := by simp [N,Measure.map_fst_prod]
    have hp' : ∀ᵐ p ∂Measure.map Prod.fst N,pred p := hm.symm ▸ hp
    have H := ae_of_ae_map (μ:=N) (f:=Prod.fst) measurable_fst.aemeasurable (p:=pred) hp'
    filter_upwards [H] with z hz k hk
    exact hz k _ hk (selector_max _)
  have ha : ∀ ε>0,Tendsto (fun n ↦ P {ω | ∃ k : K,
      G (payload R s n ω) (coord hR.1 s (modeEst m) n ω)+ε<G (payload R s n ω) k}) atTop (𝓝 0) := by
    intro ε he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (windowBad_tendsto hb hR.1 he s m hf)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun ω h ↦ Or.inl h)
  have H := HalfWindowPayload.approx_payload_limit (payload R s) G hG hz (coord hR.1 s (modeEst m))
    (fun z ↦ selector (G z)) (coord_measurable hR.1 s (modeEst m)) (selector_measurable.comp hG.measurable) ha huniq
  have hproxy : TendstoInDistribution (proxy hR.1 s m) atTop (limitMap b R) (fun _ ↦ P) N :=
    H.continuous_comp (proxyMap_cont b R)
  have herr : TendstoInMeasure P (fun n ω ↦ windowVector hR.1 s m n ω-proxy hR.1 s m n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (windowBad_tendsto hb hR.1 he s m hf)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω h
    apply Or.inr
    change ε≤‖(windowVector hR.1 s m n ω-proxy hR.1 s m n ω)-0‖ at h
    simpa only [sub_zero] using h
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hproxy herr (windowVector_measurable hb hR.1 s m)

noncomputable def windowLaw (b R : ℝ) (hR : GoodRadius (sqrt 2*b) R) : ProbabilityMeasure W :=
  let _ := markLaw_probability (b:=sqrt 2*b) hR.1
  ⟨((markLaw (sqrt 2*b) R).prod normal).map (limitMap b R),
    (Measure.isProbabilityMeasure_map_iff (limitMap_measurable b R).aemeasurable).mpr inferInstance⟩

/-- Joint all-free estimator limit at the normal SSTD corner.
The limit is the cofinal-window law of the independent Poisson
profile and the constrained bivariate Gaussian bulk optimizer.
No local asymptotic maximization or consistency hypothesis is used. -/
theorem global_physical_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure W,
      TendstoInDistribution (fitVector b m) atTop id (fun _ ↦ P) (L : Measure W) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L) := by
  let hB : 0<sqrt 2*b := by positivity
  let Z (A : ℝ) := windowVector (goodRadius_spec hB A).2.1 s m
  let N (A : ℝ) := windowLaw b (goodRadius (sqrt 2*b) hB A) (goodRadius_spec hB A).2
  have hZ (A : ℝ) (_ : 0<A) : TendstoInDistribution (Z A) atTop id (fun _ ↦ P) (N A : Measure W) := by
    let _ := markLaw_probability (b:=sqrt 2*b) (goodRadius_spec hB A).2.1
    have h := window_limit hb (goodRadius_spec hB A).2 s m hf
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(N A : Measure W).map id,inferInstance⟩ : ProbabilityMeasure W)=N A := Subtype.ext Measure.map_id
    rw [he]
    exact h.tendsto
  apply HalfWindowPayload.vector_limit_of_windows (fitVector b m) (fun n ↦ (fitVector_measurable b m n).aemeasurable)
    (fitVector_tight hb s m hf) Z N hZ
  intro ε he
  have ht := global_edge_rate hb s m hf
  obtain ⟨B,hB',hBt⟩ := ht (ENNReal.ofReal ε) (ENNReal.ofReal_pos.mpr he)
  filter_upwards [eventually_ge_atTop B] with A hA
  filter_upwards [hBt] with n hn
  apply (measure_mono (t:={ω | B<‖((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*(m.estimate n ω) 1)‖}) ?_).trans hn.le
  intro ω hω
  by_contra! hbad
  change ¬B<‖((n:ℝ)*(m.estimate n ω) 0,(n:ℝ)*(m.estimate n ω) 1)‖ at hbad
  have hbad' := not_lt.mp hbad
  rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hbad'
  have hmode : |(n:ℝ)*(m.estimate n ω) 0|≤goodRadius (sqrt 2*b) hB A :=
    hbad'.1.trans (hA.trans (goodRadius_spec hB A).1.le)
  apply hω
  change fitVector b m n ω = windowVector (goodRadius_spec hB A).2.1 s m n ω
  rw [windowVector,if_pos hmode]

/-- Original translated/reflected half-normal SSTD truths. The widths
are swapped under reflection and the mode points into the support. -/
theorem translated_global_physical_limit (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (HalfHeldCrossingRate.translatedLaw right e 2 (sqrt 2*b)))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬HalfStudentNormalReported.translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let hB : 0<sqrt 2*b := by positivity
    ∃ L : ProbabilityMeasure W,
      TendstoInDistribution (fitVector b (HalfStudentNormalReported.inwardEstimator right e m))
        atTop id (fun _ ↦ P) (L : Measure W) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius (sqrt 2*b) hB A)
        (goodRadius_spec hB A).2) atTop (𝓝 L) := by
  apply global_physical_limit hb (HalfNormalMLE.inwardSample right e (sqrt 2*b) s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω hbad hgood ↦ hbad (HalfStudentNormalReported.global_fit_inward right e s n ω hgood))

end Sample
#print axioms translated_global_physical_limit
#print axioms global_physical_limit
#print axioms window_limit
#print axioms windowBad_tendsto
#print axioms good_not_bad
#print axioms good_regret
#print axioms localGood_failure
#print axioms profile_eq
#print axioms chosen_nonneg
end Asymptotics.HalfStudentNormalMLE
end
