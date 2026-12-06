module
public import Asymptotics.Families.HalfStudentOneHeldRegret

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentOneHeldWindow
open HalfStudentNormalConfine HalfStudentNormalRate HalfStudentNormalBulk HalfStudentNormalHeldRate
open HalfStudentNormalEdgeExpansion HalfStudentNormalApprox HalfStudentNormalComparison
open HalfStudentOneHeldChart HalfStudentOneHeldRegret
open HalfStudentNormalHeldGeometry (H₀ H₀_pos)
open HalfStudentNormalMLE (fitVector payload chosen chosen_bound chosen_nonneg profile_eq scaleProfile scaleProfile_pos modeEst score_coordinates)
open HalfNormalProfileLimit (K mark markLaw markLaw_probability profileMap profileMap_cont selector selector_max selector_measurable GoodRadius goodRadius goodRadius_spec criterion_unique coord coord_exact coord_measurable)
open HalfFacePathLaw (markPath)
open TwoPieceStudentRegular (V)

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem fit_failure (h : Bool) {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit h s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  have hE : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (positive_sample s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have hsub : {ω | ¬fit s n ω (m.estimate n ω)}⊆
      {ω | ¬globalFit h s n ω (m.estimate n ω)}∪{ω | ¬∀ i,0<s.obs i ω} := by
    intro ω hω
    by_contra h'
    simp only [mem_union,mem_setOf_eq,not_or,not_not] at h'
    exact hω (competitive hb s n ω h'.2 h'.1)
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans_eq (by rw [hE,add_zero]))

noncomputable def localGood (h : Bool) {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  globalFit h s n ω q ∧ (∀ i,0<s.obs i ω) ∧ 0<q 2 ∧ q 1+q 2≤100/99*b ∧
    (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b ∧
    q 2=chartWidth h b (q 0) (q 1) (q 3)

theorem localGood_failure (h : Bool) {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬globalFit h s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬localGood h s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
  obtain ⟨r,hr,hball⟩ := HalfStudentNormalRate.local_ball hb (δ:=1) one_pos
  obtain ⟨r',hr',hroot⟩ := root_branch_local hb h
  have hloc := likelihood_consistent hb s m (fit_failure h hb s m hf)
  rw [Consistent,tendstoInMeasure_iff_dist] at hloc
  let G (n : ℕ) := {ω | ¬dist (m.estimate n ω) (truth b)<min r r'}
  let J (n : ℕ) := {ω | ¬empiricalMean s id n ω<4/5*b}
  let E := {ω | ¬∀ i,0<s.obs i ω}
  have hG : Tendsto (fun n ↦ P (G n)) atTop (𝓝 0) := by
    simpa only [G,not_lt] using hloc (min r r') (lt_min hr hr')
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
  let F := {ω | ¬globalFit h s n ω (m.estimate n ω)}
  have hsub : {ω | ¬localGood h s n ω (m.estimate n ω)}⊆((F∪G n)∪J n)∪E := by
    intro ω hω
    by_contra! hbad
    simp only [mem_union,not_or,F,G,J,E,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨⟨hf',hg⟩,hj⟩,hx⟩ := hbad
    let q := m.estimate n ω
    obtain ⟨hr',hT,ht,hcoef,_⟩ := hball q (hg.trans_le (min_le_left _ _))
    have hM : (1+q 3)*empiricalMean s id n ω/(q 2)^2≤(81/100)/b := by
      apply le_trans _ hcoef
      gcongr
      linarith [hf'.1.2.2.2.1]
    exact hω ⟨hf',hx,hr',hT,hM,hroot q (hg.trans_le (min_le_right _ _)) hf'.2.1⟩
  calc
    _ ≤ P (((F∪G n)∪J n)∪E) := measure_mono hsub
    _ ≤ P F+P (G n)+P (J n)+P E := (measure_union_le _ _).trans
      (add_le_add_left ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ = _ := by rw [hE,add_zero]

noncomputable def regret (h : Bool) {b : ℝ} (s : IIDSample P (Q b)) (R : ℝ) (n : ℕ) (ω : Ω) (q : V) :=
  profile s n ω (R*(chosen R s n ω:ℝ))-profile s n ω ((n:ℝ)*q 0)+
    ((n:ℝ)*q 1-optWidth s n ω ((n:ℝ)*q 0))^2/(b*((n:ℝ)*q 1))+
    (3/4)*(sqrt n*q 3-lineOpt (slope h) (X s n ω) (Y s n ω))^2

set_option maxHeartbeats 1000000 in
theorem good_regret (h : Bool) {b R B ε : ℝ} (hb : 0<b) (hR : 0<R) (hB : 0<B)
    (hε : 0<ε) (he1 : ε≤1) (s : IIDSample P (Q b)) :
    ∃ L>0,∀ᶠ n : ℕ in atTop,∀ ω q,
      localGood h s n ω q→‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))‖≤B→
      |X s n ω|≤B→|Y s n ω|≤B→
      ω∉HalfStudentBothHeldWindow.edgeBad s L ε n→ω∉HalfStudentNormalMLE.bulkBad s L (ε/2) n→
      regret h s R n ω q≤4*ε ∧ |sqrt n*uCoord b q-slope h*(sqrt n*q 3)|≤ε := by
  let κ := slope h
  obtain ⟨δ,hδ,htrial⟩ := trial_feasible hb h
  let T₀ := (|κ|+1)*B
  let M := 1+B+R+H₀*R+T₀+|κ| *T₀
  have hT₀ : 0<T₀ := by unfold T₀; positivity
  have hM : 0<M := by unfold M; positivity [H₀_pos]
  have hMB : B≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le,mul_nonneg (abs_nonneg κ) hT₀.le]
  have hMR : R≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le,mul_nonneg (abs_nonneg κ) hT₀.le]
  have hMA : H₀*R≤M := by unfold M; linarith [mul_nonneg (abs_nonneg κ) hT₀.le]
  have hMT : T₀≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le,mul_nonneg (abs_nonneg κ) hT₀.le]
  have hMU : |κ| *T₀+1≤M := by unfold M; linarith [mul_nonneg H₀_pos.le hR.le]
  let C₀ := 1+3*B^2+(81/100)*B/b
  have hC₀ : 0<C₀ := by unfold C₀; positivity
  let S := 2*(1+2*(exp C₀-1))*C₀
  have hExp : 0≤exp C₀-1 := sub_nonneg.mpr (one_le_exp_iff.mpr hC₀.le)
  have hS : 0≤S := by unfold S; positivity
  let L := 1+M+S+2*(exp C₀-1)*S+M/b+(M/b)^2
  have hL : 0<L := by unfold L; positivity
  have hLM : M≤L := by unfold L; linarith [mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLS : S≤L := by unfold L; linarith [mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLF : 2*(exp C₀-1)*S≤L := by unfold L; linarith [div_nonneg hM.le hb.le,sq_nonneg (M/b)]
  have hLA : M/b≤L := by unfold L; linarith [mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,sq_nonneg (M/b)]
  have hLA2 : (M/b)^2≤L := by unfold L; linarith [mul_nonneg (mul_nonneg (by norm_num : (0:ℝ)≤2) hExp) hS,div_nonneg hM.le hb.le]
  let e := min ε (ε/(2*((9+|κ|)*L/4)))
  have he : 0<e := lt_min hε (div_pos hε (by positivity))
  have he' : e≤ε := min_le_left _ _
  have he1' : e≤1 := he'.trans he1
  have hET : e*((9+|κ|)*L/4)≤ε/2 := by
    have hh := (le_div_iff₀ (show 0<2*((9+|κ|)*L/4) by positivity)).mp (min_le_right ε (ε/(2*((9+|κ|)*L/4))))
    linarith
  refine ⟨L,hL,?_⟩
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hs.eventually (eventually_gt_atTop (max 1 (M/δ))),
    tangent_window hb hM he h] with n hn hsn htangent
  intro ω q hloc hrate hX hY hedge hbulk
  obtain ⟨hf,hx,hr,hT,hmean,hroot⟩ := hloc
  simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff] at hrate
  let d := R*(chosen R s n ω:ℝ)
  let A := optWidth s n ω d
  let T := lineOpt κ (X s n ω) (Y s n ω)
  let t := T/sqrt n
  let a := A/(n:ℝ)
  let r := chartWidth h b (d/n) a t
  let p := trial s n ω d r t
  have hdpos : 0<profile s n ω d := HalfStudentBothHeldWindow.chosen_profile_positive hb hR s hn ω hx
  have hdn : 0≤d := chosen_nonneg hb hR s n ω hx
  have hdR : d≤R := (le_abs_self _).trans (chosen_bound hR s n ω)
  have hA : 0≤A := optWidth_nonneg hb s n ω d
  have hcap : A≤H₀*d := by
    unfold profile at hdpos
    rw [HalfStudentHeldTrials.peak_slope_eq hb] at hdpos
    change 0<H₀/b*d-3*A/(2*b) at hdpos
    have hh := mul_pos hb hdpos
    field_simp [hb.ne'] at hh
    linarith
  have hAB : A≤M := hcap.trans ((mul_le_mul_of_nonneg_left hdR H₀_pos.le).trans hMA)
  have hTb : T≤T₀ := lineOpt_bound hB.le hX hY
  have hTn : 0≤T := lineOpt_nonneg _ _ _
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr hn0
  have hs1 : 1<sqrt (n:ℝ) := (le_max_left _ _).trans_lt hsn
  have hsmall : M/sqrt n<δ := by
    apply (div_lt_iff₀ hs0).mpr
    have hh := (div_lt_iff₀ hδ).mp ((le_max_right _ _).trans_lt hsn)
    linarith
  have hnS : sqrt (n:ℝ)≤n := by nlinarith [sq_sqrt hn0.le,mul_nonneg (sub_nonneg.mpr hs1.le) (sqrt_nonneg (n:ℝ))]
  have hdp : |d/(n:ℝ)|<δ := by
    rw [abs_of_nonneg (div_nonneg hdn hn0.le)]
    exact (div_le_div_of_nonneg_left hdn hs0 hnS).trans_lt
      ((div_le_div_of_nonneg_right (hdR.trans hMR) hs0.le).trans_lt hsmall)
  have hap : a<δ := (div_le_div_of_nonneg_left hA hs0 hnS).trans_lt
    ((div_le_div_of_nonneg_right hAB hs0.le).trans_lt hsmall)
  have htp : t<δ := (div_le_div_of_nonneg_right (hTb.trans hMT) hs0.le).trans_lt hsmall
  obtain ⟨hr',hp,hh⟩ := htrial (d/n) a t hdp (div_nonneg hA hn0.le) hap (div_nonneg hTn hs0.le) htp
  have hD' : (n:ℝ)*p 0=d := by change (n:ℝ)*(d/n)=d; field_simp [hn0.ne']
  have hA' : (n:ℝ)*p 1=A := by change (n:ℝ)*(A/n)=A; field_simp [hn0.ne']
  have hT' : sqrt n*p 3=T := by change sqrt n*(T/sqrt n)=T; field_simp [hs0.ne']
  have hUq : |sqrt n*uCoord b q-κ*(sqrt n*q 3)|≤e := by
    unfold uCoord
    rw [hroot]
    exact htangent _ _ _ (hrate.1.1.trans hMB) (hrate.1.2.trans hMB) (hrate.2.2.trans hMB)
  have hUp : |sqrt n*uCoord b p-κ*(sqrt n*p 3)|≤e := by
    have hd' : |(n:ℝ)*(d/n)|≤M := by rw [show (n:ℝ)*(d/n)=d by field_simp [hn0.ne'],abs_of_nonneg hdn]; exact hdR.trans hMR
    have ha' : |(n:ℝ)*a|≤M := by change |(n:ℝ)*(A/n)|≤M; rw [show (n:ℝ)*(A/n)=A by field_simp [hn0.ne'],abs_of_nonneg hA]; exact hAB
    have ht' : |sqrt n*t|≤M := by change |sqrt n*(T/sqrt n)|≤M; rw [show sqrt n*(T/sqrt n)=T by field_simp [hs0.ne'],abs_of_nonneg hTn]; exact hTb.trans hMT
    exact htangent _ _ _ hd' ha' ht'
  have hpU : |sqrt n*uCoord b p|≤M := by
    have hUp' := hUp
    rw [hT'] at hUp'
    have h := abs_sub_le (sqrt n*uCoord b p) (κ*(sqrt n*p 3)) 0
    simp only [sub_zero,hT'] at h
    rw [show |κ*T|=|κ| *T by rw [abs_mul,abs_of_nonneg hTn]] at h
    exact (h.trans (add_le_add hUp' (mul_le_mul_of_nonneg_left hTb (abs_nonneg κ)))).trans
      (by linarith only [he1',hMU])
  have hpT : |sqrt n*p 3|≤M := by rw [hT',abs_of_nonneg hTn]; exact hTb.trans hMT
  have hQ (v : V) (hv : v∈D) (hu : |sqrt n*uCoord b v|≤M) (ht : |sqrt n*v 3|≤M) :
      |bulkSum s n ω v-quad (X s n ω) (Y s n ω) (sqrt n*uCoord b v) (sqrt n*v 3)|≤ε/2 := by
    by_contra! hh
    exact hbulk ⟨uCoord b v,v 3,hv.2.2.2.1,hu.trans hLM,ht.trans hLM,hh⟩
  have hQq := hQ q hf.1 (hrate.2.1.trans hMB) (hrate.2.2.trans hMB)
  have hQp := hQ p hp hpU hpT
  have hline (v : V) (hv : v∈D) (hu : |sqrt n*uCoord b v|≤M) (ht : |sqrt n*v 3|≤M)
      (he : |sqrt n*uCoord b v-κ*(sqrt n*v 3)|≤e) :
      |bulkSum s n ω v-quad (X s n ω) (Y s n ω) (κ*(sqrt n*v 3)) (sqrt n*v 3)|≤ε := by
    have hh := quad_tangent_error (κ:=κ) (Y:=Y s n ω) hL.le (hX.trans (hMB.trans hLM)) (hu.trans hLM) (ht.trans hLM) he
    have htri := abs_sub_le (bulkSum s n ω v) (quad (X s n ω) (Y s n ω) (sqrt n*uCoord b v) (sqrt n*v 3))
      (quad (X s n ω) (Y s n ω) (κ*(sqrt n*v 3)) (sqrt n*v 3))
    linarith [hQ v hv hu ht,hh,hET]
  have hbulkcap : bulkSum s n ω q≤3*B^2+1 := by
    let U := sqrt n*uCoord b q
    let W := sqrt n*q 3
    have h1 : U*X s n ω≤B^2 := (le_abs_self _).trans (by rw [abs_mul,pow_two]; exact mul_le_mul hrate.2.1 hX (abs_nonneg _) hB.le)
    have h2 : W*Y s n ω≤B^2 := (le_abs_self _).trans (by rw [abs_mul,pow_two]; exact mul_le_mul hrate.2.2 hY (abs_nonneg _) hB.le)
    have h3 : U*W≤B^2 := (le_abs_self _).trans (by rw [abs_mul,pow_two]; exact mul_le_mul hrate.2.1 hrate.2.2 (abs_nonneg _) hB.le)
    have h4 : quad (X s n ω) (Y s n ω) U W≤3*B^2 := by unfold quad; linarith [sq_nonneg U,sq_nonneg W]
    change |bulkSum s n ω q-quad (X s n ω) (Y s n ω) U W|≤ε/2 at hQq
    linarith [(abs_le.mp hQq).2]
  have hcross : crossSum s n ω q≤C₀ := by
    by_cases hd : 0≤q 0
    · have he := edge_upper_inward hb s hn ω hx hf.1 hr hd hT hmean
      have hfit := fit_contrast hb s hn ω hx (competitive hb s n ω hx hf) hr
      change 0≤edgeContrast s n ω q+bulkSum s n ω q at hfit
      have hh := mul_le_mul_of_nonneg_left ((le_abs_self _).trans hrate.1.1) (show 0≤(81/100:ℝ)/b by positivity)
      have ha : 0≤(99/100)*(n:ℝ)*q 1/b := by positivity [hf.1.1]
      unfold C₀
      ring_nf at he hh ha ⊢
      linarith
    · have hz : crossSum s n ω q=0 := by
        unfold crossSum
        apply Finset.sum_eq_zero
        intro i hi
        rw [max_eq_right (by linarith [le_of_not_ge hd,hx i] : q 0-s.obs i ω≤0),zero_div,Twopiece2HalfJoint.studentLoss_zero]
      rw [hz]
      exact hC₀.le
  obtain ⟨hSq,hFq⟩ := crossed_ratios_bounded s n ω hf.1 hcross
  have hFq' : crossFourth s n ω q≤L :=
    (hFq.trans (mul_le_mul_of_nonneg_left hSq (mul_nonneg (by norm_num) hExp))).trans hLF
  have hSp : crossSquare s n ω p≤M/b := by
    change crossSquare s n ω (trial s n ω d r t)≤_
    rw [trial_cross hb s hn]
    exact div_le_div_of_nonneg_right hAB hb.le
  have hFp : crossFourth s n ω p≤L := (fourth_le_square s n ω p).trans
    ((pow_le_pow_left₀ (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hSp 2).trans hLA2)
  have hE (v : V) (hv : v∈D) (hrv : 0<v 2) (hd : |(n:ℝ)*v 0|≤M) (ha : (n:ℝ)*v 1≤M)
      (hu : |sqrt n*uCoord b v|≤M) (ht : |sqrt n*v 3|≤M)
      (hSv : crossSquare s n ω v≤L) (hFv : crossFourth s n ω v≤L) :
      |edgeContrast s n ω v-edgeModel s n ω v|≤ε := by
    by_contra! hbad
    exact hedge ⟨v,hv,hrv,hd.trans hLM,ha.trans hLM,hSv,hFv,hu.trans hLM,ht.trans hLM,hbad⟩
  have heq := hE q hf.1 hr (hrate.1.1.trans hMB) ((le_abs_self _).trans (hrate.1.2.trans hMB))
    (hrate.2.1.trans hMB) (hrate.2.2.trans hMB) (hSq.trans hLS) hFq'
  have hep := hE p hp hr' (by rw [hD',abs_of_nonneg hdn]; exact hdR.trans hMR) (by rw [hA']; exact hAB)
    hpU hpT (hSp.trans hLA) hFp
  rw [show edgeModel s n ω p=profile s n ω d from trial_edge_eq hb s hn ω d r t] at hep
  have hLq := hline q hf.1 (hrate.2.1.trans hMB) (hrate.2.2.trans hMB) hUq
  have hLp := hline p hp hpU hpT hUp
  rw [hT'] at hLp
  exact ⟨joint_regret hb s hn ω hf hx hr d r hr' hp hh ε heq hLq hep hLp,hUq.trans he'⟩

end Sample
#print axioms good_regret
end Asymptotics.HalfStudentOneHeldWindow
end
