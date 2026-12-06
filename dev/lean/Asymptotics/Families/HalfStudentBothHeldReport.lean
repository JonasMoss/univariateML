module
public import Asymptotics.Families.HalfStudentBothHeldMLE

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentBothHeldReport
open HalfStudentNormalConfine HalfStudentNormalBulk
open HalfStudentNormalHeldGeometry (H₀ H₀_pos C C_zero_pos C_derivative L L_cont varianceWidth_eq mean meanWidth meanWidth_eq h_pos)
open HalfStudentHeldTrials (variance_direction_derivative)
open HalfStudentHeldFeasible (join2 join2_uniform)
open HalfStudentHeldBulkSmall (uChart uChart_diff uChart_zero width_zero)
open HalfStudentBothHeldRegret (held heldGlobalFit)
open HalfStudentBothHeldWindow (nRate nRate_tight fit_failure localGood localGood_failure)
open HalfStudentBothHeldMLE (edgeVector edgeVector_measurable global_edge_limit)
open TwoPieceStudentRegular (V halfOrdExt halfOrdExt_zero halfOrdExt_derivative)

theorem u_direction {b : ℝ} (hb : 0<b) (D A T : ℝ) :
    HasDerivAt (fun h : ℝ ↦ uChart b (D*h,A*h,T*h))
      (2*D/(b*H₀)-2*A/b+(3/2)*T) 0 := by
  have hd : HasDerivAt (fun h : ℝ ↦ D*h) D 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul D
  have ha : HasDerivAt (fun h : ℝ ↦ A*h) A 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul A
  have ht : HasDerivAt (fun h : ℝ ↦ T*h) T 0 := by simpa using (hasDerivAt_id (0:ℝ)).const_mul T
  have hh : HasDerivAt (fun h ↦ halfOrdExt (T*h)) (3*H₀/4*T) 0 := by
    have h : HasDerivAt halfOrdExt (3*H₀/4) (T*0) := by simpa [H₀] using halfOrdExt_derivative
    convert h.comp 0 ht using 1 <;> simp [Function.comp_def]
  have hw := ha.add ((hd.const_sub (b*H₀)).div hh (h_pos _).ne')
  have hz : meanWidth b (D*0) (A*0) (T*0)=b := by simpa using width_zero hb
  have he : (fun h : ℝ ↦ A*h+(b*H₀-D*h)/halfOrdExt (T*h)) 0=b := hz
  have huv := (hasDerivAt_const (0:ℝ) (b^2)).div (hw.pow 2) (by change (meanWidth b (D*0) (A*0) (T*0))^2≠0; rw [hz]; positivity)
  have h := huv.sub_const 1
  convert h using 1
  · rfl
  · simp only [Pi.add_apply,Pi.div_apply,Pi.pow_apply,mul_zero,sub_zero,halfOrdExt_zero,zero_add,zero_mul]
    change 2*D/(b*H₀)-2*A/b+(3/2)*T=_
    simp only [← show H₀=UnivariateML.TwoPieceNormal.halfMean from rfl]
    field_simp [hb.ne',H₀_pos.ne']
    ring

theorem u_fderiv {b : ℝ} (hb : 0<b) (p : ℝ×ℝ×ℝ) :
    fderiv ℝ (uChart b) 0 p=2*p.1/(b*H₀)-2*p.2.1/b+(3/2)*p.2.2 := by
  have h := (uChart_diff hb).hasFDerivAt
  have hline := (hasDerivAt_id (0:ℝ)).smul_const p
  have h' := h.comp_hasDerivAt_of_eq 0 hline (by simp)
  have ho := u_direction hb p.1 p.2.1 p.2.2
  have he : (fun h : ℝ ↦ uChart b (h•p))=(fun h ↦ uChart b (p.1*h,p.2.1*h,p.2.2*h)) := by
    funext h
    change uChart b (h*p.1,h*p.2.1,h*p.2.2)=_
    rw [mul_comm h p.1,mul_comm h p.2.1,mul_comm h p.2.2]
  change HasDerivAt (fun h : ℝ ↦ uChart b (h•p)) ((fderiv ℝ (uChart b) 0) (1•p)) 0 at h'
  rw [one_smul,he] at h'
  exact h'.unique ho

theorem u_uniform {b : ℝ} (hb : 0<b) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0,∀ d a t : ℝ,|d|<δ→|a|<δ→|t|<δ→
      |uChart b (d,a,t)-(2*d/(b*H₀)-2*a/b+(3/2)*t)|≤ε*max |d| (max |a| |t|) := by
  have h := (uChart_diff hb).hasFDerivAt.isLittleO.bound hε
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨δ,hδ,fun d a t hd ha ht ↦ ?_⟩
  have hdist : dist (d,a,t) (0:ℝ×ℝ×ℝ)<δ := by
    rw [dist_zero_right,Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs]
    exact max_lt hd (max_lt ha ht)
  simpa [uChart_zero hb,u_fderiv hb,Prod.norm_def,Real.norm_eq_abs] using hδ' hdist

theorem root_branch_local {b : ℝ} (hb : 0<b) :
    ∃ r>0,∀ q : V,dist q (truth b)<r→held b q→q 0=join2 b (q 1,q 3) := by
  have h (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hc : ContinuousAt (fun q : V ↦ C (q 3)) (truth b) := C_derivative.continuousAt.comp (f:=fun q : V ↦ q 3) (x:=truth b) (h 3).continuousAt
  have hl : ContinuousAt (fun q : V ↦ L (q 3)) (truth b) := L_cont.comp (f:=fun q : V ↦ q 3) (x:=truth b) (h 3).continuousAt
  have hh : ContinuousAt (fun q : V ↦ 2*C (q 3)*q 2+L (q 3)*q 1) (truth b) := by fun_prop
  have hcc : 0<C ((truth b) 3) := C_zero_pos
  have hroot : 0<2*C ((truth b) 3)*(truth b) 2+L ((truth b) 3)*(truth b) 1 := by
    change 0<2*C 0*b+L 0*0
    rw [mul_zero,add_zero]
    exact mul_pos (mul_pos two_pos C_zero_pos) hb
  obtain ⟨r,hr,hbnd⟩ := Metric.mem_nhds_iff.mp ((hc.eventually (Ioi_mem_nhds hcc)).and
    (hh.eventually (Ioi_mem_nhds hroot)))
  refine ⟨r,hr,fun q hd hheld ↦ ?_⟩
  obtain ⟨hC,hR⟩ := hbnd hd
  have hv := varianceWidth_eq hheld.2 hC hR.le
  unfold held at hheld
  unfold mean at hheld
  unfold join2
  rw [← hv]
  linarith [hheld.1]

noncomputable def shapeMap (b : ℝ) (p : ℝ×ℝ) := 4*C 0*p.1/(b*H₀)-2*p.2/b
noncomputable def reportMap (b : ℝ) (p : ℝ×ℝ) : (ℝ×ℝ)×(ℝ×ℝ) :=
  (p,(2*p.1/(b*H₀)-2*p.2/b+(3/2)*shapeMap b p,shapeMap b p))

theorem reportMap_cont (b : ℝ) : Continuous (reportMap b) := by unfold reportMap shapeMap; fun_prop

/-- On a bounded n-window the moment constraints determine both bulk
coordinates from the edge coordinates, with uniform vanishing error. -/
theorem report_error {b B ε : ℝ} (hb : 0<b) (hB : 0<B) (hε : 0<ε) :
    ∃ r>0,∀ᶠ n : ℕ in atTop,∀ q : V,dist q (truth b)<r→held b q→
      ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(n:ℝ)*q 3)‖≤B→
      ‖((((n:ℝ)*q 0,(n:ℝ)*q 1),((n:ℝ)*uCoord b q,(n:ℝ)*q 3))-
        reportMap b ((n:ℝ)*q 0,(n:ℝ)*q 1))‖<ε := by
  obtain ⟨r,hr,hroot⟩ := root_branch_local hb
  let β := b*H₀/(4*C 0)
  have hβ : 0<β := by unfold β; positivity [H₀_pos,C_zero_pos]
  obtain ⟨δ,hδ,hj⟩ := join2_uniform hb (show 0<ε*β/(8*B) by positivity)
  obtain ⟨δ',hδ',hu⟩ := u_uniform hb (show 0<ε/(4*B) by positivity)
  refine ⟨r,hr,?_⟩
  have hnR : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hnR.eventually (eventually_gt_atTop (B/min δ δ'))] with n hn hlarge
  intro q hd hheld hBq
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hsmall : B/(n:ℝ)<min δ δ' := by
    apply (div_lt_iff₀ hn0).mpr
    have hh := (div_lt_iff₀ (lt_min hδ hδ')).mp hlarge
    linarith
  simp only [Prod.norm_def,Real.norm_eq_abs,max_le_iff,abs_mul,abs_of_nonneg hn0.le] at hBq
  have h0 : |q 0|≤B/n := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hBq.1.1)
  have h1 : |q 1|≤B/n := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hBq.1.2)
  have h3 : |q 3|≤B/n := (le_div_iff₀ hn0).mpr (by simpa [mul_comm] using hBq.2)
  have h := hj (q 1) (q 3) (h1.trans_lt (hsmall.trans_le (min_le_left _ _))) (h3.trans_lt (hsmall.trans_le (min_le_left _ _)))
  have h' := hu (q 0) (q 1) (q 3) (h0.trans_lt (hsmall.trans_le (min_le_right _ _)))
    (h1.trans_lt (hsmall.trans_le (min_le_right _ _))) (h3.trans_lt (hsmall.trans_le (min_le_right _ _)))
  rw [← hroot q hd hheld] at h
  have he : uCoord b q=uChart b (q 0,q 1,q 3) := by unfold uCoord uChart; rw [meanWidth_eq hheld.1]
  rw [← he] at h'
  have ht : |(n:ℝ)*q 3-shapeMap b ((n:ℝ)*q 0,(n:ℝ)*q 1)|≤ε/8 := by
    have hbound := h.trans (mul_le_mul_of_nonneg_left (max_le h1 h3) (by positivity : 0≤ε*β/(8*B)))
    have hEq : (n:ℝ)*q 3-shapeMap b ((n:ℝ)*q 0,(n:ℝ)*q 1)=
        -(n:ℝ)/β*(q 0-(H₀*q 1/(2*C 0)+b*H₀*q 3/(4*C 0))) := by
      unfold shapeMap β
      field_simp [hb.ne',H₀_pos.ne',C_zero_pos.ne']
      ring
    rw [hEq,abs_mul,abs_of_nonpos (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hn0.le) hβ.le),neg_div,neg_neg]
    have hh := mul_le_mul_of_nonneg_left hbound (div_nonneg hn0.le hβ.le)
    convert hh using 1
    field_simp [hb.ne',hβ.ne',hn0.ne',hB.ne']
  have hu' : |(n:ℝ)*uCoord b q-(2*((n:ℝ)*q 0)/(b*H₀)-2*((n:ℝ)*q 1)/b+(3/2)*((n:ℝ)*q 3))|≤ε/4 := by
    have hbound := h'.trans (mul_le_mul_of_nonneg_left (max_le h0 (max_le h1 h3)) (by positivity : 0≤ε/(4*B)))
    have heq : (n:ℝ)*uCoord b q-(2*((n:ℝ)*q 0)/(b*H₀)-2*((n:ℝ)*q 1)/b+(3/2)*((n:ℝ)*q 3))=
        (n:ℝ)*(uCoord b q-(2*q 0/(b*H₀)-2*q 1/b+(3/2)*q 3)) := by ring
    rw [heq,abs_mul,abs_of_nonneg hn0.le]
    convert mul_le_mul_of_nonneg_left hbound hn0.le using 1
    field_simp [hn0.ne',hB.ne']
  have hU : |(n:ℝ)*uCoord b q-(2*((n:ℝ)*q 0)/(b*H₀)-2*((n:ℝ)*q 1)/b+(3/2)*shapeMap b ((n:ℝ)*q 0,(n:ℝ)*q 1))|<ε := by
    rw [abs_le] at hu' ht
    rw [abs_lt]
    constructor <;> linarith [hu'.1,hu'.2,ht.1,ht.2]
  simp only [reportMap,Prod.sub_def,Prod.norm_def,Real.norm_eq_abs,max_lt_iff,sub_self,abs_zero]
  exact ⟨⟨by simpa using hε,by simpa using hε⟩,hU,ht.trans_lt (by linarith)⟩

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def fitVector (b : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  let q := m.estimate n ω
  (((n:ℝ)*q 0,(n:ℝ)*q 1),((n:ℝ)*uCoord b q,(n:ℝ)*q 3))

theorem fitVector_measurable (b : ℝ) (m : EstimatorSequence Ω V) (n : ℕ) : Measurable (fitVector b m n) := by
  unfold fitVector uCoord
  have hm := m.measurable_estimate n
  have h (i : Fin 4) : Measurable (fun ω ↦ m.estimate n ω i) :=
    (PiLp.continuous_apply 2 _ i).measurable.comp hm
  fun_prop

theorem fit_error {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ fitVector b m n ω-reportMap b (edgeVector m n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  refine ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B₀,hB₀,hBtail⟩ := nRate_tight hb s m hf e he
  let B := B₀+1
  have hB : 0<B := by dsimp [B]; linarith
  obtain ⟨r,hr,hbound⟩ := report_error hb hB hε
  have hC := likelihood_consistent hb s m (fit_failure hb s m hf)
  rw [Consistent,tendstoInMeasure_iff_dist] at hC
  have hsum := (hC r hr).add hf
  filter_upwards [hBtail,hbound,hsum.eventually (Iio_mem_nhds (show 0+0<e by simpa using he))] with n hn hgood hsmall
  let F := {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}
  let G := {ω | r≤dist (m.estimate n ω) (truth b)}
  let T := {ω | B₀<‖nRate m n ω‖}
  have hsub : {ω | ε≤‖(fitVector b m n ω-reportMap b (edgeVector m n ω))-0‖}⊆(G∪F)∪T := by
    intro ω hw
    by_contra! hbad
    simp only [mem_union,not_or,F,G,T,mem_setOf_eq,not_not] at hbad
    have hBq := (not_lt.mp hbad.2).trans (show B₀≤B by dsimp [B]; linarith)
    have hh := hgood (m.estimate n ω) (not_le.mp hbad.1.1) hbad.1.2.2.1 hBq
    change ε≤‖(fitVector b m n ω-reportMap b (edgeVector m n ω))-0‖ at hw
    rw [sub_zero] at hw
    exact (not_lt_of_ge hw) hh
  exact ((measure_mono hsub).trans ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))).trans_lt
    ((ENNReal.add_lt_add hsmall hn).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))

/-- Full joint n-rate limit of the actual mean-and-SD-held SSTD MLE at
the half-normal face. Both free bulk coordinates are determined by
the limiting edge profile through the held constraints. -/
theorem global_physical_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬heldGlobalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure (ℝ×ℝ),
      TendstoInDistribution (fitVector b m) atTop (reportMap b) (fun _ ↦ P) (L : Measure (ℝ×ℝ)) ∧
      let hB : 0<sqrt 2*b := by positivity
      Tendsto (fun A : ℝ ↦ HalfStudentBothHeldMLE.windowLaw b (HalfNormalProfileLimit.goodRadius (sqrt 2*b) hB A)
        (HalfNormalProfileLimit.goodRadius_spec hB A).2) atTop (𝓝 L) := by
  obtain ⟨L,hL,hwin⟩ := global_edge_limit hb s m hf
  refine ⟨L,?_,hwin⟩
  have h := hL.continuous_comp (reportMap_cont b)
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ h (fit_error hb s m hf)
    (fun n ↦ (fitVector_measurable b m n).aemeasurable)

open HalfStudentNormalReported (inwardParam outwardParam inwardEstimator inward_mem outward_mem inward_outward density_inward)
open HalfHeldCrossingRate (toInward toPhysical translatedLaw)

theorem mean_inward (right : Bool) (e : ℝ) (q : V) :
    mean (inwardParam right e q)=toInward right e (mean q) := by
  cases right <;> simp [mean,inwardParam,toInward] <;> ring

theorem variance_inward (right : Bool) (e : ℝ) (q : V) :
    HalfStudentNormalHeldGeometry.variance (inwardParam right e q)=HalfStudentNormalHeldGeometry.variance q := by
  cases right <;> simp [HalfStudentNormalHeldGeometry.variance,inwardParam] <;> ring

noncomputable def physicalHeld (right : Bool) (e b : ℝ) (q : V) : Prop :=
  mean q=toPhysical right e (b*H₀) ∧ HalfStudentNormalHeldGeometry.variance q=b^2*C 0

theorem held_inward_iff (right : Bool) (e b : ℝ) (q : V) :
    held b (inwardParam right e q) ↔ physicalHeld right e b q := by
  unfold held physicalHeld
  rw [mean_inward,variance_inward]
  cases right <;> simp [toInward,toPhysical] <;> intro hv <;> constructor <;> intro h <;> linarith

noncomputable def translatedFit {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ physicalHeld right e b q ∧ ∀ p∈D,physicalHeld right e b p→
    (∏ i∈Finset.range n,density (s.obs i ω) p)≤∏ i∈Finset.range n,density (s.obs i ω) q

theorem translated_fit_inward {b : ℝ} (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (n : ℕ) (ω : Ω) {q : V}
    (hf : translatedFit right e s n ω q) :
    heldGlobalFit (HalfNormalMLE.inwardSample right e (sqrt 2*b) s) n ω (inwardParam right e q) := by
  refine ⟨inward_mem right e hf.1,(held_inward_iff right e b q).mpr hf.2.1,fun p hp hh ↦ ?_⟩
  have hheld : physicalHeld right e b (outwardParam right e p) := by
    apply (held_inward_iff right e b _).mp
    rwa [inward_outward]
  have h := hf.2.2 (outwardParam right e p) (outward_mem right e hp) hheld
  have he (i : ℕ) : (HalfNormalMLE.inwardSample right e (sqrt 2*b) s).obs i ω=toInward right e (s.obs i ω) := rfl
  have hp' (i : ℕ) : density (toInward right e (s.obs i ω)) p=density (s.obs i ω) (outwardParam right e p) :=
    (by rw [inward_outward] : density (toInward right e (s.obs i ω)) p=density (toInward right e (s.obs i ω)) (inwardParam right e (outwardParam right e p))).trans (density_inward right e _ _)
  simp_rw [he,hp',density_inward]
  exact h

/-- Full physical law at either translated half-normal truth with
the ordinary mean and standard deviation fixed at their true values. -/
theorem translated_global_physical_limit (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2*b))) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure (ℝ×ℝ),
      TendstoInDistribution (fitVector b (inwardEstimator right e m)) atTop (reportMap b) (fun _ ↦ P) (L : Measure (ℝ×ℝ)) ∧
      let hB : 0<sqrt 2*b := by positivity
      Tendsto (fun A : ℝ ↦ HalfStudentBothHeldMLE.windowLaw b (HalfNormalProfileLimit.goodRadius (sqrt 2*b) hB A)
        (HalfNormalProfileLimit.goodRadius_spec hB A).2) atTop (𝓝 L) := by
  apply global_physical_limit hb (HalfNormalMLE.inwardSample right e (sqrt 2*b) s)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω hbad hgood ↦ hbad (translated_fit_inward right e s n ω hgood))

end Sample
#print axioms translated_global_physical_limit
#print axioms global_physical_limit
#print axioms fit_error
#print axioms report_error
end Asymptotics.HalfStudentBothHeldReport
end
