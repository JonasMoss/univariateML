module
public import Asymptotics.Families.HalfStudentBothHeldReport

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory Metric
namespace Asymptotics.HalfStudentOneHeldChart
open HalfStudentNormalConfine (D truth)
open HalfStudentNormalBulk (uCoord)
open HalfStudentNormalHeldGeometry
open HalfStudentHeldTrials (disc disc_pos width_zero variance_direction_derivative L_zero)
open HalfStudentHeldBulkSmall (uChart uChart_diff uChart_zero)
open HalfStudentBothHeldReport (u_uniform)
open TwoPieceStudentRegular (V halfOrdExt)

noncomputable def slope (holdMean : Bool) : ℝ :=
  if holdMean then 3/2 else (2-(3/2)*H₀^2)/C 0
noncomputable def held (holdMean : Bool) (b : ℝ) (q : V) : Prop :=
  if holdMean then mean q=b*H₀ else variance q=b^2*C 0
noncomputable def chartWidth (holdMean : Bool) (b d a t : ℝ) :=
  if holdMean then meanWidth b d a t else varianceWidth b a t

noncomputable def uVar (b : ℝ) (p : ℝ×ℝ) :=
  b^2/(varianceWidth b p.1 p.2)^2-1

theorem uVar_zero {b : ℝ} (hb : 0<b) : uVar b 0=0 := by
  unfold uVar
  change b^2/(varianceWidth b 0 0)^2-1=0
  rw [width_zero hb]
  field_simp [hb.ne'] <;> ring

theorem variance_width_diff {b : ℝ} (hb : 0<b) :
    DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ varianceWidth b p.1 p.2) 0 := by
  have hs : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ p.2) 0 := differentiableAt_snd
  have hc : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ C p.2) 0 := by
    exact C_derivative.differentiableAt.comp (0:ℝ×ℝ) hs
  have hl : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ L p.2) 0 := by
    exact HalfStudentHeldTrials.L_derivative.differentiableAt.comp (0:ℝ×ℝ) hs
  have hd : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ disc b p.1 p.2) 0 := by
    unfold disc
    fun_prop
  have hroot := hd.sqrt (disc_pos hb).ne'
  have hnum : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ -(L p.2)*p.1+sqrt (disc b p.1 p.2)) 0 :=
    (hl.neg.mul differentiableAt_fst).add hroot
  have hden : DifferentiableAt ℝ (fun p : ℝ×ℝ ↦ 2*C p.2) 0 := hc.const_mul 2
  have h := hnum.mul (hden.inv (mul_ne_zero two_ne_zero C_zero_pos.ne'))
  convert h using 1
  funext p
  simp [varianceWidth,div_eq_mul_inv,disc]

theorem uVar_diff {b : ℝ} (hb : 0<b) : DifferentiableAt ℝ (uVar b) 0 := by
  have hw := (variance_width_diff hb).pow 2
  have hd : (varianceWidth b 0 0)^2≠0 := by rw [width_zero hb]; positivity
  have hh := (hw.inv hd).const_mul (b^2)
  have h := hh.sub (differentiableAt_const 1)
  convert h using 1
  funext p
  simp [uVar,div_eq_mul_inv]

theorem uVar_direction {b : ℝ} (hb : 0<b) (A T : ℝ) :
    HasDerivAt (fun h : ℝ ↦ uVar b (A*h,T*h))
      (L 0*A/(b*C 0)+slope false*T) 0 := by
  have hw := (variance_direction_derivative hb A T).pow 2
  have hz : (varianceWidth b (A*0) (T*0))^2≠0 := by simp [width_zero hb,hb.ne']
  have h := ((hasDerivAt_const (0:ℝ) (b^2)).div hw hz).sub_const 1
  convert h using 1
  · rfl
  · simp only [Pi.pow_apply,mul_zero,width_zero hb,zero_mul,sub_zero,slope,ite_false]
    norm_num [slope]
    field_simp [hb.ne',C_zero_pos.ne']
    ring

theorem uVar_fderiv {b : ℝ} (hb : 0<b) (p : ℝ×ℝ) :
    fderiv ℝ (uVar b) 0 p=L 0*p.1/(b*C 0)+slope false*p.2 := by
  have h := (uVar_diff hb).hasFDerivAt
  have hline := (hasDerivAt_id (0:ℝ)).smul_const p
  have h' := h.comp_hasDerivAt_of_eq 0 hline (by simp)
  have ho := uVar_direction hb p.1 p.2
  have he : (fun h : ℝ ↦ uVar b (h•p))=(fun h ↦ uVar b (p.1*h,p.2*h)) := by
    funext h
    change uVar b (h*p.1,h*p.2)=_
    rw [mul_comm h p.1,mul_comm h p.2]
  change HasDerivAt (fun h : ℝ ↦ uVar b (h•p)) ((fderiv ℝ (uVar b) 0) (1•p)) 0 at h'
  rw [one_smul,he] at h'
  exact h'.unique ho

theorem uVar_uniform {b : ℝ} (hb : 0<b) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0,∀ a t : ℝ,|a|<δ→|t|<δ→
      |uVar b (a,t)-(L 0*a/(b*C 0)+slope false*t)|≤ε*max |a| |t| := by
  have h := (uVar_diff hb).hasFDerivAt.isLittleO.bound hε
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨δ,hδ,fun a t ha ht ↦ ?_⟩
  have hdist : dist (a,t) (0:ℝ×ℝ)<δ := by
    rw [dist_zero_right,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
    exact max_lt ha ht
  simpa [uVar_zero hb,uVar_fderiv hb,Prod.norm_def,Real.norm_eq_abs] using hδ' hdist

theorem root_branch_local {b : ℝ} (hb : 0<b) (holdMean : Bool) :
    ∃ r>0,∀ q : V,dist q (truth b)<r→held holdMean b q→
      q 2=chartWidth holdMean b (q 0) (q 1) (q 3) := by
  cases holdMean
  · have h (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
    have hc : ContinuousAt (fun q : V ↦ C (q 3)) (truth b) :=
      C_derivative.continuousAt.comp (f:=fun q : V ↦ q 3) (x:=truth b) (h 3).continuousAt
    have hl : ContinuousAt (fun q : V ↦ L (q 3)) (truth b) :=
      L_cont.comp (f:=fun q : V ↦ q 3) (x:=truth b) (h 3).continuousAt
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
    exact varianceWidth_eq hheld hC hR.le
  · exact ⟨1,one_pos,fun q _ h ↦ meanWidth_eq h⟩

/-- Both one-moment charts are uniformly feasible in a small neighborhood,
including exact zero missing width and zero inverse df. -/
theorem trial_feasible {b : ℝ} (hb : 0<b) (holdMean : Bool) :
    ∃ δ>0,∀ d a t : ℝ, |d|<δ→0≤a→a<δ→0≤t→t<δ→
      let r := chartWidth holdMean b d a t
      0<r ∧ (WithLp.toLp 2 ![d,a,r,t] : V)∈D ∧ held holdMean b (WithLp.toLp 2 ![d,a,r,t]) := by
  cases holdMean
  · have hc : ContinuousAt (fun p : ℝ×ℝ ↦ C p.2) 0 :=
      C_derivative.continuousAt.comp (f:=Prod.snd) (x:=(0:ℝ×ℝ)) continuous_snd.continuousAt
    have hl : ContinuousAt (fun p : ℝ×ℝ ↦ L p.2) 0 :=
      L_cont.comp (f:=Prod.snd) (x:=(0:ℝ×ℝ)) continuous_snd.continuousAt
    have hd : ContinuousAt (fun p : ℝ×ℝ ↦ disc b p.1 p.2) 0 := by unfold disc; fun_prop
    have hr := (variance_width_diff hb).continuousAt
    obtain ⟨δ,hδ,hbnd⟩ := Metric.mem_nhds_iff.mp
      ((hc.eventually (Ioi_mem_nhds C_zero_pos)).and
      ((hd.eventually (Ioi_mem_nhds (disc_pos hb))).and
      (hr.eventually (Ioi_mem_nhds (show 0<varianceWidth b 0 0 by rwa [width_zero hb])))))
    refine ⟨min δ (1/4),lt_min hδ (by norm_num),fun d a t _ ha ha' ht ht' ↦ ?_⟩
    have hdist : dist (a,t) (0:ℝ×ℝ)<δ := by
      rw [dist_zero_right,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_nonneg ha,abs_of_nonneg ht]
      exact max_lt (ha'.trans_le (min_le_left _ _)) (ht'.trans_le (min_le_left _ _))
    obtain ⟨hC,hD,hR⟩ := hbnd hdist
    have ht1 : t≤1/2 := ht'.le.trans ((min_le_right _ _).trans (by norm_num))
    exact ⟨hR,⟨ha,hR.le,add_pos_of_nonneg_of_pos ha hR,ht,ht1⟩,varianceWidth_exact hC hD.le d⟩
  · have h : ContinuousAt (fun p : ℝ×ℝ×ℝ ↦ halfOrdExt p.2.2) 0 :=
      TwoPieceStudentRegular.halfOrdExt_derivative.continuousAt.comp (f:=fun p : ℝ×ℝ×ℝ ↦ p.2.2) (x:=0) (by fun_prop)
    have hc : ContinuousAt (fun p : ℝ×ℝ×ℝ ↦ meanWidth b p.1 p.2.1 p.2.2) 0 := by
      unfold meanWidth
      fun_prop (disch := exact (h_pos 0).ne')
    obtain ⟨δ,hδ,hbnd⟩ := Metric.mem_nhds_iff.mp (hc.eventually
      (Ioi_mem_nhds (show 0<meanWidth b 0 0 0 by rwa [HalfStudentHeldBulkSmall.width_zero hb])))
    refine ⟨min δ (1/4),lt_min hδ (by norm_num),fun d a t hd ha ha' ht ht' ↦ ?_⟩
    have hdist : dist (d,a,t) (0:ℝ×ℝ×ℝ)<δ := by
      rw [dist_zero_right,Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,abs_of_nonneg ha,abs_of_nonneg ht]
      exact max_lt (hd.trans_le (min_le_left _ _)) (max_lt (ha'.trans_le (min_le_left _ _)) (ht'.trans_le (min_le_left _ _)))
    have hr := hbnd hdist
    have ht1 : t≤1/2 := ht'.le.trans ((min_le_right _ _).trans (by norm_num))
    exact ⟨hr,⟨ha,hr.le,add_pos_of_nonneg_of_pos ha hr,ht,ht1⟩,meanWidth_exact b d a t⟩

/-- A local chart's root-n width deviation agrees with its shape tangent
uniformly on bounded n-edge/root-n-shape windows. -/
theorem tangent_window {b B ε : ℝ} (hb : 0<b) (hB : 0<B) (he : 0<ε) (holdMean : Bool) :
    ∀ᶠ n : ℕ in atTop,∀ d a t : ℝ, |(n:ℝ)*d|≤B→|(n:ℝ)*a|≤B→|sqrt n*t|≤B→
      |sqrt n*(b^2/(chartWidth holdMean b d a t)^2-1)-slope holdMean*(sqrt n*t)|≤ε := by
  let C₁ := 2/(b*H₀)+2/b+|L 0/(b*C 0)|
  have hC : 0<C₁ := by unfold C₁; positivity [H₀_pos]
  obtain ⟨δ,hδ,hU⟩ := u_uniform hb (show 0<ε/(2*B) by positivity)
  obtain ⟨δ',hδ',hV⟩ := uVar_uniform hb (show 0<ε/(2*B) by positivity)
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (max 1 (max (B/min δ δ') (2*C₁*B/ε))))] with n hsn
  intro d a t hd ha ht
  have hs0 : 0<sqrt (n:ℝ) := zero_lt_one.trans ((le_max_left _ _).trans_lt hsn)
  have hs1 : 1<sqrt (n:ℝ) := (le_max_left _ _).trans_lt hsn
  have hn0 : 0<(n:ℝ) := by have := sq_sqrt (Nat.cast_nonneg (α:=ℝ) n); nlinarith
  have hn : (n:ℝ)=sqrt n*sqrt n := by rw [← pow_two,sq_sqrt hn0.le]
  have hD : |sqrt n*d|≤B/sqrt n := by
    rw [hn,mul_assoc,abs_mul,abs_of_pos hs0] at hd
    exact (le_div_iff₀ hs0).mpr (by simpa [mul_comm] using hd)
  have hA : |sqrt n*a|≤B/sqrt n := by
    rw [hn,mul_assoc,abs_mul,abs_of_pos hs0] at ha
    exact (le_div_iff₀ hs0).mpr (by simpa [mul_comm] using ha)
  have hh : B/sqrt n≤B := div_le_self hB.le hs1.le
  have hsmall : B/sqrt n<min δ δ' := by
    apply (div_lt_iff₀ hs0).mpr
    have h := (div_lt_iff₀ (lt_min hδ hδ')).mp ((le_max_left _ _).trans_lt ((le_max_right _ _).trans_lt hsn))
    linarith
  have h0 (z : ℝ) (hz : |sqrt n*z|≤B) : |z|≤B/sqrt n := by
    rw [abs_mul,abs_of_pos hs0] at hz
    exact (le_div_iff₀ hs0).mpr (by simpa [mul_comm] using hz)
  have hd' := h0 d (hD.trans hh)
  have ha' := h0 a (hA.trans hh)
  have ht' := h0 t ht
  have hbd : |d|<δ := hd'.trans_lt (hsmall.trans_le (min_le_left _ _))
  have hba : |a|<δ := ha'.trans_lt (hsmall.trans_le (min_le_left _ _))
  have hbt : |t|<δ := ht'.trans_lt (hsmall.trans_le (min_le_left _ _))
  have hlin : C₁*(B/sqrt n)≤ε/2 := by
    have h := (div_lt_iff₀ he).mp ((le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hsn))
    have heq : C₁*(B/sqrt n)=(C₁*B)/sqrt n := by ring
    rw [heq]
    apply (div_le_iff₀ hs0).mpr
    linarith
  cases holdMean
  · have h := hV a t (ha'.trans_lt (hsmall.trans_le (min_le_right _ _))) (ht'.trans_lt (hsmall.trans_le (min_le_right _ _)))
    have hh := mul_le_mul_of_nonneg_left (h.trans (mul_le_mul_of_nonneg_left (max_le ha' ht') (by positivity : 0≤ε/(2*B)))) hs0.le
    have hEq : sqrt n*(ε/(2*B)*(B/sqrt n))=ε/2 := by field_simp [hB.ne',hs0.ne']
    rw [hEq] at hh
    have hcoeff : |L 0/(b*C 0)|≤C₁ := by unfold C₁; linarith [show 0≤2/(b*H₀) by positivity [H₀_pos],show 0≤2/b by positivity]
    have H := mul_le_mul_of_nonneg (hA) hcoeff (abs_nonneg _) (by positivity)
    have H' : |sqrt n*(L 0*a/(b*C 0))|≤ε/2 := by
      rw [show sqrt n*(L 0*a/(b*C 0))=(sqrt n*a)*(L 0/(b*C 0)) by ring,abs_mul]
      exact H.trans (by convert hlin using 1 <;> ring)
    change |sqrt n*uVar b (a,t)-slope false*(sqrt n*t)|≤ε
    have h1 : |sqrt n*(uVar b (a,t)-(L 0*a/(b*C 0)+slope false*t))|≤ε/2 := by
      rwa [abs_mul,abs_of_pos hs0]
    have h2 := abs_add_le (sqrt n*(uVar b (a,t)-(L 0*a/(b*C 0)+slope false*t))) (sqrt n*(L 0*a/(b*C 0)))
    rw [show sqrt n*(uVar b (a,t)-(L 0*a/(b*C 0)+slope false*t))+sqrt n*(L 0*a/(b*C 0))=sqrt n*uVar b (a,t)-slope false*(sqrt n*t) by ring] at h2
    linarith
  · have h := hU d a t hbd hba hbt
    have hh := mul_le_mul_of_nonneg_left (h.trans (mul_le_mul_of_nonneg_left (max_le hd' (max_le ha' ht')) (by positivity : 0≤ε/(2*B)))) hs0.le
    have hEq : sqrt n*(ε/(2*B)*(B/sqrt n))=ε/2 := by field_simp [hB.ne',hs0.ne']
    rw [hEq] at hh
    have h1 : |sqrt n*(uChart b (d,a,t)-(2*d/(b*H₀)-2*a/b+(3/2)*t))|≤ε/2 := by rwa [abs_mul,abs_of_pos hs0]
    have h2 : |sqrt n*(2*d/(b*H₀)-2*a/b)|≤ε/2 := by
      have h := abs_sub_le (sqrt n*d*(2/(b*H₀))) 0 (sqrt n*a*(2/b))
      simp only [sub_zero,zero_sub,abs_neg,abs_mul,abs_of_nonneg (show 0≤2/(b*H₀) by positivity [H₀_pos]),abs_of_nonneg (show 0≤2/b by positivity)] at h
      have hD' := mul_le_mul_of_nonneg_right hD (show 0≤2/(b*H₀) by positivity [H₀_pos])
      have hA' := mul_le_mul_of_nonneg_right hA (show 0≤2/b by positivity)
      have hh := mul_le_mul_of_nonneg_right (show 2/(b*H₀)+2/b≤C₁ by unfold C₁; linarith [abs_nonneg (L 0/(b*C 0))]) (div_nonneg hB.le hs0.le)
      rw [show sqrt n*(2*d/(b*H₀)-2*a/b)=sqrt n*d*(2/(b*H₀))-sqrt n*a*(2/b) by ring]
      rw [abs_of_pos hs0] at h
      rw [abs_mul,abs_of_pos hs0] at hD' hA'
      ring_nf at h hD' hA' hh hlin ⊢
      linarith
    change |sqrt n*uChart b (d,a,t)-(3/2)*(sqrt n*t)|≤ε
    have h := abs_add_le (sqrt n*(uChart b (d,a,t)-(2*d/(b*H₀)-2*a/b+(3/2)*t))) (sqrt n*(2*d/(b*H₀)-2*a/b))
    rw [show sqrt n*(uChart b (d,a,t)-(2*d/(b*H₀)-2*a/b+(3/2)*t))+sqrt n*(2*d/(b*H₀)-2*a/b)=sqrt n*uChart b (d,a,t)-(3/2)*(sqrt n*t) by ring] at h
    linarith

#print axioms tangent_window
#print axioms trial_feasible
end Asymptotics.HalfStudentOneHeldChart
end
