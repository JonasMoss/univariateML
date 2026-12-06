module
public import Asymptotics.Families.HalfStudentNormalMLE
public import Asymptotics.Families.TwoPieceStudentNormalMoments

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalHeldGeometry
open TwoPieceStudentRegular (V halfOrdExt halfOrdExt_zero halfOrdExt_derivative)
open UnivariateML.TwoPieceNormal (halfMean)
open HalfStudentNormalConfine HalfStudentNormalBulk
noncomputable def H₀ : ℝ := halfMean
theorem H₀_pos : 0<H₀ := sqrt_pos.mpr (div_pos two_pos pi_pos)
theorem H₀_sq_lt : H₀^2<1 := by
  unfold H₀ halfMean
  rw [sq_sqrt (by positivity)]
  exact (div_lt_one pi_pos).mpr (by linarith [pi_gt_three])
theorem h_pos (t : ℝ) : 0<halfOrdExt t := by
  unfold TwoPieceStudentRegular.halfOrdExt
  exact mul_pos H₀_pos (exp_pos _)

noncomputable def mean (q : V) := q 0+halfOrdExt (q 3)*(q 2-q 1)
noncomputable def variance (q : V) :=
  ((q 2)^2-q 1*q 2+(q 1)^2)/(1-2*q 3)-halfOrdExt (q 3)^2*(q 2-q 1)^2
noncomputable def meanWidth (b d a t : ℝ) := a+(b*H₀-d)/halfOrdExt t

theorem meanWidth_eq {b : ℝ} {q : V} (h : mean q=b*H₀) :
    q 2=meanWidth b (q 0) (q 1) (q 3) := by
  unfold meanWidth
  have hh := h_pos (q 3)
  unfold mean at h
  -- Solve the single linear mean equation.
  field_simp [hh.ne']
  linarith

theorem meanWidth_exact (b d a t : ℝ) :
    mean (WithLp.toLp 2 ![d,a,meanWidth b d a t,t])=b*H₀ := by
  change d+halfOrdExt t*(meanWidth b d a t-a)=_
  unfold meanWidth
  field_simp [(h_pos t).ne']
  ring

noncomputable def C (t : ℝ) := 1/(1-2*t)-halfOrdExt t^2
noncomputable def L (t : ℝ) := -(1/(1-2*t))+2*halfOrdExt t^2
noncomputable def varianceWidth (b a t : ℝ) :=
  (-(L t)*a+sqrt ((L t)^2*a^2+4*C t*(b^2*C 0-C t*a^2)))/(2*C t)

theorem C_zero : C 0=1-H₀^2 := by simp [C,H₀,halfOrdExt_zero]
theorem C_zero_pos : 0<C 0 := by rw [C_zero]; exact sub_pos.mpr H₀_sq_lt

theorem variance_expand (q : V) :
    variance q=C (q 3)*(q 2)^2+L (q 3)*q 1*q 2+C (q 3)*(q 1)^2 := by
  unfold variance C L
  ring

theorem C_derivative : HasDerivAt C (2-(3/2)*H₀^2) 0 := by
  have hd := ((hasDerivAt_id (0:ℝ)).const_mul 2).const_sub 1
  have h := (hasDerivAt_const (0:ℝ) (1:ℝ)).div hd (by norm_num)
  have hh := h.sub (halfOrdExt_derivative.pow 2)
  convert hh using 1
  · rfl
  · simp [H₀,halfOrdExt_zero]
    ring

theorem L_cont : ContinuousAt L 0 := by
  have hh := halfOrdExt_derivative.continuousAt
  unfold L
  fun_prop (disch := norm_num)

theorem varianceWidth_exact {b a t : ℝ} (hC : 0<C t)
    (hdisc : 0≤(L t)^2*a^2+4*C t*(b^2*C 0-C t*a^2)) (d : ℝ) :
    variance (WithLp.toLp 2 ![d,a,varianceWidth b a t,t])=b^2*C 0 := by
  rw [variance_expand]
  change C t*(varianceWidth b a t)^2+L t*a*varianceWidth b a t+C t*a^2=_
  unfold varianceWidth
  field_simp [hC.ne']
  have he : L t^2*a^2+C t*4*(b^2*C 0-C t*a^2)=L t^2*a^2+4*C t*(b^2*C 0-C t*a^2) := by ring
  rw [he]
  nlinarith only [sq_sqrt hdisc]

theorem varianceWidth_eq {b : ℝ} {q : V} (h : variance q=b^2*C 0)
    (hC : 0<C (q 3)) (hroot : 0≤2*C (q 3)*q 2+L (q 3)*q 1) :
    q 2=varianceWidth b (q 1) (q 3) := by
  rw [variance_expand] at h
  have hD : (L (q 3))^2*(q 1)^2+4*C (q 3)*(b^2*C 0-C (q 3)*(q 1)^2)=
      (2*C (q 3)*q 2+L (q 3)*q 1)^2 := by
    rw [← h]
    ring
  unfold varianceWidth
  rw [hD,sqrt_sq hroot]
  field_simp [hC.ne']
  ring

/-- The two one-moment constraints have different tangents in the
relative inverse-width / inverse-df plane. -/
theorem meanWidth_axis_derivative {b : ℝ} (hb : 0<b) :
    HasDerivAt (fun t : ℝ ↦ b^2/(meanWidth b 0 0 t)^2-1) (3/2) 0 := by
  have h := halfOrdExt_derivative.div_const (b*H₀)
  have h' := (((h.pow 2).const_mul (b^2)).sub_const 1)
  have he : (fun t : ℝ ↦ b^2/(meanWidth b 0 0 t)^2-1)=
      (fun t : ℝ ↦ b^2*(halfOrdExt t/(b*H₀))^2-1) := by
    funext t
    unfold meanWidth
    field_simp [hb.ne',H₀_pos.ne',(h_pos t).ne']
    ring
  rw [he]
  convert h' using 1
  norm_num [H₀,halfOrdExt_zero]
  field_simp [hb.ne',show halfMean≠0 from H₀_pos.ne']
  ring

theorem varianceWidth_axis_derivative {b : ℝ} (hb : 0<b) :
    HasDerivAt (fun t : ℝ ↦ b^2/(varianceWidth b 0 t)^2-1) ((2-(3/2)*H₀^2)/C 0) 0 := by
  have hC := C_derivative.continuousAt.eventually (Ioi_mem_nhds C_zero_pos)
  have hEq : (fun t : ℝ ↦ b^2/(varianceWidth b 0 t)^2-1)=ᶠ[𝓝 0]
      (fun t : ℝ ↦ C t/C 0-1) := by
    filter_upwards [hC] with t ht
    unfold varianceWidth
    simp only [mul_zero,zero_pow (by norm_num : (2:ℕ)≠0),zero_sub,neg_zero,zero_mul,zero_add,sub_zero]
    rw [div_pow,sq_sqrt (by positivity [C_zero_pos])]
    field_simp [hb.ne',ht.ne',C_zero_pos.ne']
    ring
  exact ((C_derivative.div_const (C 0)).sub_const 1).congr_of_eventuallyEq hEq

noncomputable def F (b t : ℝ) := b^2*(1-2*t)-(b*H₀)^2/(halfOrdExt t)^2
theorem F_zero (b : ℝ) : F b 0=0 := by
  unfold F
  rw [halfOrdExt_zero]
  change b^2*(1-2*0)-(b*H₀)^2/H₀^2=0
  field_simp [H₀_pos.ne']
  ring

theorem F_derivative (b : ℝ) : HasDerivAt (F b) (-b^2/2) 0 := by
  have h1 := (((hasDerivAt_id (0:ℝ)).const_mul 2).const_sub 1).const_mul (b^2)
  have h2 := (hasDerivAt_const (0:ℝ) ((b*H₀)^2)).div (halfOrdExt_derivative.pow 2)
    (by change (halfOrdExt 0)^2≠0; rw [halfOrdExt_zero]; exact pow_ne_zero _ H₀_pos.ne')
  convert h1.sub h2 using 1
  · rfl
  · simp only [Pi.pow_apply,halfOrdExt_zero,H₀]
    field_simp [show halfMean≠0 from H₀_pos.ne']
    ring

theorem F_negative {b : ℝ} (hb : 0<b) :
    ∃ δ>0,∀ t∈Icc (0:ℝ) δ,F b t≤ -b^2*t/4 := by
  have h := (F_derivative b).tendsto_slope_zero_right
  rw [F_zero] at h
  have he := h.eventually (Iio_mem_nhds (show -b^2/2< -b^2/4 by nlinarith [sq_pos_of_pos hb]))
  obtain ⟨s,hs,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp he
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp hs
  refine ⟨δ/2,half_pos hδ,fun t ht ↦ ?_⟩
  by_cases h0 : t=0
  · simp [h0,F_zero]
  have ht0 : 0<t := lt_of_le_of_ne ht.1 (Ne.symm h0)
  have hmem : t∈s∩Ioi (0:ℝ) := ⟨hball (by rw [mem_ball,Real.dist_eq,sub_zero,abs_of_pos ht0]; linarith [ht.2]),ht0⟩
  have hlt := hsub hmem
  change t⁻¹ • (F b (0+t)-0)< -b^2/4 at hlt
  rw [zero_add] at hlt
  rw [sub_zero,smul_eq_mul,← div_eq_inv_mul] at hlt
  have hh := (div_lt_iff₀ ht0).mp hlt
  linarith

theorem bothHeld_identity {b : ℝ} {q : V}
    (hm : mean q=b*H₀) (hv : variance q=b^2*C 0)
    (ht : q 3<1/2) :
    q 1*q 2=F b (q 3)+((b*H₀-q 0)^2-(b*H₀)^2)*
      (1-2*q 3-(halfOrdExt (q 3)^2)⁻¹) := by
  have hH := h_pos (q 3)
  have hmean : halfOrdExt (q 3)*(q 2-q 1)=b*H₀-q 0 := by unfold mean at hm; linarith
  have hd : (q 2-q 1)^2=(b*H₀-q 0)^2/(halfOrdExt (q 3))^2 := by
    rw [← hmean,mul_pow,mul_div_cancel_left₀ _ (pow_ne_zero _ hH.ne')]
  have hv' : ((q 2-q 1)^2+q 1*q 2)/(1-2*q 3)=b^2*C 0+(b*H₀-q 0)^2 := by
    unfold variance at hv
    have he : (q 2)^2-q 1*q 2+(q 1)^2=(q 2-q 1)^2+q 1*q 2 := by ring
    rw [he] at hv
    have he' : halfOrdExt (q 3)^2*(q 2-q 1)^2=(b*H₀-q 0)^2 := by rw [← mul_pow,hmean]
    linarith
  apply (div_eq_iff (show 1-2*q 3≠0 by linarith)).mp at hv'
  rw [hd,C_zero] at hv'
  unfold F
  ring_nf at hv' ⊢
  linarith

/-- With both moments fixed, inverse df is forced onto the edge rate:
the first-order normal variance discrepancy cannot be canceled by
root-n width variation. -/
theorem bothHeld_shape_bound {b : ℝ} (hb : 0<b) :
    ∃ r>0,∃ K>0,∀ q : V,q∈D→dist q (truth b)<r→
      mean q=b*H₀→variance q=b^2*C 0→q 3≤K*|q 0| := by
  obtain ⟨δ,hδ,hF⟩ := F_negative hb
  let G (t : ℝ) := 1-2*t-(halfOrdExt t^2)⁻¹
  have hG : ContinuousAt G 0 := by
    have hh := halfOrdExt_derivative.continuousAt
    unfold G
    fun_prop (disch := rw [halfOrdExt_zero]; exact pow_ne_zero _ H₀_pos.ne')
  -- apply continuity to the absolute value
  have hGabs : ContinuousAt (fun t ↦ |G t|) 0 := continuous_abs.continuousAt.comp hG
  have hGb := hGabs.eventually (Iio_mem_nhds (show |G 0| < |G 0|+1 by linarith))
  have h (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have h1 := (h 3).continuousAt.eventually (Iio_mem_nhds (show (truth b) 3<min δ (1/2) by simp [truth,hδ]))
  have h2 := ((h 0).abs).continuousAt.eventually (Iio_mem_nhds (show |(truth b) 0|<1 by norm_num [truth]))
  have h3 := (h 2).continuousAt.eventually (Ioi_mem_nhds (show 0<(truth b) 2 from hb))
  have hGabs' : ContinuousAt (fun t : ℝ ↦ |G t|) ((truth b) 3) := hGabs
  have hc' : ContinuousAt (fun q : V ↦ |G (q 3)|) (truth b) := ContinuousAt.comp (f:=fun q : V ↦ q 3) (x:=truth b) hGabs' (h 3).continuousAt
  have h4 := hc'.eventually (Iio_mem_nhds (show |G ((truth b) 3)| < |G 0|+1 by change |G 0| < |G 0|+1; linarith))
  obtain ⟨r,hr,hr'⟩ := Metric.mem_nhds_iff.mp (((h1.and h2).and h3).and h4)
  let K := 4*(2*b*H₀+1)*(|G 0|+1)/b^2
  have hK : 0<K := by unfold K; positivity [H₀_pos]
  refine ⟨r,hr,K,hK,fun q hq hdist hm hv ↦ ?_⟩
  obtain ⟨⟨⟨ht,hd⟩,hR⟩,hg⟩ := hr' hdist
  have ht' : q 3<1/2 := ht.trans_le (min_le_right _ _)
  have hF' := hF (q 3) ⟨hq.2.2.2.1,ht.le.trans (min_le_left _ _)⟩
  have hEq := bothHeld_identity hm hv ht'
  change q 1*q 2=F b (q 3)+((b*H₀-q 0)^2-(b*H₀)^2)*G (q 3) at hEq
  have hbound : |(b*H₀-q 0)^2-(b*H₀)^2|≤(2*b*H₀+1)*|q 0| := by
    rw [show (b*H₀-q 0)^2-(b*H₀)^2=q 0*(q 0-2*b*H₀) by ring,abs_mul]
    have h := abs_sub_le (q 0) 0 (2*b*H₀)
    simp only [sub_zero,zero_sub,abs_neg,abs_of_nonneg (show 0≤2*b*H₀ by positivity [H₀_pos])] at h
    have hh := mul_le_mul_of_nonneg_left (show |q 0-2*b*H₀|≤2*b*H₀+1 by linarith) (abs_nonneg (q 0))
    simpa [mul_comm] using hh
  have hp : ((b*H₀-q 0)^2-(b*H₀)^2)*G (q 3)≤(2*b*H₀+1)*|q 0| *(|G 0|+1) := by
    apply (le_abs_self _).trans
    rw [abs_mul]
    exact mul_le_mul hbound hg.le (abs_nonneg _) (by positivity [H₀_pos])
  have hn : 0≤q 1*q 2 := mul_nonneg hq.1 hq.2.1
  unfold K
  rw [div_mul_eq_mul_div]
  apply (le_div_iff₀ (sq_pos_of_pos hb)).mpr
  nlinarith only [hEq,hF',hp,hn]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def bothHeldFit {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) : Prop :=
  fit s n ω q ∧ mean q=b*H₀ ∧ variance q=b^2*C 0

theorem bothHeld_shape_rate {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬bothHeldFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω) 3) := by
  have hf' : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦
        measure_mono (fun ω h hgood ↦ h hgood.1))
  have hc := likelihood_consistent hb s m hf'
  have ht := HalfStudentNormalHeldRate.competitive_joint_rate hb s m hf'
  obtain ⟨r,hr,K,hK,hbound⟩ := bothHeld_shape_bound hb
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have hloc := hc r hr
  have hsum := hloc.add hf
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hBt⟩ := ht e he
  refine ⟨K*B,mul_nonneg hK.le hB,?_⟩
  filter_upwards [hBt,hsum.eventually (Iio_mem_nhds (show 0+0<e by simpa using he))] with n hn hsmall
  let F := {ω | ¬bothHeldFit s n ω (m.estimate n ω)}
  let A := {ω | r≤dist (m.estimate n ω) (truth b)}
  let T := {ω | B<‖HalfStudentNormalMLE.fitVector b m n ω‖}
  have hs : {ω | K*B<‖(n:ℝ)*(m.estimate n ω) 3‖}⊆(A∪F)∪T := by
    intro ω hω
    by_contra! hbad
    simp only [mem_union,not_or,A,F,T,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨ha,hfit⟩,ht'⟩ := hbad
    let q := m.estimate n ω
    have hshape := hbound q hfit.1.1 (not_le.mp ha) hfit.2.1 hfit.2.2
    have hnorm := not_lt.mp ht'
    change ‖(((n:ℝ)*q 0,(n:ℝ)*q 1),(sqrt n*uCoord b q,sqrt n*q 3))‖≤B at hnorm
    simp only [Prod.norm_def,max_le_iff,Real.norm_eq_abs] at hnorm
    have h1 := mul_le_mul_of_nonneg_left hshape (Nat.cast_nonneg (α:=ℝ) n)
    have h2 := mul_le_mul_of_nonneg_left hnorm.1.1 hK.le
    rw [abs_mul,abs_of_nonneg (Nat.cast_nonneg n)] at h2
    have h3 : (n:ℝ)*q 3≤K*B := by linarith only [h1,h2]
    change K*B<‖(n:ℝ)*q 3‖ at hω
    rw [Real.norm_of_nonneg (mul_nonneg (Nat.cast_nonneg n) hfit.1.1.2.2.2.1)] at hω
    exact not_lt_of_ge h3 hω
  have hsum' : P A+P F<e := hsmall
  have htail : P T<e := hn
  exact ((measure_mono hs).trans ((measure_union_le _ _).trans
    (add_le_add_left (measure_union_le _ _) _))).trans_lt
      ((ENNReal.add_lt_add hsum' htail).trans_le (by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _))
end Sample

#print axioms bothHeld_shape_rate
#print axioms bothHeld_shape_bound
#print axioms F_derivative
#print axioms meanWidth_axis_derivative
#print axioms varianceWidth_axis_derivative
#print axioms varianceWidth_exact
end Asymptotics.HalfStudentNormalHeldGeometry
end
