module
public import Asymptotics.Families.HalfNormalMLE
public import Asymptotics.Families.Twopiece2HalfJoint
public import Asymptotics.Families.TwoPieceStudentConfine
public import Asymptotics.Families.TwoPieceStudentNormalEnvelope
public import Asymptotics.Face.StudentTUnconditional
import all Asymptotics.Face.StudentTClosure

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfStudentNormalConfine
open TwoPieceStudentRegular (V S kernel chartLog chartDomain sideParam sideLog sideDensity_eq)
open SgedHalfFaceExperiment

/-- Physical mode, left and right ordinary widths, inverse degrees
of freedom. Both zero-width faces and the df-two closure are retained. -/
def D : Set V := {q | 0≤q 1 ∧ 0≤q 2 ∧ 0<q 1+q 2 ∧ q 3∈Icc (0:ℝ) (1/2)}
noncomputable def truth (b : ℝ) : V := WithLp.toLp 2 ![0,0,b,0]
noncomputable def project (q : V) : S := WithLp.toLp 2 ![q 0,log (q 1+q 2),0]

theorem truth_mem {b : ℝ} (hb : 0<b) : truth b∈D := by
  simp [truth,D,hb.le,hb]

theorem interior_subset : chartDomain⊆D := by
  intro q hq
  exact ⟨hq.1.le,hq.2.1.le,add_pos hq.1 hq.2.1,hq.2.2⟩

noncomputable def side (x : ℝ) (q : V) (i : Fin 4) : ℝ :=
  if q i=0 then 0 else 2/(q 1+q 2)*kernel (q 3) ((x-q 0)/q i)

/-- The value at the join is assigned on the nonvanishing side. -/
noncomputable def density (x : ℝ) (q : V) :=
  if x<q 0 then side x q 1 else if q 0<x then side x q 2 else
    2/(q 1+q 2)*kernel (q 3) 0

theorem density_nonneg {q : V} (hq : q∈D) (x : ℝ) : 0≤density x q := by
  unfold density side TwoPieceStudentRegular.kernel StudentCommon.density
  split <;> (try split) <;> (try split) <;> positivity [hq.2.2.1]

theorem density_interior {q : V} (hq : q∈chartDomain) (x : ℝ) :
    density x q=TwoPieceStudentRegular.chartDensity x q := by
  unfold density TwoPieceStudentRegular.chartDensity chartLog
  by_cases hx : x<q 0
  · rw [ite_eq_left hx,ite_eq_left hx,side,ite_eq_right hq.1.ne',sideDensity_eq hq 1 (Or.inl rfl)]
  · rw [ite_eq_right hx,ite_eq_right hx,sideDensity_eq hq 2 (Or.inr rfl)]
    by_cases h : q 0<x
    · simp [h,side,hq.2.1.ne']
    · have he : x=q 0 := le_antisymm (not_lt.mp h) (not_lt.mp hx)
      simp [h,he]

theorem density_measurable (q : V) : Measurable (fun x ↦ density x q) := by
  have hk : Measurable (kernel (q 3)) := by
    unfold TwoPieceStudentRegular.kernel StudentCommon.density Face.StudentT.logDensity
    fun_prop
  have hs (i : Fin 4) : Measurable (fun x ↦ side x q i) := by
    unfold side
    split
    · exact measurable_const
    · exact (hk.comp ((measurable_id.sub_const _).div_const _)).const_mul _
  unfold density
  exact (hs 1).ite measurableSet_Iio ((hs 2).ite measurableSet_Ioi measurable_const)

theorem kernel_bound :
    ∃ C>0,∀ t∈Icc (0:ℝ) 1,∀ z : ℝ,kernel t z≤C/(1+z^2/2) := by
  obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
  refine ⟨exp B,exp_pos _,fun t ht z ↦ ?_⟩
  let p : S := WithLp.toLp 2 ![0,0,t]
  have h := hB z p (show p∈Face.StudentT.domain from ht)
  change Face.StudentT.logDensity z p≤B-0-StudentSmallDf.tailPenalty z p at h
  unfold TwoPieceStudentRegular.kernel StudentCommon.density
  change exp (Face.StudentT.logDensity z p)≤_
  apply (exp_le_exp.mpr h).trans
  simp [StudentSmallDf.tailPenalty,p,exp_sub,exp_log (show 0<1+z^2/2 by positivity)]

theorem density_upper {C : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z : ℝ,kernel t z≤C/(1+z^2/2))
    {q : V} (hq : q∈D) (x : ℝ) :
    density x q≤(2*C/(q 1+q 2))/(1+((x-q 0)/(q 1+q 2))^2/2) := by
  have hT := hq.2.2.1
  have ht : q 3∈Icc (0:ℝ) 1 := ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩
  have hpos : 0≤(2*C/(q 1+q 2))/(1+((x-q 0)/(q 1+q 2))^2/2) := by positivity
  have hs (i : Fin 4) (hi : i=1 ∨ i=2) : side x q i≤(2*C/(q 1+q 2))/(1+((x-q 0)/(q 1+q 2))^2/2) := by
    unfold side
    by_cases hz : q i=0
    · rw [ite_eq_left hz]
      exact hpos
    rw [ite_eq_right hz]
    have hwi : 0<q i := lt_of_le_of_ne (by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1) (Ne.symm hz)
    have hle : q i≤q 1+q 2 := by rcases hi with rfl|rfl; linarith [hq.2.1]; linarith [hq.1]
    have hsq : ((x-q 0)/(q 1+q 2))^2≤((x-q 0)/q i)^2 := by
      rw [div_pow,div_pow]
      exact div_le_div_of_nonneg_left (sq_nonneg _) (by positivity) (pow_le_pow_left₀ hwi.le hle 2)
    calc
      _ ≤ 2/(q 1+q 2)*(C/(1+((x-q 0)/q i)^2/2)) :=
        mul_le_mul_of_nonneg_left (hK _ ht _) (by positivity)
      _ ≤ 2/(q 1+q 2)*(C/(1+((x-q 0)/(q 1+q 2))^2/2)) := by
        gcongr
      _ = _ := by ring
  unfold density
  split
  · exact hs 1 (Or.inl rfl)
  split
  · exact hs 2 (Or.inr rfl)
  have he : x=q 0 := by linarith
  rw [he,sub_self,zero_div,zero_pow (by norm_num),zero_div,add_zero,div_one]
  have h := hK _ ht 0
  norm_num at h
  calc
    _ ≤ 2/(q 1+q 2)*C := mul_le_mul_of_nonneg_left h (by positivity)
    _ = _ := by ring

theorem kernel_pos (t z : ℝ) : 0<kernel t z := exp_pos _

theorem kernel_eq {t : ℝ} (ht : t∈Icc (0:ℝ) 1) (z : ℝ) :
    kernel t z=SkewStudentNormalCDF.kernelExt t z := by
  have h := Twopiece2HalfJoint.halfStudentDensity_eq (b:=1) ht z
  simpa [Twopiece2HalfJoint.halfStudentDensity] using h

theorem kernel_normal (z : ℝ) :
    kernel 0 z=exp (-log (2*π)/2-z^2/2) := by
  unfold TwoPieceStudentRegular.kernel StudentCommon.density Face.StudentT.logDensity
  simp <;> ring

theorem truth_density {b : ℝ} (hb : 0<b) {x : ℝ} (hx : 0<x) :
    density x (truth b)=halfDensity 2 (sqrt 2*b) x := by
  unfold density truth side
  simp [hx,not_lt_of_ge hx.le,hb.ne',kernel_normal,halfDensity,peak,Real.rpow_two]
  rw [show (1+(2:ℝ)⁻¹)=3/2 by norm_num,show (3/2:ℝ)=1/2+1 by norm_num,
    Gamma_add_one (by norm_num),Gamma_one_half_eq,exp_sub,show -log (2*π)/2=-(log (2*π)/2) by ring,exp_neg,← log_sqrt (by positivity : 0≤2*π),
    exp_log (sqrt_pos.mpr (by positivity))]
  have h2 : sqrt (2:ℝ)^2=2 := sq_sqrt (by norm_num)
  have hπ : 0<sqrt π := sqrt_pos.mpr pi_pos
  rw [sqrt_mul (by norm_num : 0≤(2:ℝ))]
  rw [show (x/(sqrt 2*b))^2=(x/b)^2/2 by field_simp; nlinarith]
  field_simp
  rw [← exp_add]; simp <;> ring

theorem integral_density {q : V} (hq : q∈D) : (∫ x,density x q)=1 := by
  let f (x : ℝ) := if x<0 then (if q 1=0 then 0 else kernel (q 3) (x/q 1)) else
    (if q 2=0 then 0 else kernel (q 3) (x/q 2))
  have he : (fun x ↦ density x q)=ᵐ[volume] fun x ↦ 2/(q 1+q 2)*f (x-q 0) := by
    filter_upwards [show ∀ᵐ x ∂(volume : Measure ℝ), x≠q 0 by rw [ae_iff]; simp] with x hx
    rcases lt_or_gt_of_ne hx with h|h
    · simp [density,side,f,h,sub_neg.mpr h]
    · simp [density,side,f,h,not_lt_of_ge h.le,not_lt_of_ge (sub_nonneg.mpr h.le)]
  rw [integral_congr_ae he,integral_const_mul,integral_sub_right_eq_self f (q 0)]
  have hhalf (b : ℝ) (hb : 0<b) : (∫ x in Ioi (0:ℝ), kernel (q 3) (x/b))=b/2 := by
    simp_rw [div_eq_mul_inv]
    rw [integral_comp_mul_right_Ioi _ _ (inv_pos.mpr hb),zero_mul,inv_inv,smul_eq_mul,
      TwoPieceStudentRegular.kernel_half hq.2.2.2.1]
    ring
  have hL : (∫ x in Iio (0:ℝ), f x)=q 1/2 := by
    rw [setIntegral_congr_fun measurableSet_Iio (fun x hx ↦ by unfold f; rw [ite_eq_left (show x<0 from hx)])]
    by_cases hz : q 1=0
    · simp [hz]
    simp only [hz,ite_false]
    rw [← integral_Iic_eq_integral_Iio,← hhalf (q 1) (lt_of_le_of_ne hq.1 (Ne.symm hz))]
    have h := integral_comp_neg_Ioi 0 (fun x : ℝ ↦ kernel (q 3) (x/q 1))
    simpa [neg_div,TwoPieceStudentRegular.kernel_even] using h.symm
  have hR : (∫ x in Ioi (0:ℝ), f x)=q 2/2 := by
    rw [setIntegral_congr_fun measurableSet_Ioi (fun x hx ↦ by unfold f; rw [ite_eq_right (not_lt_of_ge hx.le)])]
    by_cases hz : q 2=0
    · simp [hz]
    simp only [hz,ite_false]
    exact hhalf (q 2) (lt_of_le_of_ne hq.2.1 (Ne.symm hz))
  have hiL : IntegrableOn f (Iio 0) := by
    by_cases hz : q 1=0
    · apply (integrable_zero _ _ _).congr
      filter_upwards [ae_restrict_mem measurableSet_Iio] with x hx
      simp [f,show x<0 from hx,hz]
    · exact Integrable.of_integral_ne_zero (by rw [hL]; exact div_ne_zero hz two_ne_zero)
  have hiR : IntegrableOn f (Ioi 0) := by
    by_cases hz : q 2=0
    · apply (integrable_zero _ _ _).congr
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
      simp [f,not_lt_of_ge hx.le,hz]
    · exact Integrable.of_integral_ne_zero (by rw [hR]; exact div_ne_zero hz two_ne_zero)
  have hiR' : IntegrableOn f (Ici 0) := (integrableOn_Ici_iff_integrableOn_Ioi).2 hiR
  have hi : Integrable f := by
    rw [← integrableOn_univ,← union_compl_self (Iio (0:ℝ)),integrableOn_union,compl_Iio]
    exact ⟨hiL,hiR'⟩
  rw [← integral_add_compl measurableSet_Iio hi,compl_Iio,integral_Ici_eq_integral_Ioi,hL,hR]
  field_simp [hq.2.2.1.ne'] <;> ring

theorem density_integrable {q : V} (hq : q∈D) : Integrable (fun x ↦ density x q) :=
  Integrable.of_integral_ne_zero ((integral_density hq).trans_ne one_ne_zero)

theorem dens_cont {q : V} (hq : q∈D) {x : ℝ} (hx : x≠q 0) :
    ContinuousWithinAt (density x) D q := by
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hT := hq.2.2.1
  have hTs : Tendsto (fun p : V ↦ (2:ℝ)/(p 1+p 2)) (𝓝[D] q) (𝓝 (2/(q 1+q 2))) :=
    ((continuousAt_const.div ((hc 1).add (hc 2)).continuousAt hT.ne').continuousWithinAt)
  have hside (i : Fin 4) (hi : i=1 ∨ i=2) : ContinuousWithinAt (fun p ↦ side x p i) D q := by
    have hwi (p : V) (hp : p∈D) : 0≤p i := by rcases hi with rfl|rfl; exact hp.1; exact hp.2.1
    have hdel := (continuousWithinAt_const.sub (hc 0).continuousWithinAt :
      ContinuousWithinAt (fun p : V ↦ x-p 0) D q)
    by_cases hz : q i=0
    · obtain ⟨C,hC,hK⟩ := kernel_bound
      let U (p : V) := 2/(p 1+p 2)*(2*C*(p i)^2/(x-p 0)^2)
      have hU : Tendsto U (𝓝[D] q) (𝓝 0) := by
        have h := hTs.mul (((((hc i).continuousWithinAt.pow 2).const_mul (2*C)).div
          (hdel.pow 2) (pow_ne_zero _ (sub_ne_zero.mpr hx)))).tendsto
        simpa [U,hz] using h
      have h0 : side x q i=0 := by simp [side,hz]
      rw [ContinuousWithinAt,h0]
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hU
      · filter_upwards [self_mem_nhdsWithin] with p hp
        unfold side
        split <;> positivity [hp.2.2.1,kernel_pos (p 3) ((x-p 0)/p i)]
      · filter_upwards [self_mem_nhdsWithin,hdel.tendsto.eventually (isOpen_ne.mem_nhds (sub_ne_zero.mpr hx))] with p hp hp0
        unfold side U
        by_cases hpw : p i=0
        · rw [ite_eq_left hpw]
          positivity [hp.2.2.1]
        rw [ite_eq_right hpw]
        apply mul_le_mul_of_nonneg_left _ (by positivity [hp.2.2.1])
        have ht : p 3∈Icc (0:ℝ) 1 := ⟨hp.2.2.2.1,hp.2.2.2.2.trans (by norm_num)⟩
        apply (hK _ ht _).trans
        have hpw' : 0<p i := lt_of_le_of_ne (hwi p hp) (Ne.symm hpw)
        have hpos : 0<((x-p 0)/p i)^2/2 := div_pos (sq_pos_of_ne_zero (div_ne_zero hp0 hpw)) two_pos
        calc
          _ ≤ C/(((x-p 0)/p i)^2/2) := div_le_div_of_nonneg_left hC.le hpos (by linarith)
          _ = _ := by field_simp <;> ring
    · have hs : ContinuousWithinAt (fun p : V ↦ (p 3,(x-p 0)/p i)) D q :=
        (hc 3).continuousWithinAt.prodMk (hdel.div (hc i).continuousWithinAt hz)
      have hdom (p : V) (hp : p∈D) : (p 3,(x-p 0)/p i)∈SkewStudentNormalCDF.kernelDomain :=
        ⟨by linarith [hp.2.2.2.1],by nlinarith [mul_nonneg hp.2.2.2.1 (sq_nonneg ((x-p 0)/p i))]⟩
      have hk := (SkewStudentNormalCDF.kernel_continuousOn _ (hdom q hq)).comp (f:=fun p : V ↦ (p 3,(x-p 0)/p i)) hs hdom
      have h := hTs.mul hk.tendsto
      have he : side x q i=2/(q 1+q 2)*SkewStudentNormalCDF.kernelExt (q 3) ((x-q 0)/q i) := by
        simp [side,hz,kernel_eq ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩]
      rw [ContinuousWithinAt,he]
      apply h.congr'
      filter_upwards [self_mem_nhdsWithin,(hc i).continuousWithinAt.tendsto.eventually (isOpen_ne.mem_nhds hz)] with p hp hpw
      simp [side,hpw,kernel_eq ⟨hp.2.2.2.1,hp.2.2.2.2.trans (by norm_num)⟩]
  rcases lt_or_gt_of_ne hx with h|h
  · have he : ∀ᶠ p in 𝓝[D] q, density x p=side x p 1 := by
      filter_upwards [(hc 0).continuousWithinAt.tendsto.eventually (Ioi_mem_nhds h)] with p hp
      exact ite_eq_left hp
    exact (hside 1 (Or.inl rfl)).congr_of_eventuallyEq he (ite_eq_left h)
  · have he : ∀ᶠ p in 𝓝[D] q, density x p=side x p 2 := by
      filter_upwards [(hc 0).continuousWithinAt.tendsto.eventually (Iio_mem_nhds h)] with p hp
      simp [density,hp,not_lt_of_ge hp.le]
    exact (hside 2 (Or.inr rfl)).congr_of_eventuallyEq he (by simp [density,h,not_lt_of_ge h.le])

noncomputable def Q (b : ℝ) := halfLaw 2 (sqrt 2*b)
noncomputable def H (b : ℝ) := halfDensity 2 (sqrt 2*b)
noncomputable def rootRatio (b x : ℝ) (q : V) := sqrt (density x q/H b x)

theorem truth_log {b x : ℝ} (hb : 0<b) (hx : 0<x) :
    log (density x (truth b))=log (H b 0)-(x/b)^2/2 := by
  rw [truth_density hb hx,show H b 0=peak 2 (sqrt 2*b) by simp [H,halfDensity]]
  unfold halfDensity peak
  rw [log_mul (inv_ne_zero (mul_ne_zero (by positivity : sqrt 2*b≠0)
    (Gamma_pos_of_pos (by norm_num : (0:ℝ)<1+1/2)).ne')) (exp_pos _).ne',log_exp,Real.rpow_two]
  have he : (x/(sqrt 2*b))^2=(x/b)^2/2 := by
    field_simp
    nlinarith [sq_sqrt (by norm_num : 0≤(2:ℝ))]
  rw [he]
  rfl

theorem interval_bound {b : ℝ} (hb : 0<b) (m d : ℝ) (hd : 0<d) :
    (Q b (Icc (m-2*d) (m+2*d))).toReal≤peak 2 (sqrt 2*b)*(4*d) := by
  let S := Icc (m-2*d) (m+2*d)
  let C := peak 2 (sqrt 2*b)
  have hC : 0<C := by unfold C peak; positivity [Gamma_pos_of_pos (by norm_num : (0:ℝ)<1+1/2)]
  have he : ∀ x : ℝ, H b x≤C := by
    intro x
    unfold H halfDensity C
    apply mul_le_of_le_one_right hC.le
    rw [Real.rpow_two]
    exact exp_le_one_iff.mpr (neg_nonpos.mpr (sq_nonneg _))
  have hm : MeasurableSet S := measurableSet_Icc
  have hh : Q b S≤ENNReal.ofReal C*volume S := by
    unfold Q halfLaw
    rw [withDensity_apply _ hm]
    calc
      _ ≤ ∫⁻ _ in S, ENNReal.ofReal C ∂(volume : Measure ℝ).restrict (Ioi 0) :=
        lintegral_mono (fun x ↦ ENNReal.ofReal_le_ofReal (he x))
      _ ≤ ∫⁻ _ in S,ENNReal.ofReal C ∂(volume : Measure ℝ) :=
        lintegral_mono' (Measure.restrict_mono_measure (s:=S) (Measure.restrict_le_self (μ:=(volume : Measure ℝ)) (s:=Ioi 0))) le_rfl
      _ = _ := by simp [hm]
  have hv : volume S=ENNReal.ofReal (4*d) := by
    simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring]
  rw [hv,← ENNReal.ofReal_mul hC.le] at hh
  exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top hh).trans_eq (ENNReal.toReal_ofReal (by positivity))

/-- The auxiliary real-valued log likelihood agrees with the true log
on positive-density observations; at forbidden observations use an
upper-envelope value. The caller still compares actual products,
so a forbidden observation cannot win. -/
noncomputable def ell (C x : ℝ) (q : V) :=
  if density x q=0 then log (2*C)- (project q) 1-StudentSmallDf.tailPenalty x (project q)
  else log (density x q)

theorem ell_upper {C : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z : ℝ,kernel t z≤C/(1+z^2/2))
    {q : V} (hq : q∈D) (x : ℝ) :
    ell C x q≤log (2*C)-(project q) 1-StudentSmallDf.tailPenalty x (project q) := by
  unfold ell
  split
  · rfl
  rename_i hn
  have h := log_le_log (lt_of_le_of_ne (density_nonneg hq x) (Ne.symm hn)) (density_upper hC hK hq x)
  have hT := hq.2.2.1
  change _≤log (2*C)-log (q 1+q 2)-log (1+((x-q 0)*exp (-log (q 1+q 2)))^2/2)
  rw [exp_neg,exp_log hT,← div_eq_mul_inv,← log_div (by positivity : 2*C≠0) hT.ne',
    ← log_div (by positivity : 2*C/(q 1+q 2)≠0) (by positivity : 1+((x-q 0)/(q 1+q 2))^2/2≠0)]
  exact h

theorem ell_measurable (C : ℝ) (q : V) : Measurable (fun x ↦ ell C x q) := by
  unfold ell
  apply Measurable.ite
  · exact measurableSet_eq_fun (density_measurable q) measurable_const
  · unfold StudentSmallDf.tailPenalty; fun_prop
  · exact (density_measurable q).log

theorem H_pos {b : ℝ} (hb : 0<b) (x : ℝ) : 0<H b x :=
  HalfHeldGlobalConfine.half_pos (by norm_num) (by positivity) x

theorem restrict_ac {b : ℝ} (hb : 0<b) : (volume.restrict (Ioi (0:ℝ))) ≪ Q b := by
  unfold Q halfLaw
  apply withDensity_absolutelyContinuous'
  · exact (halfDensity_measurable _ _).ennreal_ofReal.aemeasurable
  · exact ae_of_all _ fun x ↦ (ne_of_gt (ENNReal.ofReal_pos.mpr (H_pos hb x)))

theorem side_right_log_deriv {q : V} (hq : q∈D) (hr : 0<q 2) (x : ℝ) :
    HasDerivAt (fun y ↦ sideLog 2 y q) (-(1+q 3)*(x-q 0)/((q 2)^2+q 3*(x-q 0)^2)) x := by
  have ht : sideParam 2 q∈Face.StudentT.domain := ⟨hq.2.2.2.1,hq.2.2.2.2.trans (by norm_num)⟩
  have h := (Face.StudentT.observationScore_deriv x ht).add_const (log (2*q 2/(q 1+q 2)))
  refine h.congr_deriv ?_
  unfold Face.StudentT.observationScore
  change -(1+q 3)*(x-q 0)*exp (-log (q 2))^2/(1+q 3*((x-q 0)*exp (-log (q 2)))^2)=_
  rw [exp_neg,exp_log hr]
  have hD : 0<(q 2)^2+q 3*(x-q 0)^2 := by positivity [hq.2.2.2.1]
  have hE : 0<1+q 3*((x-q 0)*(q 2)⁻¹)^2 := by positivity [hq.2.2.2.1]
  field_simp [hr.ne',hD.ne',hE.ne'] <;> ring

theorem density_right_eq {q : V} (hq : q∈D) {x : ℝ} (hx : q 0<x) (hr : 0<q 2) :
    density x q=exp (sideLog 2 x q) := by
  unfold density side
  rw [ite_eq_right (not_lt_of_ge hx.le),ite_eq_left hx,ite_eq_right hr.ne']
  let p : V := WithLp.toLp 2 ![q 0,1,q 2,q 3]
  have hp : p∈chartDomain := ⟨one_pos,hr,hq.2.2.2⟩
  have h := sideDensity_eq hp 2 (Or.inr rfl) x
  have he : sideLog 2 x q=sideLog 2 x p+log ((1+q 2)/(q 1+q 2)) := by
    unfold sideLog sideParam
    change Face.StudentT.logDensity x (WithLp.toLp 2 ![q 0,log (q 2),q 3])+log (2*q 2/(q 1+q 2))=
      Face.StudentT.logDensity x (WithLp.toLp 2 ![q 0,log (q 2),q 3])+log (2*q 2/(1+q 2))+log ((1+q 2)/(q 1+q 2))
    rw [add_assoc,← log_mul (by positivity) (by positivity [hq.2.2.1])]
    congr 2
    field_simp
  rw [he,exp_add,h,exp_log (by positivity [hq.2.2.1])]
  change _=2/(1+q 2)*kernel (q 3) ((x-q 0)/q 2)*((1+q 2)/(q 1+q 2))
  field_simp [hq.2.2.1.ne']

theorem identifiable {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D)
    (he : (fun x ↦ density x q)=ᵐ[Q b] H b) : q=truth b := by
  let A := max 0 (q 0)
  have hA : ∀ x∈Ioi A,0<x ∧ q 0<x := fun x hx ↦
    ⟨(le_max_left _ _).trans_lt hx,(le_max_right _ _).trans_lt hx⟩
  have hae : (fun x ↦ density x q)=ᵐ[volume.restrict (Ioi A)] H b := by
    apply Measure.AbsolutelyContinuous.ae_eq _ he
    exact (Measure.restrict_mono (fun x hx ↦ (hA x hx).1) le_rfl).absolutelyContinuous.trans (restrict_ac hb)
  have hr : 0<q 2 := by
    by_contra! hn
    have hz : q 2=0 := le_antisymm hn hq.2.1
    have hfalse : ∀ᵐ x ∂volume.restrict (Ioi A),False := by
      filter_upwards [hae,ae_restrict_mem measurableSet_Ioi] with x hx hxA
      have hx' := (hA x hxA).2
      rw [density,ite_eq_right (not_lt_of_ge hx'.le),ite_eq_left hx',side,ite_eq_left hz] at hx
      exact (H_pos hb x).ne' hx.symm
    have hh : (volume : Measure ℝ) (Ioi A)=0 := by
      have hh := ae_iff.mp hfalse
      simpa only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ] using hh
    exact (by simp : (volume : Measure ℝ) (Ioi A)≠0) hh
  have hc : ContinuousOn (fun x ↦ density x q) (Ioi A) := by
    apply ContinuousOn.congr (f:=fun x ↦ exp (sideLog 2 x q)) _ (fun x hx ↦ density_right_eq hq (hA x hx).2 hr)
    exact (continuous_iff_continuousAt.mpr fun x ↦ (side_right_log_deriv hq hr x).continuousAt).rexp.continuousOn
  have hH : ContinuousOn (H b) (Ioi A) := by
    unfold H halfDensity
    simp only [Real.rpow_two]
    fun_prop
  have hall := Measure.eqOn_open_of_ae_eq hae isOpen_Ioi hc hH
  have eqLog (x : ℝ) (hx : A<x) : sideLog 2 x q=log (H b 0)-(x/b)^2/2 := by
    have hh : density x q=H b x := hall hx
    rw [density_right_eq hq (hA x hx).2 hr] at hh
    have hp := congrArg log hh
    rw [log_exp] at hp
    rw [← truth_log hb (hA x hx).1,truth_density hb (hA x hx).1]
    exact hp
  have hpoly (x : ℝ) (hx : A<x) :
      (1+q 3)*(x-q 0)*b^2=x*((q 2)^2+q 3*(x-q 0)^2) := by
    have hd := side_right_log_deriv hq hr x
    have hd' : HasDerivAt (fun y : ℝ ↦ log (H b 0)-(y/b)^2/2) (-x/b^2) x := by
      convert (hasDerivAt_const x (log (H b 0))).sub (((hasDerivAt_id x).div_const b).pow 2 |>.div_const 2) using 1
      · rfl
      · norm_num [id_eq]; field_simp
    have hevent : (fun y ↦ log (H b 0)-(y/b)^2/2)=ᶠ[𝓝 x] fun y ↦ sideLog 2 y q := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      exact (eqLog y hy).symm
    have hh := hd.unique (hd'.congr_of_eventuallyEq (hevent.mono fun _ h ↦ h.symm))
    have hden : 0<(q 2)^2+q 3*(x-q 0)^2 := by positivity [hq.2.2.2.1]
    have heq := (div_eq_div_iff hden.ne' (pow_ne_zero _ hb.ne')).mp hh
    linear_combination -heq
  have h1 := hpoly (A+1) (by linarith)
  have h2 := hpoly (A+2) (by linarith)
  have h3 := hpoly (A+3) (by linarith)
  have h4 := hpoly (A+4) (by linarith)
  have ht : q 3=0 := by linear_combination (h1-3*h2+3*h3-h4)/6
  rw [ht] at h1 h2
  have hsq : (q 2)^2=b^2 := by linear_combination h1-h2
  have hright : q 2=b := by nlinarith
  have hloc : q 0=0 := by
    rw [hsq] at h1
    have hh : q 0*b^2=0 := by linear_combination -h1
    exact (mul_eq_zero.mp hh).resolve_right (pow_ne_zero _ hb.ne')
  have hleft : q 1=0 := by
    have h : density (A+1) q=H b (A+1) := hall (show A+1∈Ioi A from by simp)
    have hx : 0<A+1 := by dsimp [A]; linarith [le_max_left 0 (q 0)]
    change density (A+1) q=halfDensity 2 (sqrt 2*b) (A+1) at h
    rw [← truth_density hb hx] at h
    unfold density side truth at h
    simp [hloc,ht,hright,hx,not_lt_of_ge hx.le,hb.ne'] at h
    have hp : 0<kernel 0 ((A+1)/b) := kernel_pos _ _
    have ht' := hq.2.2.1
    rw [hright] at ht'
    field_simp [hb.ne',ht'.ne'] at h
    have hh := h.resolve_right hp.ne'
    linarith
  ext i
  fin_cases i <;> assumption

theorem ratio_measurable (b : ℝ) (q : V) : Measurable (fun x ↦ rootRatio b x q) :=
  ((density_measurable q).div (halfDensity_measurable _ _)).sqrt

theorem ratio_sq_integrable {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ (rootRatio b x q)^2) (Q b) := by
  have hb' : 0<sqrt 2*b := by positivity
  unfold Q halfLaw
  rw [integrable_withDensity_iff_integrable_smul' (halfDensity_measurable _ _).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (density_integrable hq).integrableOn.congr
  exact ae_of_all _ fun x ↦ by
    change density x q=(ENNReal.ofReal (H b x)).toReal • (rootRatio b x q)^2
    rw [ENNReal.toReal_ofReal (H_pos hb x).le,smul_eq_mul,rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb x).le)]
    change density x q=H b x*(density x q/H b x)
    field_simp [(H_pos hb x).ne']

theorem ratio_sq_mean {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) :
    (∫ x,(rootRatio b x q)^2 ∂Q b)≤1 := by
  unfold Q
  rw [integral_half (by norm_num) (show 0<sqrt 2*b by positivity)]
  have he (x : ℝ) : halfDensity 2 (sqrt 2*b) x*(rootRatio b x q)^2=density x q := by
    rw [rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb x).le)]
    change H b x*(density x q/H b x)=density x q
    field_simp [(H_pos hb x).ne']
  simp_rw [he]
  rw [← integral_density hq]
  exact setIntegral_le_integral (density_integrable hq) (ae_of_all _ (density_nonneg hq))

theorem ratio_integrable {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ rootRatio b x q) (Q b) := by
  let _ : IsProbabilityMeasure (Q b) := half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  apply ((integrable_const (1:ℝ)).add (ratio_sq_integrable hb hq)).mono' (ratio_measurable b q).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤rootRatio b x q from sqrt_nonneg _)]
  change rootRatio b x q≤1+(rootRatio b x q)^2
  nlinarith [sq_nonneg (rootRatio b x q-1)]

theorem ratio_strict {b : ℝ} (hb : 0<b) {q : V} (hq : q∈D) (hne : q≠truth b) :
    (∫ x,rootRatio b x q ∂Q b)<1 := by
  let _ : IsProbabilityMeasure (Q b) := half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  let r := fun x ↦ rootRatio b x q
  have hi := ratio_integrable hb hq
  have hi2 := ratio_sq_integrable hb hq
  have hs : Integrable (fun x ↦ (r x-1)^2) (Q b) := by
    apply ((hi2.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))).congr
    exact ae_of_all _ fun x ↦ by change r x^2-2*r x+1=(r x-1)^2; ring
  have he : (∫ x,(r x-1)^2 ∂Q b)=(∫ x,r x^2 ∂Q b)-2*(∫ x,r x ∂Q b)+1 := by
    have hh (x : ℝ) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [hh]
    have h := integral_add (hi2.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x,r x^2-2*r x+1 ∂Q b)=(∫ x,r x^2-2*r x ∂Q b)+∫ x, (1:ℝ) ∂Q b at h
    rw [h]
    have h' := integral_sub hi2 (hi.const_mul 2)
    change (∫ x,r x^2-2*r x ∂Q b)=(∫ x,r x^2 ∂Q b)-∫ x,2*r x ∂Q b at h'
    rw [h',integral_const_mul,integral_const]
    simp
  by_contra! h
  have hp : 0≤∫ x,(r x-1)^2 ∂Q b := integral_nonneg fun x ↦ sq_nonneg _
  have hh : (∫ x,(r x-1)^2 ∂Q b)=0 := by
    have h2 := ratio_sq_mean hb hq
    change 1≤∫ x,r x ∂Q b at h
    change (∫ x,r x^2 ∂Q b)≤1 at h2
    linarith
  have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg (r x-1)) hs).mp hh
  apply hne (identifiable hb hq ?_)
  filter_upwards [hae] with x hx
  have h0 : r x=1 := by have := sq_eq_zero_iff.mp hx; linarith
  have hsq : r x^2=density x q/H b x := sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb x).le)
  rw [h0,one_pow] at hsq
  exact (div_eq_iff (H_pos hb x).ne').mp hsq.symm |>.trans (one_mul _)

noncomputable def inflate (q : V) (e : ℝ) : V := WithLp.toLp 2 ![q 0,q 1+e,q 2+e,q 3]

theorem inflate_mem {q : V} (hq : q∈D) {e : ℝ} (he : 0<e) : inflate q e∈chartDomain := by
  exact ⟨add_pos_of_nonneg_of_pos hq.1 he,add_pos_of_nonneg_of_pos hq.2.1 he,hq.2.2.2⟩

theorem inflate_zero (q : V) : inflate q 0=q := by ext i; fin_cases i <;> simp [inflate]

theorem inflate_cont (q : V) : Continuous (inflate q) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [Matrix.cons_val_zero,Matrix.cons_val_succ] <;> fun_prop

theorem inflate_limit {q : V} (hq : q∈D) (x : ℝ) :
    Tendsto (fun e ↦ density x (inflate q e)) (𝓝[>] (0:ℝ)) (𝓝 (density x q)) := by
  have h : Tendsto (inflate q) (𝓝[>] (0:ℝ)) (𝓝 q) := by
    have h : ContinuousWithinAt (inflate q) (Ioi (0:ℝ)) 0 := (inflate_cont q).continuousAt.continuousWithinAt
    simpa [inflate_zero] using h.tendsto
  by_cases hx : x=q 0
  · subst x
    have ht : Tendsto (fun e : ℝ ↦ 2/(q 1+e+(q 2+e))*kernel (q 3) 0) (𝓝[>] (0:ℝ))
        (𝓝 (2/(q 1+q 2)*kernel (q 3) 0)) := by
      have h : ContinuousAt (fun e : ℝ ↦ (2:ℝ)/(q 1+e+(q 2+e))*kernel (q 3) 0) 0 :=
        (continuousAt_const.div ((continuousAt_const.add continuousAt_id).add (continuousAt_const.add continuousAt_id))
          (by simpa using hq.2.2.1.ne')).mul_const _
      simpa using h.continuousWithinAt.tendsto
    simpa [density,inflate] using ht
  · have h' : Tendsto (inflate q) (𝓝[>] (0:ℝ)) (𝓝[D] q) := by
      rw [tendsto_nhdsWithin_iff]
      exact ⟨h,by filter_upwards [self_mem_nhdsWithin] with e he; exact interior_subset (inflate_mem hq he)⟩
    exact (dens_cont hq hx).tendsto.comp h'

theorem compact_box (M H : ℝ) :
    IsCompact {q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-H)≤q 1+q 2 ∧ q 1+q 2≤exp H ∧ q 3∈Icc (0:ℝ) (1/2)} := by
  let K := {q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-H)≤q 1+q 2 ∧ q 1+q 2≤exp H ∧ q 3∈Icc (0:ℝ) (1/2)}
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hclosed : IsClosed K := by
    exact (isClosed_le (hc 0).abs continuous_const).inter
      ((isClosed_le continuous_const (hc 1)).inter ((isClosed_le continuous_const (hc 2)).inter
      ((isClosed_le continuous_const ((hc 1).add (hc 2))).inter
        ((isClosed_le ((hc 1).add (hc 2)) continuous_const).inter (isClosed_Icc.preimage (hc 3))))))
  apply Metric.isCompact_of_isClosed_isBounded hclosed
  apply Bornology.IsBounded.subset (Metric.isBounded_closedBall (x:=(0:V)) (r:=|M|+2*exp H+1))
  intro q hq
  change |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-H)≤q 1+q 2 ∧ q 1+q 2≤exp H ∧ q 3∈Icc (0:ℝ) (1/2) at hq
  rw [Metric.mem_closedBall,dist_zero_right]
  have hh : ‖q‖≤∑ i : Fin 4,‖q i‖ := TwoPieceStudentNormalEnvelope.norm_le_sum q
  apply hh.trans
  rw [Fin.sum_univ_four]
  simp only [Real.norm_eq_abs,abs_of_nonneg hq.2.1,abs_of_nonneg hq.2.2.1,abs_of_nonneg hq.2.2.2.2.2.1]
  linarith [hq.1,hq.2.2.2.2.1,hq.2.2.2.2.2.2,le_abs_self M,exp_pos H]

theorem box_mem {q : V} (hq : q∈D) {M H : ℝ}
    (hm : |(project q) 0|≤M) (hH : |(project q) 1|≤H) :
    q∈{q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-H)≤q 1+q 2 ∧ q 1+q 2≤exp H ∧ q 3∈Icc (0:ℝ) (1/2)} := by
  change |q 0|≤M at hm
  change |log (q 1+q 2)|≤H at hH
  obtain ⟨hl,hh⟩ := abs_le.mp hH
  exact ⟨hm,hq.1,hq.2.1,by simpa [exp_log hq.2.2.1] using exp_le_exp.mpr hl,
    by simpa [exp_log hq.2.2.1] using exp_le_exp.mpr hh,hq.2.2.2⟩

theorem root_cont_interior (b x : ℝ) : ContinuousOn (rootRatio b x) chartDomain := by
  have he : EqOn (rootRatio b x) (fun q ↦ sqrt (TwoPieceStudentRegular.chartDensity x q/H b x)) chartDomain :=
    fun q hq ↦ by simp [rootRatio,density_interior hq]
  exact (((TwoPieceStudentRegular.chartLog_continuousOn x).rexp.div_const _).sqrt).congr he

theorem root_truth_ae {b : ℝ} (hb : 0<b) :
    (fun x ↦ rootRatio b x (truth b))=ᵐ[Q b] fun _ ↦ 1 := by
  filter_upwards [half_support (v:=2) (b:=sqrt 2*b)] with x hx
  rw [rootRatio,truth_density hb hx,show halfDensity 2 (sqrt 2*b) x=H b x from rfl,
    div_self (H_pos hb x).ne',sqrt_one]

theorem local_envelope {b J : ℝ} (hb : 0<b) {q : V} (hq : q∈D)
    (hT : exp (-J)≤q 1+q 2) (hne : q≠truth b) :
    ∃ U : Set V,IsOpen U ∧ q∈U ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (Q b) ∧
      (∀ᵐ x ∂Q b,∀ p∈D∩U, exp (-J)≤p 1+p 2 → rootRatio b x p≤g x) ∧
      (∫ x,g x ∂Q b)<1 := by
  let E : Set V := chartDomain∩{p | exp (-J)≤p 1+p 2}
  obtain ⟨C,hC,hK⟩ := kernel_bound
  let upper (x : ℝ) := sqrt ((2*C/exp (-J))/H b x)
  have hu : Integrable upper (Q b) :=
    HalfHeldGlobalConfine.root_upper_integrable (by norm_num) (by positivity) (by positivity)
  have hbound : ∀ᵐ x ∂Q b,∀ p∈E,rootRatio b x p≤upper x := by
    exact ae_of_all _ fun x p hp ↦ by
      have hd := density_upper hC hK (interior_subset hp.1) x
      have ht : 0<p 1+p 2 := (interior_subset hp.1).2.2.1
      apply sqrt_le_sqrt
      apply div_le_div_of_nonneg_right _ (H_pos hb x).le
      calc
        _ ≤ 2*C/(p 1+p 2) := hd.trans (div_le_self (by positivity) (by linarith [sq_nonneg ((x-p 0)/(p 1+p 2))]))
        _ ≤ _ := div_le_div_of_nonneg_left (by positivity) (exp_pos _) hp.2
  have hnull : ∀ᵐ x ∂Q b, x≠q 0 := by
    rw [ae_iff]
    have he : {x : ℝ | ¬x≠q 0}={q 0} := by ext x; simp
    rw [he,Q,halfLaw,withDensity_apply _ (measurableSet_singleton _)]
    simp
  obtain ⟨U,g,hU,hqU,hgm,hgi,hgb,hgg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=Q b) (z:=q) (domain:=E) (embed:=id)
      (L:=rootRatio b) (floor:=fun x ↦ rootRatio b x q) (upper:=upper)
      (fun p _ ↦ ratio_measurable b p) (fun x ↦ (root_cont_interior b x).mono inter_subset_left)
      (ratio_measurable b q) (ratio_integrable hb hq) hu hbound (by
        filter_upwards [hnull] with x hx e he
        have h := ((dens_cont hq hx).div_const (H b x)).sqrt
        have hh := h.tendsto.eventually (Iio_mem_nhds (show rootRatio b x q<rootRatio b x q+e by linarith))
        obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
        exact ⟨W,hW,fun p hp ↦ (hsub ⟨hp.2,interior_subset hp.1.1⟩).le⟩)
      (ratio_strict hb hq hne)
  refine ⟨U,hU,hqU,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx p hp hpt
  have hpD := hp.1
  have hlim := ((inflate_limit hpD x).div_const (H b x)).sqrt
  apply le_of_tendsto hlim
  have hin : Tendsto (inflate p) (𝓝[>] (0:ℝ)) (𝓝 p) := by
    have h : ContinuousWithinAt (inflate p) (Ioi (0:ℝ)) 0 := (inflate_cont p).continuousAt.continuousWithinAt
    simpa [inflate_zero] using h.tendsto
  filter_upwards [self_mem_nhdsWithin,hin.eventually (hU.mem_nhds hp.2)] with e he heU
  apply hx (inflate p e)
  refine ⟨⟨inflate_mem hpD he,?_⟩,heU⟩
  change exp (-J)≤p 1+e+(p 2+e)
  linarith [show 0<e from he]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_exclusion {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) :
    ∃ C>0,∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap s (ell C) (truth b))
      (D \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤H}) 1 := by
  have hb' : 0<sqrt 2*b := by positivity
  let _ : IsProbabilityMeasure (halfLaw 2 (sqrt 2*b)) := half_probability (by norm_num) hb'
  let _ : IsProbabilityMeasure (Q b) := inferInstanceAs (IsProbabilityMeasure (halfLaw 2 (sqrt 2*b)))
  obtain ⟨C,hC,hK⟩ := kernel_bound
  have hi : Integrable (fun x ↦ ell C x (truth b)) (Q b) := by
    apply ((integrable_const (log (H b 0))).sub
      (((HalfFaceGedBulk.power_integrable (v:=2) (b:=sqrt 2*b) (k:=2) (by norm_num) hb' (by norm_num)).const_mul (1:ℝ)))).congr
    filter_upwards [half_support (v:=2) (b:=sqrt 2*b)] with x hx
    have hn : density x (truth b)≠0 := by
      rw [truth_density hb hx]
      exact (HalfHeldGlobalConfine.half_pos (by norm_num) hb' x).ne'
    rw [ell,ite_eq_right hn,truth_log hb hx]
    simp only [Real.rpow_two,one_mul,Pi.sub_apply]
    have he : (x/(sqrt 2*b))^2=(x/b)^2/2 := by field_simp; nlinarith [sq_sqrt (by norm_num : 0≤(2:ℝ))]
    rw [he]
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=Q b) (u:=7/8) (by norm_num)
  have hp : 0<peak 2 (sqrt 2*b) := by unfold peak; positivity [Gamma_pos_of_pos (by norm_num : (0:ℝ)<1+1/2)]
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hp (interval_bound hb) (u:=7/8) (by norm_num)
  refine ⟨C,hC,?_⟩
  exact StudentNuisance.nuisance_exclusion s (ell C) (truth b) D project
    (ell_measurable C _) hi (a₀:=1) one_pos
    (fun x q hq ↦ by simpa using ell_upper hC hK hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num) hM hd
    (by norm_num at hbulk ⊢; exact hbulk) (fun m ↦ by norm_num at haway ⊢; exact haway m)

theorem root_truth_mean {b : ℝ} (hb : 0<b) :
    (∫ x,rootRatio b x (truth b) ∂Q b)=1 := by
  let _ : IsProbabilityMeasure (Q b) := half_probability (by norm_num) (show 0<sqrt 2*b by positivity)
  rw [integral_congr_ae (root_truth_ae hb)]
  simp

theorem excludes_box {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (M J : ℝ) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s (rootRatio b) (truth b))
      ({q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-J)≤q 1+q 2 ∧ q 1+q 2≤exp J ∧ q 3∈Icc (0:ℝ) (1/2)}∩
        {q | ε≤dist q (truth b)}) δ := by
  let K := {q : V | |q 0|≤M ∧ 0≤q 1 ∧ 0≤q 2 ∧ exp (-J)≤q 1+q 2 ∧ q 1+q 2≤exp J ∧ q 3∈Icc (0:ℝ) (1/2)}
  have hKD : K⊆D := fun q hq ↦ ⟨hq.2.1,hq.2.2.1,(exp_pos _).trans_le hq.2.2.2.1,hq.2.2.2.2.2⟩
  let A := K∩{q | ε≤dist q (truth b)}
  have hA : IsCompact A := (compact_box M J).inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes s hA (show A⊆K from inter_subset_left) (ratio_measurable b _) (ratio_integrable hb (truth_mem hb))
  intro q hq
  have hne : q≠truth b := by
    intro he
    have hh := hq.2
    change ε≤dist q (truth b) at hh
    rw [he,dist_self] at hh
    linarith
  obtain ⟨U,hU,hqU,g,hgm,hgi,hgb,hgg⟩ := local_envelope hb (hKD hq.1) hq.1.2.2.2.1 hne
  refine ⟨U,g,hU,hqU,hgm,hgi,?_,?_⟩
  · filter_upwards [hgb] with x hx p hp
    exact hx p ⟨hKD hp.1,hp.2⟩ hp.1.2.2.2.1
  · rwa [root_truth_mean hb]

theorem positive_sample {b : ℝ} (s : IIDSample P (Q b)) :
    ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  have h := half_support (v:=2) (b:=sqrt 2*b)
  change ∀ᵐ x ∂Q b,0<x at h
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

noncomputable def fit {b : ℝ} (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ 1≤∏ i ∈ Finset.range n, density (s.obs i ω) q/H b (s.obs i ω)

theorem competition {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (C : ℝ) :
    meanGap s (rootRatio b) (truth b) n ω q≤0 ∧ meanGap s (ell C) (truth b) n ω q≤0 := by
  let z (i : ℕ) := density (s.obs i ω) q/H b (s.obs i ω)
  have hz (i : ℕ) : 0≤z i := div_nonneg (density_nonneg hf.1 _) (H_pos hb _).le
  have hprod : 1≤∏ i ∈ Finset.range n,z i := hf.2
  have hne : ∀ i∈Finset.range n,z i≠0 := by
    intro i hi he
    rw [Finset.prod_eq_zero hi he] at hprod
    norm_num at hprod
  have hlog : 0≤∑ i ∈ Finset.range n,log (z i) := by
    rw [← log_prod hne]
    exact log_nonneg hprod
  have hsum : (n:ℝ)≤∑ i ∈ Finset.range n,rootRatio b (s.obs i ω) q := by
    have hl := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
      log_le_sub_one_of_pos (sqrt_pos.mpr (lt_of_le_of_ne (hz i) (Ne.symm (hne i hi))))
    simp_rw [log_sqrt (hz _),Finset.sum_sub_distrib] at hl
    rw [← Finset.sum_div] at hl
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one] at hl
    change (∑ i∈Finset.range n,log (z i))/2≤(∑ i∈Finset.range n,rootRatio b (s.obs i ω) q)-(n:ℝ) at hl
    linarith
  have htruth (i : ℕ) : rootRatio b (s.obs i ω) (truth b)=1 := by
    rw [rootRatio,truth_density hb (hobs i),show halfDensity 2 (sqrt 2*b) (s.obs i ω)=H b (s.obs i ω) from rfl,
      div_self (H_pos hb _).ne',sqrt_one]
  constructor
  · unfold meanGap empiricalMean
    simp_rw [htruth]
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hsum (by positivity))
  · have he (i : ℕ) (hi : i∈Finset.range n) :
        log (z i)=ell C (s.obs i ω) q-ell C (s.obs i ω) (truth b) := by
      have hq : density (s.obs i ω) q≠0 := by
        intro h; apply hne i hi; simp [z,h]
      have ht : density (s.obs i ω) (truth b)=H b (s.obs i ω) := truth_density hb (hobs i)
      unfold ell z
      rw [ite_eq_right hq,ht,ite_eq_right (H_pos hb _).ne',log_div hq (H_pos hb _).ne']
    rw [Finset.sum_congr rfl he,Finset.sum_sub_distrib] at hlog
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (sub_nonneg.mp hlog) (by positivity))

/-- Global confinement and consistency at the half-normal corner,
including finite-df half-faces, opposite half-faces, and the
df-two ordinary-width closure. The only competition assumption
is comparison of actual likelihood products against truth. -/
theorem likelihood_consistent {b : ℝ} (hb : 0<b) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b) := by
  obtain ⟨C,hC,M,J,hM,hJ,G,hG,hE⟩ := nuisance_exclusion hb s
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,F,hF,hA⟩ := excludes_box hb s M J hε
  have hz : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp (positive_sample s)
  have hlim := ((hG.add hF).add hf)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero,bot_eq_zero] using hlim) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  calc
    _ ≤ P ((((G n)ᶜ∪(F n)ᶜ)∪{ω | ¬fit s n ω (m.estimate n ω)})∪{ω | ¬∀ i,0<s.obs i ω}) := by
      apply measure_mono
      intro ω hω
      by_contra hbad
      simp only [mem_union,mem_compl_iff,mem_setOf_eq,not_or,not_not] at hbad
      obtain ⟨⟨⟨hg,hf'⟩,hfit⟩,hobs⟩ := hbad
      have hcomp := competition hb s n ω hobs hfit C
      have hrect : |(project (m.estimate n ω)) 0|≤M ∧ |(project (m.estimate n ω)) 1|≤J := by
        by_contra hn
        have hgap := hE n ω hg _ ⟨hfit.1,hn⟩
        linarith
      have hk := box_mem hfit.1 hrect.1 hrect.2
      have hgap := hA n ω hf' _ ⟨hk,hω⟩
      linarith
    _ ≤ _ := by
      rw [← add_zero (P ((G n)ᶜ)+P ((F n)ᶜ)+P {ω | ¬fit s n ω (m.estimate n ω)}),← hz]
      exact (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)

end Sample

#print axioms likelihood_consistent
#print axioms ratio_strict
#print axioms nuisance_exclusion
#print axioms dens_cont
#print axioms integral_density
#print axioms density_upper
end Asymptotics.HalfStudentNormalConfine
end
