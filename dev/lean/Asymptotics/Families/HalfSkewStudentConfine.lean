module
public import Asymptotics.Families.HalfStudentFiniteTruth
public import Asymptotics.Families.SkewStudentClosure
import all UnivariateML.Family.StudentSkew

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfSkewStudentConfine
open TwoPieceStudentRegular (V S kernel kernel_half kernel_even)
open HalfStudentFiniteTruth (Q H H_pos probability H_cont)
open HalfStudentNormalConfine (kernel_pos kernel_bound)
open HalfNormalSelectionConfine (alpha)
open SkewStudentCDF (cdfInv cdfInv_pos cdfInv_le_one cdfInv_continuousOn)

def D : Set V := {q | 0<q 1 ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1}
def I : Set V := {q | 0<q 1 ∧ q 2∈Ioo (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1}
theorem interior_subset : I⊆D := fun q hq ↦ ⟨hq.1,⟨hq.2.1.1.le,hq.2.1.2.le⟩,hq.2.2⟩

noncomputable def truth (b t : ℝ) : V := WithLp.toLp 2 ![0,b,1,t]
noncomputable def selection (s t z : ℝ) : ℝ :=
  if s=1 then (if 0≤z then 1 else 0)
  else if s= -1 then (if z≤0 then 1 else 0)
  else cdfInv t (alpha s*z*sqrt ((1+t)/(1+t*z^2)))
noncomputable def density (x : ℝ) (q : V) :=
  2/q 1*kernel (q 3) ((x-q 0)/q 1)*selection (q 2) (q 3) ((x-q 0)/q 1)
noncomputable def project (q : V) : S := WithLp.toLp 2 ![q 0,log (q 1),0]

theorem sel_bounds {t : ℝ} (ht : 0≤t) (s z : ℝ) :
    0≤selection s t z ∧ selection s t z≤1 := by
  unfold selection
  split
  · split <;> norm_num
  split
  · split <;> norm_num
  · exact ⟨(cdfInv_pos ht _).le,cdfInv_le_one ht _⟩

theorem density_nonneg {q : V} (hq : q∈D) (x : ℝ) : 0≤density x q :=
  mul_nonneg (mul_nonneg (by positivity [hq.1]) (kernel_pos _ _).le)
    (sel_bounds hq.2.2.1 _ _).1

theorem truth_mem {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) : truth b t∈D := by
  exact ⟨hb,by norm_num [truth],ht⟩

theorem truth_density {b t : ℝ} (hb : 0<b) {x : ℝ} (hx : 0<x) :
    density x (truth b t)=H b t x := by
  simp [density,truth,selection,H,div_nonneg hx.le hb.le]

theorem density_upper {C : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z,kernel t z≤C/(1+z^2/2))
    {q : V} (hq : q∈D) (x : ℝ) :
    density x q≤(2*C/q 1)/(1+((x-q 0)/q 1)^2/2) := by
  unfold density
  calc
    _ ≤ 2/q 1*kernel (q 3) ((x-q 0)/q 1) := mul_le_of_le_one_right
      (by positivity [hq.1,kernel_pos (q 3) ((x-q 0)/q 1)]) (sel_bounds hq.2.2.1 _ _).2
    _ ≤ 2/q 1*(C/(1+((x-q 0)/q 1)^2/2)) :=
      mul_le_mul_of_nonneg_left (hK _ ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩ _) (by positivity [hq.1])
    _ = _ := by ring

theorem density_interior {q : V} (hq : q∈I) (x : ℝ) :
    density x q=SkewStudentCDF.chartDensity x (WithLp.toLp 2 ![q 0,log (q 1),q 3],alpha (q 2)) := by
  unfold density selection SkewStudentCDF.chartDensity SkewStudentCDF.chartArg StudentCommon.residual
  rw [if_neg hq.2.1.2.ne,if_neg hq.2.1.1.ne']
  change 2/q 1*kernel (q 3) ((x-q 0)/q 1)*
    cdfInv (q 3) (alpha (q 2)*((x-q 0)/q 1)*sqrt ((1+q 3)/(1+q 3*((x-q 0)/q 1)^2))) =
      StudentCommon.density (WithLp.toLp 2 ![q 0,log (q 1),q 3]) x*
      (2*cdfInv (q 3) (alpha (q 2)*((x-q 0)*exp (-log (q 1)))*
        sqrt ((1+q 3)/(1+q 3*((x-q 0)*exp (-log (q 1)))^2))))
  rw [exp_neg,exp_log hq.1,← div_eq_mul_inv]
  have he : StudentCommon.density (WithLp.toLp 2 ![q 0,log (q 1),q 3]) x =
       kernel (q 3) ((x-q 0)/q 1)/q 1 := by
    unfold kernel StudentCommon.density
    change exp (Face.StudentT.logDensity x (WithLp.toLp 2 ![q 0,log (q 1),q 3])) =
      exp (Face.StudentT.logDensity ((x-q 0)/q 1) (WithLp.toLp 2 ![0,0,q 3]))/q 1
    rw [← exp_log hq.1,← exp_sub]
    congr 1
    unfold Face.StudentT.logDensity
    change (if q 3=0 then -log (exp (log (q 1)))-log (2*π)/2-((x-q 0)*exp (-log (exp (log (q 1)))))^2/2 else _) =
      (if q 3=0 then -0-log (2*π)/2-((((x-q 0)/exp (log (q 1)))-0)*exp (-0))^2/2 else _)-log (q 1)
    simp [Matrix.cons_val_zero,Matrix.cons_val_succ,exp_neg,exp_log hq.1,div_eq_mul_inv]
    split <;> ring
  rw [he]
  ring

theorem density_integral {q : V} (hq : q∈D) : (∫ x,density x q)=1 := by
  rcases hq.2.1.2.eq_or_lt with h|h
  · let f (z : ℝ) := if 0≤z then kernel (q 3) z else 0
    have he : (fun x ↦ density x q)=(fun x ↦ (2/q 1)*f ((x-q 0)/q 1)) := by
      funext x
      simp [density,selection,h,f]
    rw [he,integral_const_mul,integral_sub_right_eq_self (fun x ↦ f (x/q 1)),
      Measure.integral_comp_div,abs_of_pos hq.1,smul_eq_mul]
    have hf : ∫ z,f z=1/2 := by
      change (∫ z,(Ici (0:ℝ)).indicator (kernel (q 3)) z)=1/2
      rw [integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,kernel_half hq.2.2.1]
    rw [hf]
    field_simp [hq.1.ne']
  · rcases hq.2.1.1.eq_or_lt with h'|h'
    · let f (z : ℝ) := if z≤0 then kernel (q 3) z else 0
      have he : (fun x ↦ density x q)=(fun x ↦ (2/q 1)*f ((x-q 0)/q 1)) := by
        funext x
        simp only [density,selection,← h',show (-1:ℝ)≠1 by norm_num,ite_false,ite_true,f]
        split <;> ring
      rw [he,integral_const_mul,integral_sub_right_eq_self (fun x ↦ f (x/q 1)),
        Measure.integral_comp_div,abs_of_pos hq.1,smul_eq_mul]
      have hf : ∫ z,f z=1/2 := by
        change (∫ z,(Iic (0:ℝ)).indicator (kernel (q 3)) z)=1/2
        rw [integral_indicator measurableSet_Iic]
        have hh := integral_comp_neg_Iic 0 (kernel (q 3))
        simp_rw [kernel_even,neg_zero] at hh
        rw [hh,kernel_half hq.2.2.1]
      rw [hf]
      field_simp [hq.1.ne']
    · simp_rw [density_interior ⟨hq.1,⟨h',h⟩,hq.2.2⟩]
      exact SkewStudentCDF.chartDensity_integral (T:=1) hq.2.2

theorem density_integrable {q : V} (hq : q∈D) : Integrable (fun x ↦ density x q) :=
  Integrable.of_integral_ne_zero ((density_integral hq).trans_ne one_ne_zero)


theorem sel_pos_interior {s t z : ℝ} (ht : 0≤t) (hs : s∈Ioo (-1:ℝ) 1) :
    0<selection s t z := by
  rw [selection,if_neg hs.2.ne,if_neg hs.1.ne']
  exact cdfInv_pos ht _

theorem H_log_deriv {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) (x : ℝ) :
    HasDerivAt (fun x ↦ log (H b t x)) (-(1+t)*x/(b^2+t*x^2)) x := by
  have he (y : ℝ) : log (H b t y)=log (2/b)+log (kernel t 0)-Twopiece2HalfJoint.studentLoss t (y/b) := by
    unfold H
    rw [log_mul (by positivity : 2/b≠0) (kernel_pos _ _).ne',HalfStudentNormalRate.kernel_log ht]
    ring
  have hs : HasDerivAt (fun y : ℝ ↦ Twopiece2HalfJoint.studentLoss t (y/b))
      ((1+t)*x/(b^2+t*x^2)) x := by
    by_cases hz : t=0
    · subst t
      unfold Twopiece2HalfJoint.studentLoss
      simp only [if_pos rfl,add_zero,one_mul,zero_mul]
      convert (((hasDerivAt_id x).div_const b).pow 2).div_const 2 using 1 <;> simp <;> field_simp [hb.ne'] <;> ring
    · unfold Twopiece2HalfJoint.studentLoss
      simp only [if_neg hz]
      have h := ((((hasDerivAt_id x).div_const b).pow 2).const_mul t).const_add 1
      have hd := (h.log (by change 1+t*(x/b)^2≠0; positivity [ht.1])).const_mul ((1+t)/(2*t))
      convert hd using 1
      · funext y; simp [Pi.pow_apply]
      · simp only [id_eq,Pi.pow_apply]
        have hden : 1+t*(x/b)^2≠0 := by positivity [ht.1]
        have hden' : b^2+t*x^2≠0 := by positivity [ht.1]
        field_simp [hb.ne',hz,hden,hden'] <;> ring <;> field_simp [hb.ne'] <;> ring
  have hh := hs.const_sub (log (2/b)+log (kernel t 0))
  apply (hh.congr_deriv (by ring)).congr_of_eventuallyEq
  exact Eventually.of_forall fun y ↦ he y

theorem identifiable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) {q : V} (hq : q∈D)
    (he : (fun x ↦ density x q)=ᵐ[Q b t] H b t) : q=truth b t := by
  have hae := (HalfStudentFiniteTruth.restrict_ac hb ⟨ht.1,ht.2.trans (by norm_num)⟩).ae_eq he
  have hpos : ∫ x in Ioi (0:ℝ),density x q=1 := by
    rw [integral_congr_ae hae]
    exact HalfStudentFiniteTruth.H_integral hb ht.1
  have hi := density_integrable hq
  have hzero : ∫ x in Iic (0:ℝ),density x q=0 := by
    have h := integral_add_compl (s:=Iic (0:ℝ)) measurableSet_Iic hi
    rw [compl_Iic,hpos,density_integral hq] at h
    linarith
  have hneg := (integral_eq_zero_iff_of_nonneg (density_nonneg hq) hi.integrableOn).mp hzero
  have hbad {l r : ℝ} (hlr : l<r) (hr : r≤0)
      (hp : ∀ x∈Ioo l r,0<density x q) : False := by
    have hh : ∀ᵐ x ∂(volume.restrict (Ioo l r)),density x q=0 :=
      (Measure.restrict_mono (s:=Ioo l r) (s':=Iic 0) (fun x hx ↦ hx.2.le.trans hr) le_rfl).absolutelyContinuous.ae_eq hneg
    have hfalse : ∀ᵐ x ∂(volume.restrict (Ioo l r)),False := by
      filter_upwards [hh,ae_restrict_mem measurableSet_Ioo] with x hx hx'
      exact (hp x hx').ne' hx
    have hz := ae_iff.mp hfalse
    have hz' : (volume : Measure ℝ) (Ioo l r)=0 := by
      simpa only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ] using hz
    rw [Real.volume_Ioo] at hz'
    exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hlr)).ne' hz'
  have hs : q 2=1 := by
    by_contra hn
    rcases hq.2.1.1.eq_or_lt with h|h
    · apply hbad (l:=min 0 (q 0)-1) (r:=min 0 (q 0)) (by linarith) (min_le_left _ _)
      intro x hx
      have hx' : x<q 0 := hx.2.trans_le (min_le_right _ _)
      unfold density selection
      rw [← h,ite_eq_right (by norm_num : (-1:ℝ)≠1),ite_eq_left rfl,ite_eq_left (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx'.le) hq.1.le)]
      positivity [hq.1,HalfStudentNormalConfine.kernel_pos (q 3) ((x-q 0)/q 1)]
    · apply hbad (l:= -1) (r:=0) (by norm_num) le_rfl
      intro x hx
      unfold density
      exact mul_pos (mul_pos (by positivity [hq.1]) (HalfStudentNormalConfine.kernel_pos _ _))
        (sel_pos_interior hq.2.2.1 ⟨h,lt_of_le_of_ne hq.2.1.2 hn⟩)
  have hloc0 : 0≤q 0 := by
    by_contra! h
    apply hbad (l:=q 0) (r:=0) h le_rfl
    intro x hx
    unfold density selection
    rw [hs,ite_eq_left rfl,ite_eq_left (div_nonneg (sub_nonneg.mpr hx.1.le) hq.1.le)]
    positivity [hq.1,HalfStudentNormalConfine.kernel_pos (q 3) ((x-q 0)/q 1)]
  have hloc : q 0=0 := by
    by_contra hn
    have hpos' : 0<q 0 := lt_of_le_of_ne hloc0 (Ne.symm hn)
    have hbad : ∀ᵐ x ∂(volume.restrict (Ioo 0 (q 0))),False := by
      have h := (Measure.restrict_mono (s:=Ioo 0 (q 0)) (s':=Ioi 0) (fun x hx ↦ hx.1) le_rfl).absolutelyContinuous.ae_eq hae
      filter_upwards [h,ae_restrict_mem measurableSet_Ioo] with x hx hx'
      unfold density selection at hx
      rw [hs,ite_eq_left rfl,ite_eq_right (not_le.mpr (div_neg_of_neg_of_pos (sub_neg.mpr hx'.2) hq.1)),mul_zero] at hx
      exact (H_pos hb t x).ne' hx.symm
    have hz := ae_iff.mp hbad
    have hz' : (volume : Measure ℝ) (Ioo 0 (q 0))=0 := by
      simpa only [not_false_eq_true,Set.setOf_true,Measure.restrict_apply_univ] using hz
    rw [Real.volume_Ioo,sub_zero] at hz'
    exact (ENNReal.ofReal_pos.mpr hpos').ne' hz'
  have hEq : H (q 1) (q 3)=ᵐ[volume.restrict (Ioi (0:ℝ))] H b t := by
    filter_upwards [hae,ae_restrict_mem measurableSet_Ioi] with x hx hx'
    have heq : density x q=H (q 1) (q 3) x := by
      simp [density,selection,hloc,hs,div_nonneg hx'.le hq.1.le,H]
    rwa [heq] at hx
  have hall := Measure.eqOn_open_of_ae_eq hEq isOpen_Ioi (H_cont (b:=q 1) hq.2.2).continuousOn (H_cont (b:=b) ht).continuousOn
  have hpoly (x : ℝ) (hx : 0<x) :
      (1+q 3)*(b^2+t*x^2)=(1+t)*((q 1)^2+q 3*x^2) := by
    have h1 := H_log_deriv hq.1 hq.2.2 x
    have h2 := H_log_deriv hb ht x
    have hEq' : (fun y ↦ log (H (q 1) (q 3) y))=ᶠ[𝓝 x] fun y ↦ log (H b t y) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      rw [hall hy]
    have hh := h1.unique (h2.congr_of_eventuallyEq hEq')
    have hden : 0<(q 1)^2+q 3*x^2 := by positivity [hq.1,hq.2.2.1]
    have hden' : 0<b^2+t*x^2 := by positivity [ht.1]
    have hh' := (div_eq_div_iff hden.ne' hden'.ne').mp hh
    have hEq'' : x*((1+q 3)*(b^2+t*x^2)-(1+t)*((q 1)^2+q 3*x^2))=0 := by linear_combination -hh'
    exact sub_eq_zero.mp ((mul_eq_zero.mp hEq'').resolve_left hx.ne')
  have h1 := hpoly 1 one_pos
  have h2 := hpoly 2 (by norm_num)
  have htq : q 3=t := by linear_combination (h1-h2)/3
  rw [htq] at h1
  have hsq : (1+t)*((q 1)^2-b^2)=0 := by linear_combination -h1
  have hsq' := (mul_eq_zero.mp hsq).resolve_left (by positivity [ht.1])
  have hr : q 1=b := by nlinarith [hq.1]
  ext i
  fin_cases i <;> assumption

theorem density_measurable {q : V} (hq : q∈D) : Measurable (fun x ↦ density x q) := by
  have hk : Continuous (kernel (q 3)) := by
    have h := H_cont (b:=1) ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩
    have he : kernel (q 3)=fun x ↦ (1/2:ℝ)*H 1 (q 3) x := by funext x; simp [H]
    rw [he]
    exact h.const_mul _
  have hs : Measurable (selection (q 2) (q 3)) := by
    unfold selection
    split
    · exact measurable_const.ite measurableSet_Ici measurable_const
    split
    · exact measurable_const.ite measurableSet_Iic measurable_const
    · have hcont : Continuous (fun z : ℝ ↦ cdfInv (q 3) (alpha (q 2)*z*
          sqrt ((1+q 3)/(1+q 3*z^2)))) := by
        apply continuousOn_univ.mp
        apply cdfInv_continuousOn.comp (f:=fun z : ℝ ↦ (q 3,alpha (q 2)*z*sqrt ((1+q 3)/(1+q 3*z^2))))
        · apply Continuous.continuousOn
          apply continuous_iff_continuousAt.mpr
          intro z
          fun_prop (disch := positivity [hq.2.2.1])
        · exact fun z _ ↦ hq.2.2.1
      exact hcont.measurable
  exact ((hk.measurable.comp ((measurable_id.sub_const _).div_const _)).const_mul _).mul
    (hs.comp ((measurable_id.sub_const _).div_const _))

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
  have hT := hq.1
  change _≤log (2*C)-log (q 1)-log (1+((x-q 0)*exp (-log (q 1)))^2/2)
  rw [exp_neg,exp_log hT,← div_eq_mul_inv,← log_div (by positivity : 2*C≠0) hT.ne',
    ← log_div (by positivity : 2*C/(q 1)≠0) (by positivity : 1+((x-q 0)/(q 1))^2/2≠0)]
  exact h

theorem ell_measurable (C : ℝ) {q : V} (hq : q∈D) : Measurable (fun x ↦ ell C x q) := by
  unfold ell
  apply Measurable.ite
  · exact measurableSet_eq_fun (density_measurable hq) measurable_const
  · unfold StudentSmallDf.tailPenalty; fun_prop
  · exact (density_measurable hq).log



section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem nuisance_exclusion {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1)
    (s : IIDSample P (Q b t)) :
    ∃ C>0,∃ M J : ℝ,0≤M ∧ 0≤J ∧ Excludes P (meanGap s (ell C) (truth b t))
      (D \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤J}) 1 := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  let _ := probability hb ht'
  obtain ⟨C,hC,hK⟩ := kernel_bound
  have hi : Integrable (fun x ↦ ell C x (truth b t)) (Q b t) := by
    apply (HalfStudentFiniteTruth.log_integrable hb ht').congr
    filter_upwards [HalfStudentFiniteTruth.support b t] with x hx
    rw [ell,truth_density hb hx,if_neg (H_pos hb t x).ne']
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=Q b t) (u:=7/8) (by norm_num)
  obtain ⟨B,hB,hKB⟩ := HalfStudentFiniteTruth.H_peak hb ht'
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hB (HalfStudentFiniteTruth.interval_bound hb hB hKB) (u:=7/8) (by norm_num)
  refine ⟨C,hC,?_⟩
  exact StudentNuisance.nuisance_exclusion s (ell C) (truth b t) D project
    (ell_measurable C (truth_mem hb ht)) hi (a₀:=1) one_pos
    (fun x q hq ↦ by simpa using ell_upper hC hK hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num) hM hd
    (by norm_num at hbulk ⊢; exact hbulk) (fun m ↦ by norm_num at haway ⊢; exact haway m)


end Sample

theorem cdf_reflect {t : ℝ} (ht : 0≤t) (z : ℝ) : cdfInv t (-z)=1-cdfInv t z := by
  by_cases hz : t=0
  · simp [cdfInv,hz,UnivariateML.SkewLSGaussian.cdf_reflect]
  · rw [cdfInv,if_neg hz,cdfInv,if_neg hz]
    exact UnivariateML.StudentSkew.cdf_reflect (by positivity [lt_of_le_of_ne ht (Ne.symm hz)]) z

theorem cdf_atTop_moving {ι : Type*} {l : Filter ι} {t z : ι→ℝ}
    (ht : ∀ᶠ i in l,t i∈Icc (0:ℝ) 1) (hz : Tendsto z l atTop) :
    Tendsto (fun i ↦ cdfInv (t i) (z i)) l (𝓝 1) := by
  obtain ⟨C,hC,hbound⟩ := HalfStudentSelectionTail.cdf_tail
  rw [Metric.tendsto_nhds]
  intro ε hε
  let M := max 1 (sqrt (C/ε)+1)
  have hM : 0<M := zero_lt_one.trans_le (le_max_left _ _)
  filter_upwards [ht,hz.eventually (eventually_ge_atTop M)] with i hi hzi
  have hzpos : 0<z i := hM.trans_le hzi
  have ht' : t i/(1+t i)∈Icc (0:ℝ) (1/2) :=
    ⟨div_nonneg hi.1 (by positivity [hi.1]),
      (div_le_iff₀ (by positivity [hi.1] : 0<1+t i)).mpr (by linarith [hi.2])⟩
  have h := hbound _ ht' _ hzpos
  rw [← SkewStudentNormalCDF.cdfInv_eq hi.1] at h
  rw [Real.dist_eq,abs_of_nonpos (sub_nonpos.mpr (cdfInv_le_one hi.1 _))]
  rw [neg_sub]
  apply h.trans_lt
  apply (div_lt_iff₀ (sq_pos_of_pos hzpos)).mpr
  have hs : sqrt (C/ε)<z i := by
    have hh := le_max_right (1:ℝ) (sqrt (C/ε)+1)
    dsimp [M] at hzi
    linarith
  have hsq := (sq_lt_sq₀ (sqrt_nonneg _) hzpos.le).mpr hs
  rw [sq_sqrt (div_nonneg hC.le hε.le)] at hsq
  simpa [mul_comm] using (div_lt_iff₀ hε).mp hsq

theorem cdf_atBot_moving {ι : Type*} {l : Filter ι} {t z : ι→ℝ}
    (ht : ∀ᶠ i in l,t i∈Icc (0:ℝ) 1) (hz : Tendsto z l atBot) :
    Tendsto (fun i ↦ cdfInv (t i) (z i)) l (𝓝 0) := by
  have hz' : Tendsto (fun i ↦ -z i) l atTop := by
    apply tendsto_atTop.2
    intro a
    filter_upwards [hz.eventually (eventually_le_atBot (-a))] with i hi
    linarith
  have h := (cdf_atTop_moving ht hz').const_sub 1
  rw [sub_self] at h
  apply h.congr'
  filter_upwards [ht] with i hi
  rw [cdf_reflect hi.1]
  ring

theorem density_cont_interior (x : ℝ) : ContinuousOn (density x) I := by
  let f (q : V) : SkewStudentCDF.Chart := (WithLp.toLp 2 ![q 0,log (q 1),q 3],alpha (q 2))
  have h1 (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hf : ContinuousOn f I := by
    apply ContinuousOn.prodMk
    · apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
      apply continuousOn_pi.mpr
      intro i
      fin_cases i
      · exact (h1 0).continuousOn
      · exact (h1 1).continuousOn.log (fun q hq ↦ hq.1.ne')
      · exact (h1 3).continuousOn
    · exact (h1 2).continuousOn.div (continuousOn_const.sub (h1 2).abs.continuousOn)
        (fun q hq ↦ sub_ne_zero.mpr (Ne.symm (abs_lt.mpr hq.2.1).ne))
  apply ((SkewStudentCDF.chartDensity_continuousOn (T:=1) x).comp hf
    (fun q hq ↦ hq.2.2)).congr
  intro q hq
  exact density_interior hq x

theorem alpha_at_endpoint {q : V} (hs : q 2=1 ∨ q 2= -1) :
    Tendsto (fun p : V ↦ (1-|p 2|)⁻¹) (𝓝[I] q) atTop := by
  have hc : ContinuousAt (fun p : V ↦ 1-|p 2|) q :=
    continuous_const.sub ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 2).abs) |>.continuousAt
  have hzero : 1-|q 2|=0 := by rcases hs with h|h <;> simp [h]
  have h := hc.continuousWithinAt (s:=I).tendsto
  rw [hzero] at h
  have h' : Tendsto (fun p : V ↦ 1-|p 2|) (𝓝[I] q) (𝓝[>] (0:ℝ)) := by
    rw [tendsto_nhdsWithin_iff]
    exact ⟨h,by filter_upwards [self_mem_nhdsWithin] with p hp; exact sub_pos.mpr (abs_lt.mpr hp.2.1)⟩
  exact tendsto_inv_nhdsGT_zero.comp h'

theorem dens_limit {q : V} (hq : q∈D) {x : ℝ} (hx : x≠q 0) :
    Tendsto (density x) (𝓝[I] q) (𝓝 (density x q)) := by
  have hc (i : Fin 4) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  let z (p : V) := (x-p 0)/p 1
  let g (p : V) := sqrt ((1+p 3)/(1+p 3*(z p)^2))
  have hz : ContinuousAt z q :=
    (continuousAt_const.sub (hc 0).continuousAt).div (hc 1).continuousAt hq.1.ne'
  have hg : ContinuousAt g q := by
    unfold g
    have hh : 1+q 3*(z q)^2≠0 := by positivity [hq.2.2.1]
    exact (((hc 3).continuousAt.const_add 1).div (((hc 3).continuousAt.mul (hz.pow 2)).const_add 1) hh).sqrt
  have hgpos : 0<g q := sqrt_pos.mpr (by positivity [hq.2.2.1])
  have hmem : ∀ p∈I,(p 3,z p)∈SkewStudentNormalCDF.kernelDomain := fun p hp ↦
    ⟨by linarith [hp.2.2.1],by nlinarith [mul_nonneg hp.2.2.1 (sq_nonneg (z p))]⟩
  have hqmem : (q 3,z q)∈SkewStudentNormalCDF.kernelDomain :=
    ⟨by linarith [hq.2.2.1],by nlinarith [mul_nonneg hq.2.2.1 (sq_nonneg (z q))]⟩
  have hk := (SkewStudentNormalCDF.kernel_continuousOn _ hqmem).comp
    (f:=fun p : V ↦ (p 3,z p)) ((hc 3).continuousAt.continuousWithinAt.prodMk hz.continuousWithinAt) hmem
  have hbase : Tendsto (fun p : V ↦ 2/p 1*kernel (p 3) (z p)) (𝓝[I] q) (𝓝 (2/q 1*kernel (q 3) (z q))) := by
    rw [HalfStudentNormalConfine.kernel_eq ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩]
    apply ((continuousAt_const.div (hc 1).continuousAt hq.1.ne').continuousWithinAt.tendsto.mul hk.tendsto).congr'
    filter_upwards [self_mem_nhdsWithin] with p hp
    rw [HalfStudentNormalConfine.kernel_eq ⟨hp.2.2.1,hp.2.2.2.trans (by norm_num)⟩]
    rfl
  have ht : ∀ᶠ p in 𝓝[I] q,p 3∈Icc (0:ℝ) 1 := by
    filter_upwards [self_mem_nhdsWithin] with p hp
    exact ⟨hp.2.2.1,hp.2.2.2.trans (by norm_num)⟩
  rcases hq.2.1.2.eq_or_lt with h|h
  · have ha := alpha_at_endpoint (q:=q) (Or.inl h)
    have hh : Tendsto (fun p : V ↦ p 2*z p*g p) (𝓝[I] q) (𝓝 (z q*g q)) := by
      simpa [h] using ((hc 2).continuousAt.continuousWithinAt.tendsto.mul hz.continuousWithinAt.tendsto).mul hg.continuousWithinAt.tendsto
    have hs : Tendsto (fun p : V ↦ selection (p 2) (p 3) (z p)) (𝓝[I] q) (𝓝 (selection (q 2) (q 3) (z q))) := by
      rcases lt_or_gt_of_ne hx with hL|hR
      · have hzneg : z q<0 := div_neg_of_neg_of_pos (sub_neg.mpr hL) hq.1
        have harg := ha.atTop_mul_neg (mul_neg_of_neg_of_pos hzneg hgpos) hh
        have hlim := cdf_atBot_moving ht harg
        rw [h,selection,ite_eq_left rfl,ite_eq_right (not_le.mpr hzneg)]
        apply hlim.congr'
        filter_upwards [self_mem_nhdsWithin] with p hp
        simp [selection,hp.2.1.2.ne,hp.2.1.1.ne',alpha,g,z,div_eq_mul_inv]
        ring
      · have hzpos : 0<z q := div_pos (sub_pos.mpr hR) hq.1
        have harg := ha.atTop_mul_pos (mul_pos hzpos hgpos) hh
        have hlim := cdf_atTop_moving ht harg
        rw [h,selection,ite_eq_left rfl,ite_eq_left hzpos.le]
        apply hlim.congr'
        filter_upwards [self_mem_nhdsWithin] with p hp
        simp [selection,hp.2.1.2.ne,hp.2.1.1.ne',alpha,g,z,div_eq_mul_inv]
        ring
    exact hbase.mul hs
  · rcases hq.2.1.1.eq_or_lt with h'|h'
    · have ha := alpha_at_endpoint (q:=q) (Or.inr h'.symm)
      have hh : Tendsto (fun p : V ↦ p 2*z p*g p) (𝓝[I] q) (𝓝 (-(z q)*g q)) := by
        simpa [← h'] using ((hc 2).continuousAt.continuousWithinAt.tendsto.mul hz.continuousWithinAt.tendsto).mul hg.continuousWithinAt.tendsto
      have hs : Tendsto (fun p : V ↦ selection (p 2) (p 3) (z p)) (𝓝[I] q) (𝓝 (selection (q 2) (q 3) (z q))) := by
        rcases lt_or_gt_of_ne hx with hL|hR
        · have hzneg : z q<0 := div_neg_of_neg_of_pos (sub_neg.mpr hL) hq.1
          have harg := ha.atTop_mul_pos (mul_pos (neg_pos.mpr hzneg) hgpos) hh
          have hlim := cdf_atTop_moving ht harg
          rw [← h',selection,ite_eq_right (by norm_num : (-1:ℝ)≠1),ite_eq_left rfl,ite_eq_left hzneg.le]
          apply hlim.congr'
          filter_upwards [self_mem_nhdsWithin] with p hp
          simp [selection,hp.2.1.2.ne,hp.2.1.1.ne',alpha,g,z,div_eq_mul_inv]
          ring
        · have hzpos : 0<z q := div_pos (sub_pos.mpr hR) hq.1
          have harg := ha.atTop_mul_neg (mul_neg_of_neg_of_pos (neg_neg_of_pos hzpos) hgpos) hh
          have hlim := cdf_atBot_moving ht harg
          rw [← h',selection,ite_eq_right (by norm_num : (-1:ℝ)≠1),ite_eq_left rfl,ite_eq_right (not_le.mpr hzpos)]
          apply hlim.congr'
          filter_upwards [self_mem_nhdsWithin] with p hp
          simp [selection,hp.2.1.2.ne,hp.2.1.1.ne',alpha,g,z,div_eq_mul_inv]
          ring
      exact hbase.mul hs
    · exact density_cont_interior x q ⟨hq.1,⟨h',h⟩,hq.2.2⟩

noncomputable def approach (q : V) (e : ℝ) : V :=
  WithLp.toLp 2 ![q 0-q 2*e,q 1,q 2*(1-e^2),q 3]

theorem approach_cont (q : V) : Continuous (approach q) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [Matrix.cons_val_zero,Matrix.cons_val_succ] <;> fun_prop

theorem approach_zero (q : V) : approach q 0=q := by
  ext i; fin_cases i <;> simp [approach]

theorem approach_mem {q : V} (hq : q∈D) {e : ℝ} (he : e∈Ioo (0:ℝ) 1) : approach q e∈I := by
  refine ⟨hq.1,?_,hq.2.2⟩
  have hE : 0≤1-e^2 := by
    have h := pow_le_pow_left₀ he.1.le he.2.le 2
    exact sub_nonneg.mpr (h.trans_eq (by norm_num))
  have hh : |q 2*(1-e^2)|<1 := by
    rw [abs_mul,abs_of_nonneg hE]
    calc
      _ ≤ 1*(1-e^2) := mul_le_mul_of_nonneg_right (abs_le.mpr hq.2.1) hE
      _ < 1 := by nlinarith [sq_pos_of_pos he.1]
  exact abs_lt.mp hh

theorem approach_tendsto {q : V} (hq : q∈D) :
    Tendsto (approach q) (𝓝[>] (0:ℝ)) (𝓝[I] q) := by
  have h : ContinuousWithinAt (approach q) (Ioi (0:ℝ)) 0 := (approach_cont q).continuousAt.continuousWithinAt
  rw [tendsto_nhdsWithin_iff]
  refine ⟨by simpa [approach_zero] using h.tendsto,?_⟩
  filter_upwards [self_mem_nhdsWithin,nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with e he he'
  exact approach_mem hq ⟨he,he'⟩

theorem density_approach {q : V} (hq : q∈D) (x : ℝ) :
    Tendsto (fun e ↦ density x (approach q e)) (𝓝[>] (0:ℝ)) (𝓝 (density x q)) := by
  by_cases hx : x≠q 0
  · exact (dens_limit hq hx).comp (approach_tendsto hq)
  have hx' := not_ne_iff.mp hx
  subst x
  by_cases hs : q 2=1 ∨ q 2= -1
  · have hp : q 2^2=1 := by rcases hs with h|h <;> rw [h] <;> norm_num
    have hsel : selection (q 2) (q 3) 0=1 := by rcases hs with h|h <;> simp [h,selection]
    have hbase : Tendsto (fun e : ℝ ↦ 2/q 1*kernel (q 3) (q 2*e/q 1)) (𝓝[>] 0) (𝓝 (2/q 1*kernel (q 3) 0)) := by
      have hk : Continuous (kernel (q 3)) := by
        have h := H_cont (b:=1) ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩
        have he : kernel (q 3)=fun x ↦ (1/2:ℝ)*H 1 (q 3) x := by funext x; simp [H]
        rw [he]
        exact h.const_mul _
      have h : ContinuousAt (fun e : ℝ ↦ 2/q 1*kernel (q 3) (q 2*e/q 1)) 0 :=
        ((hk.comp ((continuous_const.mul continuous_id).div_const (q 1))).const_mul (2/q 1)).continuousAt
      simpa using h.continuousWithinAt (s:=Ioi (0:ℝ)).tendsto
    have harg : Tendsto (fun e : ℝ ↦ (1-e^2)/(e*q 1)) (𝓝[>] 0) atTop := by
      have hh : Tendsto (fun e : ℝ ↦ (1-e^2)/q 1) (𝓝[>] 0) (𝓝 (1/q 1)) := by
        have h : ContinuousAt (fun e : ℝ ↦ (1-e^2)/q 1) 0 := by fun_prop
        simpa using h.continuousWithinAt (s:=Ioi (0:ℝ)).tendsto
      have h := tendsto_inv_nhdsGT_zero.atTop_mul_pos (one_div_pos.mpr hq.1) hh
      apply h.congr
      intro e
      ring
    let K (e : ℝ) := sqrt ((1+q 3)/(1+q 3*(q 2*e/q 1)^2))
    have hK : Tendsto K (𝓝[>] (0:ℝ)) (𝓝 (sqrt (1+q 3))) := by
      have h : ContinuousAt K 0 := by
        unfold K
        fun_prop (disch := simp)
      simpa [K] using h.continuousWithinAt.tendsto
    have harg' := harg.atTop_mul_pos (sqrt_pos.mpr (by positivity [hq.2.2.1])) hK
    have hlim := cdf_atTop_moving (t:=fun _ : ℝ ↦ q 3)
      (Eventually.of_forall fun _ ↦ (show q 3∈Icc (0:ℝ) 1 from ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩)) harg'
    have hh := hbase.mul hlim
    have ht : density (q 0) q=2/q 1*kernel (q 3) 0 := by simp [density,hsel]
    rw [ht]
    apply (show Tendsto (fun e : ℝ ↦ (2/q 1*kernel (q 3) (q 2*e/q 1))*cdfInv (q 3) ((1-e^2)/(e*q 1)*K e)) (𝓝[>] 0) (𝓝 (2/q 1*kernel (q 3) 0)) by simpa using hh).congr'
    filter_upwards [self_mem_nhdsWithin,nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with e he he'
    have hmem := approach_mem hq ⟨he,he'⟩
    have hE : 0≤1-e^2 := by
      have h := pow_le_pow_left₀ (show 0<e from he).le (show e<1 from he').le 2
      exact sub_nonneg.mpr (h.trans_eq (by norm_num))
    have habs : |q 2*(1-e^2)|=1-e^2 := by
      have hq2 : |q 2|=1 := by rcases hs with h|h <;> simp [h]
      rw [abs_mul,hq2,abs_of_nonneg hE,one_mul]
    have harg' : alpha (q 2*(1-e^2))*(q 2*e/q 1)=(1-e^2)/(e*q 1) := by
      unfold alpha
      rw [habs,show 1-(1-e^2)=e^2 by ring]
      field_simp [show e≠0 from (show 0<e from he).ne',hq.1.ne']
      nlinarith
    unfold density selection
    rw [ite_eq_right hmem.2.1.2.ne,ite_eq_right hmem.2.1.1.ne']
    simp only [approach,Matrix.cons_val_zero,Matrix.cons_val_succ,Matrix.head_cons]
    change 2/q 1*kernel (q 3) (q 2*e/q 1)*cdfInv (q 3) ((1-e^2)/(e*q 1)*K e)=
      2/q 1*kernel (q 3) ((q 0-(q 0-q 2*e))/q 1)*
        cdfInv (q 3) (alpha (q 2*(1-e^2))*((q 0-(q 0-q 2*e))/q 1)*
          sqrt ((1+q 3)/(1+q 3*((q 0-(q 0-q 2*e))/q 1)^2)))
    rw [show q 0-(q 0-q 2*e)=q 2*e by ring,harg']

  · have hp : q∈I := ⟨hq.1,⟨lt_of_le_of_ne hq.2.1.1 (fun h ↦ hs (Or.inr h.symm)),lt_of_le_of_ne hq.2.1.2 (fun h ↦ hs (Or.inl h))⟩,hq.2.2⟩
    exact (density_cont_interior (q 0) q hp).tendsto.comp (approach_tendsto hq)


open HalfStudentFiniteTruth (integral_Q envelope_integrable)
noncomputable def rootRatio (b t x : ℝ) (q : V) := sqrt (density x q/H b t x)
theorem ratio_measurable {b t : ℝ} (ht : t∈Icc (0:ℝ) 1) {q : V} (hq : q∈D) : Measurable (fun x ↦ rootRatio b t x q) :=
  ((density_measurable hq).div (H_cont (b:=b) ht).measurable).sqrt

theorem ratio_sq_integrable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ (rootRatio b t x q)^2) (Q b t) := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  unfold Q
  rw [integrable_withDensity_iff_integrable_smul' (H_cont (b:=b) ht').measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (density_integrable hq).integrableOn.congr
  exact ae_of_all _ fun x ↦ by
    change density x q=(ENNReal.ofReal (H b t x)).toReal • (rootRatio b t x q)^2
    rw [ENNReal.toReal_ofReal (H_pos hb t x).le,smul_eq_mul,rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb t x).le)]
    change density x q=H b t x*(density x q/H b t x)
    field_simp [(H_pos hb t x).ne']

theorem ratio_sq_mean {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) {q : V} (hq : q∈D) :
    (∫ x,(rootRatio b t x q)^2 ∂Q b t)≤1 := by
  rw [integral_Q hb ⟨ht.1,ht.2.trans (by norm_num)⟩]
  have he (x : ℝ) : H b t x*(rootRatio b t x q)^2=density x q := by
    rw [rootRatio,sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb t x).le)]
    change H b t x*(density x q/H b t x)=density x q
    field_simp [(H_pos hb t x).ne']
  simp_rw [he]
  rw [← density_integral hq]
  exact setIntegral_le_integral (density_integrable hq) (ae_of_all _ (density_nonneg hq))

theorem ratio_integrable {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) {q : V} (hq : q∈D) :
    Integrable (fun x ↦ rootRatio b t x q) (Q b t) := by
  let _ : IsProbabilityMeasure (Q b t) := probability hb ⟨ht.1,ht.2.trans (by norm_num)⟩
  apply ((integrable_const (1:ℝ)).add (ratio_sq_integrable hb ht hq)).mono' (ratio_measurable (b:=b) ⟨ht.1,ht.2.trans (by norm_num)⟩ hq).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (show 0≤rootRatio b t x q from sqrt_nonneg _)]
  change rootRatio b t x q≤1+(rootRatio b t x q)^2
  nlinarith [sq_nonneg (rootRatio b t x q-1)]

theorem ratio_strict {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) {q : V} (hq : q∈D) (hne : q≠truth b t) :
    (∫ x,rootRatio b t x q ∂Q b t)<1 := by
  let _ : IsProbabilityMeasure (Q b t) := probability hb ⟨ht.1,ht.2.trans (by norm_num)⟩
  let r := fun x ↦ rootRatio b t x q
  have hi := ratio_integrable hb ht hq
  have hi2 := ratio_sq_integrable hb ht hq
  have hs : Integrable (fun x ↦ (r x-1)^2) (Q b t) := by
    apply ((hi2.sub (hi.const_mul 2)).add (integrable_const (1:ℝ))).congr
    exact ae_of_all _ fun x ↦ by change r x^2-2*r x+1=(r x-1)^2; ring
  have he : (∫ x,(r x-1)^2 ∂Q b t)=(∫ x,r x^2 ∂Q b t)-2*(∫ x,r x ∂Q b t)+1 := by
    have hh (x : ℝ) : (r x-1)^2=r x^2-2*r x+1 := by ring
    simp_rw [hh]
    have h := integral_add (hi2.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x,r x^2-2*r x+1 ∂Q b t)=(∫ x,r x^2-2*r x ∂Q b t)+∫ x, (1:ℝ) ∂Q b t at h
    rw [h]
    have h' := integral_sub hi2 (hi.const_mul 2)
    change (∫ x,r x^2-2*r x ∂Q b t)=(∫ x,r x^2 ∂Q b t)-∫ x,2*r x ∂Q b t at h'
    rw [h',integral_const_mul,integral_const]
    simp
  by_contra! h
  have hp : 0≤∫ x,(r x-1)^2 ∂Q b t := integral_nonneg fun x ↦ sq_nonneg _
  have hh : (∫ x,(r x-1)^2 ∂Q b t)=0 := by
    have h2 := ratio_sq_mean hb ht hq
    change 1≤∫ x,r x ∂Q b t at h
    change (∫ x,r x^2 ∂Q b t)≤1 at h2
    linarith
  have hae := (integral_eq_zero_iff_of_nonneg (fun x ↦ sq_nonneg (r x-1)) hs).mp hh
  apply hne (identifiable hb ht hq ?_)
  filter_upwards [hae] with x hx
  have h0 : r x=1 := by have := sq_eq_zero_iff.mp hx; linarith
  have hsq : r x^2=density x q/H b t x := sq_sqrt (div_nonneg (density_nonneg hq x) (H_pos hb t x).le)
  rw [h0,one_pow] at hsq
  exact (div_eq_iff (H_pos hb t x).ne').mp hsq.symm |>.trans (one_mul _)



theorem bounded_density_upper {C M U L : ℝ} (hC : 0<C)
    (hK : ∀ t∈Icc (0:ℝ) 1,∀ z,kernel t z≤C/(1+z^2/2))
    (hL : 0<L) (hU : 0<U) {q : V} (hq : q∈D)
    (hlo : L≤q 1) (hhi : q 1≤U) (hM : |q 0|≤M) (x : ℝ) :
    density x q≤(2*C/L*(1+2*M^2+4*U^2))*(1+x^2)^(-1:ℝ) := by
  let w := q 1
  have hw : 0<w := hq.1
  have hM0 : 0≤M := (abs_nonneg _).trans hM
  have hs : (q 0)^2≤M^2 := by
    rw [← sq_abs (q 0)]
    exact pow_le_pow_left₀ (abs_nonneg _) hM _
  have hsq : x^2≤2*(x-q 0)^2+2*M^2 := by nlinarith [sq_nonneg (x-2*q 0)]
  have hh : 1+x^2≤(1+2*M^2+4*U^2)*(1+((x-q 0)/w)^2/2) := by
    have h1 : 2*(x-q 0)^2=4*w^2*(((x-q 0)/w)^2/2) := by field_simp [hw.ne']; ring
    have h2 : w^2≤U^2 := pow_le_pow_left₀ hw.le hhi _
    have h3 := mul_le_mul_of_nonneg_right h2 (show 0≤4*(((x-q 0)/w)^2/2) by positivity)
    rw [h1] at hsq
    nlinarith only [hsq,h3,sq_nonneg U,sq_nonneg M,sq_nonneg ((x-q 0)/w),
      mul_nonneg (sq_nonneg M) (sq_nonneg ((x-q 0)/w))]
  rw [rpow_neg_one,← div_eq_mul_inv]
  calc
    _ ≤ (2*C/w)/(1+((x-q 0)/w)^2/2) := density_upper hC hK hq x
    _ ≤ (2*C/L)/(1+((x-q 0)/w)^2/2) :=
      div_le_div_of_nonneg_right (div_le_div_of_nonneg_left (by positivity) hL hlo) (by positivity)
    _ ≤ _ := by
      rw [div_le_div_iff₀ (by positivity) (by positivity)]
      nlinarith [mul_le_mul_of_nonneg_left hh (show 0≤2*C/L by positivity)]


theorem local_envelope {b t M J : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1)
    {q : V} (hq : q∈D) (hT : exp (-J)≤q 1) (hw : q 1≤exp J) (hM : |q 0|≤M)
    (hne : q≠truth b t) :
    ∃ U : Set V,IsOpen U ∧ q∈U ∧ ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g (Q b t) ∧
      (∀ᵐ x ∂Q b t,∀ p∈D∩U, exp (-J)≤p 1 → p 1≤exp J →
        |p 0|≤M → rootRatio b t x p≤g x) ∧
      (∫ x,g x ∂Q b t)<1 := by
  have ht' : t∈Icc (0:ℝ) 1 := ⟨ht.1,ht.2.trans (by norm_num)⟩
  let E : Set V := I∩{p | exp (-J)≤p 1 ∧ p 1≤exp J+1 ∧ |p 0|≤M+1}
  obtain ⟨C,hC,hK⟩ := kernel_bound
  let K := 2*C/exp (-J)*(1+2*(M+1)^2+4*(exp J+1)^2)
  let upper (x : ℝ) := 1+K*(1+x^2)^(-1:ℝ)/H b t x
  have hu : Integrable upper (Q b t) := envelope_integrable hb ht'
  have hbound : ∀ᵐ x ∂Q b t,∀ p∈E,rootRatio b t x p≤upper x := by
    exact ae_of_all _ fun x p hp ↦ by
      have hd := bounded_density_upper hC hK (exp_pos (-J)) (by positivity)
        (interior_subset hp.1) hp.2.1 hp.2.2.1 hp.2.2.2 x
      have he := div_le_div_of_nonneg_right hd (H_pos hb t x).le
      have hs : (rootRatio b t x p)^2=density x p/H b t x :=
        sq_sqrt (div_nonneg (density_nonneg (interior_subset hp.1) x) (H_pos hb t x).le)
      change rootRatio b t x p≤1+K*(1+x^2)^(-1:ℝ)/H b t x
      rw [← hs] at he
      exact (by nlinarith [sq_nonneg (rootRatio b t x p-1)] : rootRatio b t x p≤1+(rootRatio b t x p)^2).trans (add_le_add_right he 1)
  have hnull : ∀ᵐ x ∂Q b t, x≠q 0 := by
    rw [ae_iff]
    have he : {x : ℝ | ¬x≠q 0}={q 0} := by ext x; simp
    rw [he,Q,withDensity_apply _ (measurableSet_singleton _)]
    simp
  obtain ⟨U,g,hU,hqU,hgm,hgi,hgb,hgg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=Q b t) (z:=q) (domain:=E) (embed:=id)
      (L:=rootRatio b t) (floor:=fun x ↦ rootRatio b t x q) (upper:=upper)
      (fun p hp ↦ ratio_measurable ht' (interior_subset hp.1)) (fun x ↦ ((density_cont_interior x).div_const (H b t x)).sqrt.mono inter_subset_left)
      (ratio_measurable ht' hq) (ratio_integrable hb ht hq) hu hbound (by
        filter_upwards [hnull] with x hx e he
        have h := ((dens_limit hq hx).div_const (H b t x)).sqrt
        have hh := h.eventually (Iio_mem_nhds (show rootRatio b t x q<rootRatio b t x q+e by linarith))
        obtain ⟨W,hW,hsub⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hh
        exact ⟨W,hW,fun p hp ↦ (hsub ⟨hp.2,hp.1.1⟩).le⟩)
      (ratio_strict hb ht hq hne)
  refine ⟨U,hU,hqU,g,hgm,hgi,?_,hgg⟩
  filter_upwards [hgb] with x hx p hp hpt hpw hpM
  have hlim := ((density_approach hp.1 x).div_const (H b t x)).sqrt
  apply le_of_tendsto hlim
  have hin := approach_tendsto hp.1
  have hin' := (tendsto_nhdsWithin_iff.mp hin).1
  filter_upwards [self_mem_nhdsWithin,nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),
    hin'.eventually (hU.mem_nhds hp.2)] with e he he' heU
  apply hx (approach p e)
  refine ⟨⟨approach_mem hp.1 ⟨he,he'⟩,hpt,?_⟩,heU⟩
  refine ⟨by change p 1≤exp J+1; linarith,?_⟩
  -- allow a unit enlargement of the location window in the envelope domain
  change |p 0-p 2*e|≤M+1
  have hpe : |p 2*e|≤1 := by
    rw [abs_mul,abs_of_pos he]
    exact (mul_le_mul_of_nonneg_right (abs_le.mpr hp.1.2.1) he.le).trans (by simpa using he'.le)
  exact (abs_sub _ _).trans (by linarith)


theorem compact_box (M J : ℝ) :
    IsCompact {q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1} := by
  let K := {q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1}
  have hc (i : Fin 4) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have hclosed : IsClosed K := (isClosed_le (hc 0).abs continuous_const).inter
    ((isClosed_le continuous_const (hc 1)).inter ((isClosed_le (hc 1) continuous_const).inter
      ((isClosed_Icc.preimage (hc 2)).inter (isClosed_Icc.preimage (hc 3)))))
  apply Metric.isCompact_of_isClosed_isBounded hclosed
  apply Bornology.IsBounded.subset (Metric.isBounded_closedBall (x:=(0:V)) (r:=|M|+exp J+2))
  intro q hq
  change |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1 at hq
  rw [Metric.mem_closedBall,dist_zero_right]
  apply (TwoPieceStudentNormalEnvelope.norm_le_sum q).trans
  rw [Fin.sum_univ_four]
  simp only [Real.norm_eq_abs,abs_of_nonneg ((exp_pos _).le.trans hq.2.1),abs_of_nonneg hq.2.2.2.2.1]
  linarith [hq.1,hq.2.2.1,abs_le.mpr hq.2.2.2.1,hq.2.2.2.2.2,le_abs_self M]

theorem box_mem {q : V} (hq : q∈D) {M J : ℝ}
    (hm : |(project q) 0|≤M) (hJ : |(project q) 1|≤J) :
    q∈{q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1} := by
  change |q 0|≤M at hm
  change |log (q 1)|≤J at hJ
  obtain ⟨hl,hh⟩ := abs_le.mp hJ
  exact ⟨hm,by simpa [exp_log hq.1] using exp_le_exp.mpr hl,by simpa [exp_log hq.1] using exp_le_exp.mpr hh,hq.2⟩

theorem root_truth_ae {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    (fun x ↦ rootRatio b t x (truth b t))=ᵐ[Q b t] fun _ ↦ 1 := by
  filter_upwards [HalfStudentFiniteTruth.support b t] with x hx
  rw [rootRatio,truth_density hb hx,div_self (H_pos hb t x).ne',sqrt_one]

section Consistency
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
theorem root_truth_mean {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) :
    (∫ x,rootRatio b t x (truth b t) ∂Q b t)=1 := by
  let _ : IsProbabilityMeasure (Q b t) := probability hb ⟨ht.1,ht.2.trans (by norm_num)⟩
  rw [integral_congr_ae (root_truth_ae hb ht)]
  simp

theorem excludes_box {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) (s : IIDSample P (Q b t)) (M J : ℝ) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s (rootRatio b t) (truth b t))
      ({q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1}∩
        {q | ε≤dist q (truth b t)}) δ := by
  let K := {q : V | |q 0|≤M ∧ exp (-J)≤q 1 ∧ q 1≤exp J ∧ q 2∈Icc (-1:ℝ) 1 ∧ q 3∈Icc (0:ℝ) 1}
  have hKD : K⊆D := fun q hq ↦ ⟨(exp_pos _).trans_le hq.2.1,hq.2.2.2.1,hq.2.2.2.2⟩
  let A := K∩{q | ε≤dist q (truth b t)}
  have hA : IsCompact A := (compact_box M J).inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes s hA (show A⊆K from inter_subset_left) (ratio_measurable (b:=b) ⟨ht.1,ht.2.trans (by norm_num)⟩ (truth_mem hb ht)) (ratio_integrable hb ht (truth_mem hb ht))
  intro q hq
  have hne : q≠truth b t := by
    intro he
    have hh := hq.2
    change ε≤dist q (truth b t) at hh
    rw [he,dist_self] at hh
    linarith
  obtain ⟨U,hU,hqU,g,hgm,hgi,hgb,hgg⟩ := local_envelope hb ht (hKD hq.1) hq.1.2.1 hq.1.2.2.1 hq.1.1 hne
  refine ⟨U,g,hU,hqU,hgm,hgi,?_,?_⟩
  · filter_upwards [hgb] with x hx p hp
    exact hx p ⟨hKD hp.1,hp.2⟩ hp.1.2.1 hp.1.2.2.1 hp.1.1
  · rwa [root_truth_mean hb ht]

theorem positive_sample {b t : ℝ} (s : IIDSample P (Q b t)) :
    ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
  apply ae_all_iff.mpr
  intro i
  have h := HalfStudentFiniteTruth.support b t
  rw [← (s.law i).map_eq] at h
  exact ae_of_ae_map (s.law i).aemeasurable h

noncomputable def fit {b t : ℝ} (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) (q : V) :=
  q∈D ∧ 1≤∏ i ∈ Finset.range n, density (s.obs i ω) q/H b t (s.obs i ω)

theorem competition {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω)
    (hobs : ∀ i,0<s.obs i ω) {q : V} (hf : fit s n ω q) (C : ℝ) :
    meanGap s (rootRatio b t) (truth b t) n ω q≤0 ∧ meanGap s (ell C) (truth b t) n ω q≤0 := by
  let z (i : ℕ) := density (s.obs i ω) q/H b t (s.obs i ω)
  have hz (i : ℕ) : 0≤z i := div_nonneg (density_nonneg hf.1 _) (H_pos hb t _).le
  have hprod : 1≤∏ i ∈ Finset.range n,z i := hf.2
  have hne : ∀ i∈Finset.range n,z i≠0 := by
    intro i hi he
    rw [Finset.prod_eq_zero hi he] at hprod
    norm_num at hprod
  have hlog : 0≤∑ i ∈ Finset.range n,log (z i) := by
    rw [← log_prod hne]
    exact log_nonneg hprod
  have hsum : (n:ℝ)≤∑ i ∈ Finset.range n,rootRatio b t (s.obs i ω) q := by
    have hl := Finset.sum_le_sum (s:=Finset.range n) fun i hi ↦
      log_le_sub_one_of_pos (sqrt_pos.mpr (lt_of_le_of_ne (hz i) (Ne.symm (hne i hi))))
    simp_rw [log_sqrt (hz _),Finset.sum_sub_distrib] at hl
    rw [← Finset.sum_div] at hl
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one] at hl
    change (∑ i∈Finset.range n,log (z i))/2≤(∑ i∈Finset.range n,rootRatio b t (s.obs i ω) q)-(n:ℝ) at hl
    linarith
  have htruth (i : ℕ) : rootRatio b t (s.obs i ω) (truth b t)=1 := by
    rw [rootRatio,truth_density hb (hobs i),
      div_self (H_pos hb t _).ne',sqrt_one]
  constructor
  · unfold meanGap empiricalMean
    simp_rw [htruth]
    simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul,mul_one,smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hsum (by positivity))
  · have he (i : ℕ) (hi : i∈Finset.range n) :
        log (z i)=ell C (s.obs i ω) q-ell C (s.obs i ω) (truth b t) := by
      have hq : density (s.obs i ω) q≠0 := by
        intro h; apply hne i hi; simp [z,h]
      have ht : density (s.obs i ω) (truth b t)=H b t (s.obs i ω) := truth_density hb (hobs i)
      unfold ell z
      rw [ite_eq_right hq,ht,ite_eq_right (H_pos hb t _).ne',log_div hq (H_pos hb t _).ne']
    rw [Finset.sum_congr rfl he,Finset.sum_sub_distrib] at hlog
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left (sub_nonneg.mp hlog) (by positivity))

/-- Global confinement and consistency at the half-normal corner,
including finite-df half-faces, opposite half-faces, and the
df-two ordinary-width closure. The only competition assumption
is comparison of actual likelihood products against truth. -/
theorem likelihood_consistent {b t : ℝ} (hb : 0<b) (ht : t∈Icc (0:ℝ) 1) (s : IIDSample P (Q b t))
    (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬fit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth b t) := by
  obtain ⟨C,hC,M,J,hM,hJ,G,hG,hE⟩ := nuisance_exclusion hb ht s
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,F,hF,hA⟩ := excludes_box hb ht s M J hε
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
      have hcomp := competition hb ht s n ω hobs hfit C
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



end Consistency
#print axioms likelihood_consistent
#print axioms local_envelope
#print axioms ratio_strict
#print axioms density_approach
#print axioms dens_limit

#print axioms nuisance_exclusion
#print axioms identifiable
#print axioms density_integral
#print axioms density_interior
end Asymptotics.HalfSkewStudentConfine
end
